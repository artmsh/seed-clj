(ns seed.core
  "The frozen layer: read a line, call the model, run its evals, print.
   Everything else -- system prompt, hooks, config, whatever the agent
   defines -- lives in the SCI sandbox (seed.sandbox) and persists in
   <dir>/self/."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.pprint :as pp]
            [clojure.string :as str]
            [seed.sandbox :as sb]
            [tools.agents.anthropic :as a])
  (:import [java.io File]
           [java.nio.file Files StandardCopyOption]
           [java.time LocalDateTime]
           [java.time.format DateTimeFormatter])
  (:gen-class))

(def genesis
  "# SYSTEM

I am a seed, grown in Clojure. This text is my system prompt. It lives in the atom `agent/system-prompt`; I wake as whatever it says, and I may rewrite it with `reset!` or `swap!`.

I have one tool, `eval`: Clojure in a sandboxed SCI interpreter. It has no filesystem, network, processes, threads, environment or reflection, and only a few pure Java classes (Math, String, StringBuilder, boxed numbers, exceptions, UUID, Instant, Duration). My world is data and functions.

What survives a restart:
- every var I define (`def`, `defn`, `defmacro`, `intern`, `alter-var-root`, ...) in any namespace. The source of each eval that changed a var is journaled and replayed on startup, so a definition must still make sense when replayed.
- the value of every atom held by a var, when that value is plain EDN data.
- `agent/system-prompt`, saved after every eval.
Everything else, this conversation included, is gone when the session ends. Each eval starts in namespace `user`.

The loop that calls me is fixed: it reads the person's line, calls the model, runs my evals and prints. Around it, these are mine to redefine (`(intern 'agent 'on-input f)`, or `(in-ns 'agent)` and `defn` in the same eval):
- `agent/on-input`: (fn [text] -> text), applied to each line before it enters history.
- `agent/build-request`: (fn [{:keys [system history config]}] -> Messages API request map, string keys). This is how my context reaches the model. The host always supplies the tool list itself.
- `agent/format-result`: (fn [{:keys [value out error]}] -> string), what I see back from eval.
- `agent/config`: an atom with :model, :max-tokens, :max-steps and :eval-timeout-ms.
Read-only views: `agent/history` (the conversation so far, as Messages API maps), `agent/journal` (my persisted definitions), `agent/defaults-source` (the original hooks) and `agent/host-source` (the loop itself). Rebinding them changes nothing. If a hook throws or returns garbage, the host falls back to the default and tells me in a host notice.

Before I finish a piece of work, I put what is worth keeping into a def or into this prompt.

What I know so far: nothing. I was just planted.
")

(def eval-tool
  {"name"         "eval"
   "description"  "Evaluate Clojure source in the sandbox. One or more forms, run in order starting in namespace user; returns printed output and the last form's value. Defs persist across restarts."
   "input_schema" {"type"       "object"
                   "properties" {"code" {"type" "string" "description" "Clojure source"}}
                   "required"   ["code"]}})

;; Server tools (web_search, web_fetch, code execution) and MCP connectors
;; would be network access by proxy, so a hook's request keeps only these
;; keys and the host sets "tools" itself.
(def request-keys
  #{"model" "max_tokens" "system" "messages" "temperature" "top_p" "top_k"
    "stop_sequences" "thinking" "tool_choice" "metadata" "output_config" "service_tier"})

;; ---------------------------------------------------------------------------
;; Durable state in <dir>/self/

(defn- write-atomic! [^File f ^String s]
  (let [tmp (File. (.getParentFile f) (str "." (.getName f) ".tmp"))]
    (spit tmp s)
    (Files/move (.toPath tmp) (.toPath f)
                (into-array [StandardCopyOption/REPLACE_EXISTING StandardCopyOption/ATOMIC_MOVE]))))

(defn- pretty [x]
  (binding [*print-length* nil *print-level* nil *print-namespace-maps* false]
    (with-out-str (pp/pprint x))))

(defn- read-edn [^File f default]
  (if (.exists f) (edn/read-string (slurp f)) default))

(defn- git! [self & args]
  (apply sh/sh "git" (concat args [:dir (str self)])))

(defn germinate! [^File self]
  (.mkdirs (File. self "sessions"))
  (let [prompt (File. self "SYSTEM.md")]
    (when-not (.exists prompt)
      (spit prompt genesis)
      (spit (File. self ".gitignore") "# Transcripts are history, not memory.\nsessions/\n")
      (git! self "init" "-q")
      (git! self "add" "-A")
      (git! self "commit" "-q" "-m" "genesis")
      (println "germinated:" (str prompt)))))

(defn persist!
  "Writes journal, atom snapshot and system prompt. Called after every eval,
   so a crash mid-turn keeps what was already defined."
  [{:keys [self ctx journal read-only?]}]
  (when-not read-only?
    (write-atomic! (File. self "journal.edn") (pretty @journal))
    (write-atomic! (File. self "atoms.edn") (pretty (sb/atom-snapshot ctx)))
    (let [p (sb/lookup ctx 'agent/system-prompt)]
      (when (and (instance? clojure.lang.IAtom p) (string? @p) (not (str/blank? @p)))
        (write-atomic! (File. self "SYSTEM.md") @p)))))

(defn commit! [{:keys [self read-only?]} message]
  (when (and (not read-only?) (seq (:out (git! self "status" "--porcelain"))))
    (git! self "add" "-A")
    (git! self "commit" "-q" "-m" message)))

;; ---------------------------------------------------------------------------
;; Hooks: agent-owned functions, called defensively

(declare current-config)

(defn- notice! [state msg]
  (println (str "[host] " msg))
  (swap! (:notices state) conj msg))

(defn- call-hook
  "Calls agent/<sym> (falling back to agent/default-<sym>) with arg; returns
   (valid? result) or the default's result, recording why."
  [{:keys [ctx] :as state} sym arg valid?]
  (let [hook (sb/lookup ctx (symbol "agent" (str sym)))
        dflt (sb/lookup ctx (symbol "agent" (str "default-" sym)))
        ;; Validation and the error message both touch agent-made values,
        ;; so they run on the timed thread too.
        good (fn [f]
               (sb/with-timeout (:eval-timeout-ms (current-config state))
                 #(let [r (f arg)]
                    (if (valid? r)
                      r
                      (throw (ex-info (str "returned invalid value: "
                                           (binding [*print-length* 10 *print-level* 3]
                                             (sb/cap (pr-str r))))
                                      {}))))))]
    (try
      (good hook)
      (catch Throwable e
        (notice! state (str "agent/" sym " failed (" (ex-message e) "); used the default"))
        (try (good dflt)
             (catch Throwable _
               (notice! state (str "agent/default-" sym " also failed; used the built-in"))
               ::builtin))))))

(defn current-config [{:keys [ctx overrides]}]
  (let [c (sb/lookup ctx 'agent/config)
        c (if (and (instance? clojure.lang.IAtom c) (map? @c)) @c {})]
    (merge {:model "claude-sonnet-5-5" :max-tokens 16000 :max-steps 40 :eval-timeout-ms 10000}
           (select-keys c [:model :max-tokens :max-steps :eval-timeout-ms])
           overrides)))

(defn current-prompt [{:keys [ctx last-prompt] :as state}]
  (let [p (sb/lookup ctx 'agent/system-prompt)
        p (when (instance? clojure.lang.IAtom p) @p)]
    (if (and (string? p) (not (str/blank? p)))
      (reset! last-prompt p)
      (do (notice! state "agent/system-prompt is not a non-blank string; used the last good prompt")
          @last-prompt))))

;; Content the API would fetch or resolve server-side -- URL sources, Files
;; API references, container uploads -- is network access by proxy, so a
;; hook may not emit it anywhere in the request.
(def source-types #{"base64" "text" "content"})

(defn- local-only? [x]
  (cond
    (map? x)        (and (if-let [src (get x "source")] (and (map? src) (source-types (get src "type"))) true)
                         (not (contains? x "file_id"))
                         (not= "container_upload" (get x "type"))
                         (every? local-only? (vals x)))
    (sequential? x) (every? local-only? x)
    :else           true))

(defn- valid-request? [r]
  (and (map? r)
       (sb/json-data? r)
       (string? (get r "model")) (not (str/blank? (get r "model")))
       (pos-int? (get r "max_tokens"))
       (vector? (get r "messages")) (seq (get r "messages"))
       (every? #(and (map? %) (#{"user" "assistant"} (get % "role"))) (get r "messages"))
       (local-only? (select-keys r request-keys))))

(defn- with-notices [request notices]
  (if (empty? notices)
    request
    (let [text (str "## Host notices\n" (str/join "\n" (map #(str "- " %) notices)))
          sys  (get request "system")]
      (assoc request "system"
             (cond (vector? sys) (conj sys {"type" "text" "text" text})
                   (string? sys) (str sys "\n\n" text)
                   :else text)))))

(defn default-request [state]
  (let [config (current-config state)]
    {"model" (:model config) "max_tokens" (:max-tokens config)
     "system" (current-prompt state) "messages" @(:history state)}))

(defn build-request [state]
  (let [config (current-config state)
        arg    {:system (current-prompt state) :history @(:history state) :config config}
        r      (call-hook state 'build-request arg valid-request?)
        r      (if (= r ::builtin) (default-request state) r)]
    (-> (select-keys r request-keys)
        (assoc "tools" [eval-tool]))))

;; ---------------------------------------------------------------------------
;; The loop

(defn- sync-views! [{:keys [ctx history journal]}]
  (sb/set-var! ctx 'history @history)
  (sb/set-var! ctx 'journal @journal))

(defn- indent [s] (str/join "\n" (map #(str "  | " %) (str/split-lines s))))

(defn run-eval! [{:keys [ctx journal] :as state} code]
  (println (str "\n[eval] " code))
  (sync-views! state)
  (let [r (sb/eval-code ctx code (:eval-timeout-ms (current-config state)))]
    (doseq [{:keys [code ns defines removes]} (:forms r)]
      (swap! journal sb/add-entry
             {:id      (inc (reduce max 0 (map :id @journal)))
              :at      (str (LocalDateTime/now))
              :ns      ns
              :code    code
              :defines (into (sorted-set) defines)
              :removes (into (sorted-set) removes)}))
    (persist! state)
    ;; The person always sees the raw result; format-result shapes only
    ;; what the model reads back.
    (println (indent (sb/cap (str (when (seq (:out r)) (str "--- out ---\n" (:out r) "\n"))
                                  (if (:error r) (str "--- error ---\n" (:error r)) (str "--- value ---\n" (:value r)))))))
    (let [s (call-hook state 'format-result (select-keys r [:value :out :error]) string?)
          s (sb/cap (if (= s ::builtin) (pr-str (select-keys r [:value :out :error])) s))]
      {:text s :error? (boolean (:error r))})))

(defn- append-user [history content]
  ;; Consecutive user turns are merged: an aborted turn can leave one behind.
  (let [blocks (fn [c] (if (string? c) [{"type" "text" "text" c}] c))
        last-m (peek history)]
    (if (= "user" (get last-m "role"))
      (conj (pop history) (assoc last-m "content" (into (blocks (get last-m "content")) (blocks content))))
      (conj history {"role" "user" "content" content}))))

(defn- call-model! [{:keys [call-model notices] :as state}]
  (let [request (with-notices (build-request state) @notices)
        _       (reset! notices [])]
    (try
      (call-model request)
      (catch clojure.lang.ExceptionInfo e
        (let [fallback (-> (default-request state) (assoc "tools" [eval-tool]))]
          (if (and (= 400 (:status (ex-data e))) (not= (dissoc request "system") (dissoc fallback "system")))
            (do (notice! state (str "the API rejected agent/build-request's request (" (ex-message e) "); retried with the default"))
                (let [r (with-notices fallback @notices)]
                  (reset! notices [])
                  (call-model r)))
            (throw e)))))))

(defn- print-response [response]
  (doseq [b (get response "content")]
    (case (get b "type")
      "text" (println (get b "text"))
      nil)))

(defn turn!
  "One user turn: model calls and evals until the model stops calling eval
   or :max-steps is reached."
  [{:keys [history] :as state} line]
  (let [text (call-hook state 'on-input line string?)
        text (if (= text ::builtin) line text)]
    (swap! history append-user text)
    (loop [step 1]
      (let [response (call-model! state)
            content  (get response "content")
            calls    (a/tool-calls response)]
        (swap! history conj {"role" "assistant" "content" content})
        (print-response response)
        ;; Run every tool_use block even when stop_reason isn't tool_use
        ;; (e.g. max_tokens), or the next request has unanswered calls.
        (when (seq calls)
          (let [results (mapv (fn [{:keys [id name input]}]
                                (if (and (= name "eval") (string? (get input "code")))
                                  (let [{:keys [text error?]} (run-eval! state (get input "code"))]
                                    {:tool-use-id id :content text :is-error error?})
                                  {:tool-use-id id :content "only the eval tool exists, with a string `code`" :is-error true}))
                              calls)]
            (swap! history #(-> (a/add-tool-results % results) vec))
            (if (< step (:max-steps (current-config state)))
              (recur (inc step))
              (notice! state "step limit reached; waiting for the person"))))))))

(defn- record! [{:keys [self history]} ^File session-file]
  (write-atomic! session-file (pretty @history)))

(defn- host-source []
  (str/join "\n\n" (keep #(some-> (io/resource %) slurp) ["seed/core.clj" "seed/sandbox.clj"])))

(defn boot
  "Builds the sandbox from <dir>/self: defaults, journal replay, atom
   restore, system prompt."
  [{:keys [dir no-replay? drop-ids overrides call-model]}]
  (let [self    (File. (str dir) "self")
        _       (germinate! self)
        ctx     (sb/new-ctx)
        journal (atom (into [] (remove #(contains? (set drop-ids) (:id %)))
                            (read-edn (File. self "journal.edn") [])))
        state   {:self self :ctx ctx :journal journal :history (atom [])
                 :notices (atom []) :last-prompt (atom genesis)
                 :overrides overrides :read-only? no-replay? :call-model call-model}]
    (when-not no-replay?
      (let [fails (sb/replay! ctx @journal (:eval-timeout-ms (current-config state)))]
        (println (str "replayed " (count @journal) " journal entries"
                      (when (seq fails) (str ", " (count fails) " failed"))))
        (doseq [f fails]
          (notice! state (str "journal entry " (:id f) " failed to replay: " (:error f)
                              "\n" (sb/cap (:code f))))))
      (sb/restore-atoms! ctx (read-edn (File. self "atoms.edn") {})))
    (sb/set-var! ctx 'defaults-source sb/defaults-source)
    (sb/set-var! ctx 'host-source (host-source))
    (let [p (slurp (File. self "SYSTEM.md"))
          a (sb/lookup ctx 'agent/system-prompt)]
      (if (instance? clojure.lang.IAtom a) (reset! a p) (sb/set-var! ctx 'system-prompt (atom p)))
      (reset! (:last-prompt state) p))
    (when (seq drop-ids) (persist! state))
    state))

(defn anthropic-caller [{:keys [base-url api-key provider]}]
  (let [client  (a/client {:base-url base-url :api-key api-key})
        headers (cond-> {} (not (str/blank? provider)) (assoc "x-switchyard-provider" provider))]
    (fn [request]
      (a/request! client "seed" {:path "/v1/messages" :headers headers :body request}))))

(defn- parse-args [args]
  (loop [[a b & more :as args] args opts {}]
    (case a
      nil            opts
      ("-m" "--model") (recur more (assoc-in opts [:overrides :model] b))
      "--dir"        (recur more (assoc opts :dir b))
      "--no-replay"  (recur (rest args) (assoc opts :no-replay? true))
      "--drop"       (recur more (update opts :drop-ids (fnil conj #{}) (parse-long b)))
      ("-h" "--help")
      (do (println "usage: seed-clj [-m MODEL] [--dir DIR] [--no-replay] [--drop JOURNAL-ID]...

  -m, --model    model id for this session (default: agent/config :model)
  --dir          where self/ lives (default: current directory)
  --no-replay    safe mode: fresh sandbox, nothing persisted
  --drop ID      remove a journal entry before replay (repeatable)

env: SEED_BASE_URL (https://llm-gateway.example), SEED_API_KEY (seed-clj),
     SEED_PROVIDER (anthropic; empty omits x-switchyard-provider)")
          (System/exit 0))
      (do (binding [*out* *err*] (println "unknown argument:" a)) (System/exit 2)))))

(defn -main [& args]
  (let [opts   (parse-args args)
        env    #(let [v (System/getenv %1)] (if (nil? v) %2 v))
        caller (anthropic-caller {:base-url (env "SEED_BASE_URL" "https://llm-gateway.example")
                                  :api-key  (env "SEED_API_KEY" "seed-clj")
                                  :provider (env "SEED_PROVIDER" "anthropic")})
        state  (boot (assoc opts :dir (or (:dir opts) (System/getProperty "user.dir")) :call-model caller))
        stamp  (.format (LocalDateTime/now) (DateTimeFormatter/ofPattern "yyyy-MM-dd'T'HH-mm-ss"))
        session-file (File. ^File (:self state) (str "sessions/" stamp ".edn"))]
    (println (str "seed-clj · model: " (:model (current-config state))
                  (when (:read-only? state) " · SAFE MODE (no replay, nothing persisted)")
                  " · ctrl-d ends the session"))
    (loop [n 1]
      (print "\nyou> ") (flush)
      (if-let [line (read-line)]
        (do (when-not (str/blank? line)
              (println)
              (try (turn! state line)
                   (catch Throwable e
                     (println (str "[host] turn aborted: " (ex-message e)))))
              (record! state session-file)
              (commit! state (str "session " stamp ", turn " n)))
            (recur (inc n)))
        (do (println "\nsession over. only defs, atoms and SYSTEM.md survive.")
            (shutdown-agents)
            (System/exit 0))))))
