(ns seed.sandbox
  "The agent's world: one SCI context with no filesystem, network, process,
   thread or reflective host access. Everything the agent defines here is
   journaled as source and replayed on the next start; plain-data atom
   values are snapshotted alongside, since swap! is not a def."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [sci.core :as sci])
  (:import [java.io StringReader StringWriter]
           [java.util.concurrent ExecutionException Future TimeUnit TimeoutException]))

;; Pure value classes only. SCI refuses methods on any class not listed here,
;; including java.lang.Class, so `.getClass` leads nowhere.
(def classes
  {'java.lang.Math                     Math
   'java.lang.String                   String
   'java.lang.StringBuilder            StringBuilder
   'java.lang.Character                Character
   'java.lang.Boolean                  Boolean
   'java.lang.Long                     Long
   'java.lang.Integer                  Integer
   'java.lang.Double                   Double
   'java.lang.Throwable                Throwable
   'java.lang.Exception                Exception
   'java.lang.RuntimeException         RuntimeException
   'java.lang.IllegalArgumentException IllegalArgumentException
   'java.lang.IllegalStateException    IllegalStateException
   'java.lang.ArithmeticException      ArithmeticException
   'clojure.lang.ExceptionInfo         clojure.lang.ExceptionInfo
   'java.util.UUID                     java.util.UUID
   'java.time.Instant                  java.time.Instant
   'java.time.Duration                 java.time.Duration})

(def imports
  (into {} (map (fn [[fq _]] [(symbol (last (str/split (str fq) #"\."))) fq])) classes))

;; Evaluated in the fresh context before replay, so replayed defs override
;; them. Exposed to the agent verbatim as agent/defaults-source.
(def defaults-source
  "(ns agent
  \"The agent's self. Hooks here are looked up by the host loop on every turn.\")

(def system-prompt (atom \"\"))

(def config
  (atom {:model           \"claude-sonnet-5-5\"
         :max-tokens      16000
         :max-steps       40
         :eval-timeout-ms 10000}))

;; Read-only views, overwritten by the host before every eval.
(def history [])
(def journal [])

(defn default-on-input [text] text)

(defn default-build-request [{:keys [system history config]}]
  {\"model\"      (:model config)
   \"max_tokens\" (:max-tokens config)
   \"system\"     system
   \"messages\"   history})

(defn default-format-result [{:keys [value out error]}]
  (str (when (seq out) (str \"--- out ---\\n\" out \"\\n\"))
       (if error
         (str \"--- error ---\\n\" error)
         (str \"--- value ---\\n\" value))))

(def on-input default-on-input)
(def build-request default-build-request)
(def format-result default-format-result)
")

(defn new-ctx []
  (let [ctx (sci/init {:classes classes :imports imports})]
    (sci/eval-string+ ctx defaults-source {:ns (sci/create-ns 'user)})
    ctx))

(defn set-var!
  "Host-side write of agent/<sym>; never journaled."
  [ctx sym value]
  (sci/intern ctx (sci/find-ns ctx 'agent) sym value))

(defn lookup [ctx qsym]
  (when-let [v (try (sci/resolve ctx qsym) (catch Exception _ nil))]
    (try @v (catch Exception _ nil))))

;; ---------------------------------------------------------------------------
;; Var inventory: what an eval changed

(defn- tracked-ns? [ns-sym]
  (let [s (str ns-sym)]
    (not (or (str/starts-with? s "clojure.") (str/starts-with? s "sci.")))))

(defn inventory
  "{qualified-sym value} for every var in the agent's own namespaces."
  [ctx]
  (into {}
        (for [[ns-sym m] (:namespaces @(:env ctx))
              :when (and (symbol? ns-sym) (tracked-ns? ns-sym))
              [sym v] m
              :when (and (symbol? sym) (instance? sci.lang.Var v))]
          [(symbol (str ns-sym) (str sym)) (try @v (catch Throwable _ ::unbound))])))

(def views
  "Host-owned read-only views: rewritten by the host, never journaled."
  '#{agent/history agent/journal agent/host-source agent/defaults-source})

(defn diff
  "Vars defined/redefined and vars removed between two inventories."
  [before after]
  {:defines (into #{} (keep (fn [[k v]] (when-not (or (views k) (and (contains? before k) (identical? v (before k)))) k))) after)
   :removes (into #{} (remove #(or (views %) (contains? after %))) (keys before))})

;; ---------------------------------------------------------------------------
;; Journal: ordered source entries, each owning the vars it last touched

(defn add-entry
  "Appends entry and strips the vars it touches from older entries; an entry
   that no longer owns anything is dropped. Replay in order therefore leaves
   each var with the value of its latest definition."
  [journal {:keys [defines removes] :as entry}]
  (let [touched (into defines removes)]
    (-> (into []
              (keep (fn [e]
                      (let [e (-> e (update :defines #(reduce disj % touched))
                                  (update :removes #(reduce disj % touched)))]
                        (when (or (seq (:defines e)) (seq (:removes e))) e))))
              journal)
        (conj entry))))

(declare with-timeout)

;; ---------------------------------------------------------------------------
;; Bounded data: anything the agent hands the host is checked before the host
;; prints, compares or encodes it, since (range) would hang the host thread.

(defn json-data?
  "True when x is finite plain data -- nil, boolean, number, string,
   keyword, symbol, or maps/vectors/sets/seqs of those -- with at most
   max-nodes nodes and max-depth nesting. Realizes at most max-nodes
   elements of any lazy seq."
  ([x] (json-data? x 100000 64))
  ([x max-nodes max-depth]
   (let [n (volatile! 0)]
     (letfn [(walk [x d]
               (and (<= (vswap! n inc) max-nodes)
                    (<= d max-depth)
                    (cond
                      (or (nil? x) (boolean? x) (number? x) (string? x) (keyword? x) (symbol? x)) true
                      (map? x) (every? (fn [[k v]] (and (walk k (inc d)) (walk v (inc d)))) x)
                      (coll? x) (every? #(walk % (inc d)) (take (- (inc max-nodes) @n) x))
                      :else false)))]
       (walk x 0)))))

;; ---------------------------------------------------------------------------
;; Atom snapshot

(defn- edn-data? [v]
  (try
    (binding [*print-length* nil *print-level* nil *print-meta* false]
      (= v (edn/read-string (pr-str v))))
    (catch Throwable _ false)))

(defn atom-snapshot
  "{qualified-sym value} of every var holding an atom whose value is plain
   EDN. agent/system-prompt is persisted separately as SYSTEM.md."
  [ctx]
  (into (sorted-map)
        (for [[k v] (inventory ctx)
              :when (and (not= k 'agent/system-prompt) (instance? clojure.lang.IAtom v))
              :let [x (deref v)]
              ;; Realizing a lazy value can run agent code; keep it off
              ;; the host thread and bounded.
              :when (try (with-timeout 2000 #(and (json-data? x) (edn-data? x)))
                         (catch Throwable _ false))]
          [k x])))

(defn restore-atoms! [ctx snapshot]
  (doseq [[k x] snapshot
          :let [a (lookup ctx k)]
          :when (instance? clojure.lang.IAtom a)]
    (reset! a x)))

;; ---------------------------------------------------------------------------
;; Eval

(def output-cap 10000)

(defn cap [s]
  (if (> (count s) output-cap) (str (subs s 0 output-cap) "\n[output truncated]") s))

(defn- error-text [^Throwable e]
  (let [{:keys [line column]} (ex-data e)
        cause (ex-cause e)]
    (str (.getSimpleName (class e)) ": " (ex-message e)
         (when line (str " (line " line ", column " column ")"))
         (when (and cause (not= (ex-message cause) (ex-message e)))
           (str "\ncaused by " (.getSimpleName (class cause)) ": " (ex-message cause))))))

(defn with-timeout
  "Runs f on its own thread. JDK 21+ has no Thread.stop, so a runaway
   computation is abandoned, not killed; SCI exposes no threads or sleep,
   so only a pure busy loop can get there."
  [timeout-ms f]
  (let [^Future fut (future (f))]
    (try
      (.get fut (long timeout-ms) TimeUnit/MILLISECONDS)
      (catch TimeoutException _
        (future-cancel fut)
        (throw (ex-info (str "timed out after " timeout-ms " ms; the thread was abandoned and may still be spinning")
                        {::timeout true})))
      (catch ExecutionException e (throw (.getCause e))))))

(defn eval-code
  "Evaluates code form by form, starting in ns (default user); in-ns
   carries over between forms of one call. Returns {:value :out :error
   :forms}, where :forms holds {:code :ns :defines :removes} for each form
   that completed and changed vars -- the journal's unit, so a failure
   later in the same code doesn't lose or poison earlier defs. Printed
   output and the printed value are computed on the eval thread, so an
   infinite lazy seq hits the timeout instead of the host."
  ([ctx code timeout-ms] (eval-code ctx code timeout-ms 'user))
  ([ctx code timeout-ms start-ns]
   (let [out    (StringWriter.)
         forms  (atom [])
         result (try
                  (with-timeout timeout-ms
                    (fn []
                      (sci/binding [sci/ns (or (sci/find-ns ctx start-ns) (sci/create-ns start-ns))
                                    sci/out out sci/err out sci/in (StringReader. "")
                                    sci/print-length 200 sci/print-level 20]
                        (let [rdr (sci/source-reader code)]
                          (loop [v nil]
                            (let [ns-name      (sci/ns-name @sci/ns)
                                  [form src]   (sci/parse-next+string ctx rdr)]
                              (if (= ::sci/eof form)
                                (binding [*print-length* 200 *print-level* 20]
                                  {:value (pr-str v)})
                                (let [before (inventory ctx)
                                      v      (try (sci/eval-form ctx form)
                                                  (finally
                                                    (let [d (diff before (inventory ctx))]
                                                      (when (or (seq (:defines d)) (seq (:removes d)))
                                                        (swap! forms conj (assoc d :code src :ns ns-name))))))]
                                  (recur v)))))))))
                  (catch Throwable e {:error (error-text e)}))]
     (assoc result :out (str out) :forms @forms))))

(defn replay!
  "Re-evaluates journal entries in order, each in its recorded ns. Failures
   are retried once after the rest, since compaction can move a dependency
   later. Returns the entries that still failed, with :error."
  [ctx journal timeout-ms]
  (let [run   (fn [entries]
                (doall (keep (fn [e]
                               (let [r (eval-code ctx (:code e) timeout-ms (or (:ns e) 'user))]
                                 (when (:error r) (assoc e :error (:error r)))))
                             entries)))
        fails (run journal)]
    (if (seq fails) (vec (run (map #(dissoc % :error) fails))) [])))
