(ns bsless.prrr
  (:refer-clojure :exclude [str pr with-out-str pr-str binding]))

(set! *warn-on-reflection* true)

(defmacro ^:private str1
  [x]
  (let [o (with-meta (gensym) {:tg "Object"})]
    `(let [~o ~x]
       (if (nil? ~o) "" (.toString ~o)))))

(defn- ^:private emit-append-sb
  "Symbolic!"
  [sb x]
  (assert (symbol? sb))
  (cond
    (nil? x) nil
    (or (int? x) (double? x) (boolean? x) (string? x)) `(.append ~sb ~x)
    (or (keyword? x) (symbol? x)) (emit-append-sb sb (clojure.core/str x))
    :else
    (let [o (with-meta (gensym) {:tg "Object"})]
      `(let [~o ~x]
         (if (nil? ~o) nil (.append ~sb (.toString ~o)))))))

(defn- emit-append-all
  [xs]
  (let [sb (with-meta (gensym "sb__") {:tag "StringBuilder"})]
    `(let [~sb (new StringBuilder)]
       (do ~@(map (fn [x] (emit-append-sb sb x)) xs)
           (.toString ~sb)))))

(defn sbrf
  (^StringBuilder []
   (new StringBuilder))
  (^String [^StringBuilder sb]
   (.toString sb))
  (^StringBuilder [^StringBuilder sb ^Object o]
   (.append sb o)))

(defn str
  {:inline
   (fn
     ([] "")
     ([x] `(str1 ~x))
     ([x & xs] (emit-append-all (cons x xs))))}
  (^String [] "")
  (^String [^Object x]
   (if (nil? x) "" (. x (toString))))
  (^String [x & ys]
   (sbrf (reduce sbrf (StringBuilder. (clojure.core/str x)) ys))))

(defn pr-on
  ([x w print-dup?]
   (if print-dup?
     (print-dup x w)
     (print-method x w)))
  ([x w]
   (if *print-dup*
     (print-dup x w)
     (print-method x w))
   nil))

(defn space
  {:inline (fn [w] `(java.io.Writer/.append ~w \space))}
  [^java.io.Writer w]
  (.append w \space))

(defn- pr-to*
  [^java.io.Writer w x xs]
  (let [print-dup? *print-dup*]
    (pr-on x w print-dup?)
    (run! (fn [x]
            (space w)
            (pr-on x w print-dup?)) xs)))

(defn pr-to
  {:inline
   (fn
     ([_] nil)
     ([w x] `(pr-on ~x ~w))
     ([w x & xs]
      (let [print-dup? (gensym "print-dup__")
            code (interpose `(space ~w) (map (fn [x] `(pr-on ~x ~w ~print-dup?)) (cons x xs)))]
        `(let [~print-dup? *print-dup*] ~@code))))}
  ([_] nil)
  ([w x] (pr-on x w))
  ([w x & xs]
   (pr-to* w x xs)))

(defn pr
  "Prints the object(s) to the output stream that is the current value
  of *out*.  Prints the object(s), separated by spaces if there is
  more than one.  By default, pr and prn print in a way that objects
  can be read by the reader"
  {:dynamic true
   :inline
   (fn
     ([x] `(pr-to *out* ~x))
     ([x & xs]
      `(let [out# *out*]
         (pr-to out# ~x ~@xs))))}
  ([] nil)
  ([x]
   (pr-to *out* x))
  ([x & more]
   (pr-to* *out* x more)))

(def ^:private ^String system-newline
     (System/getProperty "line.separator"))

(defn newline
  "Writes a platform-specific newline to *out*"
  {:inline
   (fn
     ([] `(java.io.Writer/.append *out* ~system-newline))
     ([out] `(java.io.Writer/.append ~out ~system-newline)))}
  ([^java.io.Writer out]
   (. out (append system-newline))
   nil)
  ([]
   (. *out* (append system-newline))
   nil))

(defn flush
  "Flushes the output stream that is the current value of
  *out*"
  {:inline
   (fn
     ([] `(java.io.Writer/.flush *out*))
     ([out] `(java.io.Writer/.flush ~out)))}
  ([^java.io.Writer out]
   (java.io.Writer/.flush out)
   nil)
  ([]
   (. *out* (flush))
   nil))

(defn nf
  {:inline
   (fn
     ([] `(let [out# *out*]
            (newline out#)
            (when *flush-on-newline*
              (flush out#))))
     ([out] `(let [out# ~out]
               (newline out#)
               (when *flush-on-newline*
                 (flush out#)))))}
  ([^java.io.Writer o]
   (newline o)
   (when *flush-on-newline*
     (flush o)))
  ([]
   (nf *out*)))

(defn prn
  "Same as pr followed by (newline). Observes *flush-on-newline*"
  {:inline
   (fn
     ([] `(do (nf) nil))
     ([x & xs]
      `(let [out# *out*]
         (pr-to out# ~x ~@xs)
         (nf out#))))}
  ([] (nf)
   nil)
  ([x]
   (let [out *out*]
     (pr-to out x)
     (nf out)))
  ([x & more]
   (let [out *out*]
     (pr-to* out x more)
     (nf out))))

(defmacro binding
  "binding => var-symbol init-expr

  Creates new bindings for the (already-existing) vars, with the
  supplied initial values, executes the exprs in an implicit do, then
  re-establishes the bindings that existed before.  The new bindings
  are made in parallel (unlike let); all init-exprs are evaluated
  before the vars are bound to their new values."
  {:added "1.0"}
  [bindings & body]
  (let [var-ize (fn [var-vals]
                  (loop [ret [] vvs (seq var-vals)]
                    (if vvs
                      (recur  (conj (conj ret `(var ~(first vvs))) (second vvs))
                              (next (next vvs)))
                      (seq ret))))]
    `(let []
       (push-thread-bindings ~(apply hash-map (var-ize bindings)))
       (try
         ~@body
         (finally
           (pop-thread-bindings))))))

(defn print
  "Prints the object(s) to the output stream that is the current value
  of *out*.  print and println produce output for human consumption."
  {:inline (fn [& xs]
             `(binding [*print-readably* nil]
                (pr ~xs)))}
  [& more]
  (binding [*print-readably* nil]
    (apply pr more)))

(defmacro with-out-str
  "Evaluates exprs in a context in which *out* is bound to a fresh
  StringWriter.  Returns the string created by any nested printing
  calls."
  {:added "1.0"}
  [& body]
  `(let [s# (new java.io.StringWriter)]
     (binding [*out* s#]
       ~@body
       (str s#))))

(defn pr-str
  "pr to a string, returning it"
  {:tag String
   :added "1.0"
   :static true
   :inline
   (fn [& xs]
     `(with-out-str
        (pr ~@xs)))}
  [& xs]
  (with-out-str
    (apply pr xs)))

print-str

(comment
  (dotimes [_ 10]
    (time
     (dotimes [_ 1e7]
       (clojure.core/pr-str "1"))))

  (dotimes [_ 10]
    (time
     (dotimes [_ 1e7]
       (pr-str "1"))))

  (dotimes [_ 10]
    (time
     (dotimes [_ 1e7]
       (clojure.core/pr-str "1" "2" "3" "4" "5"))))

  (dotimes [_ 10]
    (time
     (dotimes [_ 1e7]
       (pr-str "1" "2" "3" "4" "5")))))

(comment
  (require '[clj-async-profiler.core :as prof])
  (prof/serve-ui 8888)
  (prof/profile
   (dotimes [_ 10]
     (time
      (dotimes [_ 1e7]
        (pr-str 1 2 3)))))
  )
