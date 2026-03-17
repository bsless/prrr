(ns bsless.prrr
  (:refer-clojure
   :exclude
   [binding
    flush
    newline
    pr
    pr-str
    print
    print-str
    println-str
    prn
    prn-str
    str
    with-out-str])
  (:import
   (io.github.bsless.prrr StringWriter)))

(comment
  (StringWriter/printEscaped "abc" (java.io.Writer/nullWriter)))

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

(defn print-dup*
  {:inline
   (fn [w & xs]
     `(do ~@(map (fn [x] `(print-dup ~x ~w)) xs)))}
  ([w x0]
   (print-dup x0 w))
  ([w x0 x1]
   (print-dup x0 w)
   (print-dup x1 w))
  ([w x0 x1 x2]
   (print-dup x0 w)
   (print-dup x1 w)
   (print-dup x2 w))
  ([w x0 x1 x2 x3]
   (print-dup x0 w)
   (print-dup x1 w)
   (print-dup x2 w)
   (print-dup x3 w))
  ([w x0 x1 x2 x3 x4]
   (print-dup x0 w)
   (print-dup x1 w)
   (print-dup x2 w)
   (print-dup x3 w)
   (print-dup x4 w))
  ([w x0 x1 x2 x3 x4 & xs]
   (print-dup x0 w)
   (print-dup x1 w)
   (print-dup x2 w)
   (print-dup x3 w)
   (print-dup x4 w)
   (doseq [x xs]
     (print-dup x w))))

(defn print-method*
  {:inline
   (fn [w & xs]
     `(do ~@(map (fn [x] `(print-method ~x ~w)) xs)))}
  ([w x0]
   (print-method x0 w))
  ([w x0 x1]
   (print-method x0 w)
   (print-method x1 w))
  ([w x0 x1 x2]
   (print-method x0 w)
   (print-method x1 w)
   (print-method x2 w))
  ([w x0 x1 x2 x3]
   (print-method x0 w)
   (print-method x1 w)
   (print-method x2 w)
   (print-method x3 w))
  ([w x0 x1 x2 x3 x4]
   (print-method x0 w)
   (print-method x1 w)
   (print-method x2 w)
   (print-method x3 w)
   (print-method x4 w))
  ([w x0 x1 x2 x3 x4 & xs]
   (print-method x0 w)
   (print-method x1 w)
   (print-method x2 w)
   (print-method x3 w)
   (print-method x4 w)
   (doseq [x xs]
     (print-method x w))))

(defn pr-on*
  {:inline
   (fn [w print-dup? & xs]
     `(if ~print-dup?
        (print-dup* ~w ~@xs)
        (print-method* ~w ~@xs)))}
  ([w print-dup? x0]
   (if print-dup?
     (print-dup* w x0)
     (print-method* w x0)))
  ([w print-dup? x0 x1]
   (if print-dup?
     (print-dup* w x0 x1)
     (print-method* w x0 x1)))
  ([w print-dup? x0 x1 x2]
   (if print-dup?
     (print-dup* w x0 x1 x2)
     (print-method* w x0 x1 x2)))
  ([w print-dup? x0 x1 x2 x3]
   (if print-dup?
     (print-dup* w x0 x1 x2 x3)
     (print-method* w x0 x1 x2 x3)))
  ([w print-dup? x0 x1 x2 x3 x4]
   (if print-dup?
     (print-dup* w x0 x1 x2 x3 x4)
     (print-method* w x0 x1 x2 x3 x4)))
  ([w print-dup? x0 x1 x2 x3 x4 & xs]
   (if print-dup?
     (apply print-dup* w x0 x1 x2 x3 x4 xs)
     (apply print-method* w x0 x1 x2 x3 x4 xs))))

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

(defn prn-str
  "prn to a string, returning it"
  {:tag String
   :added "1.0"
   :static true}
  [& xs]
  (with-out-str
    (apply prn xs)))

(defn print-str
  "print to a string, returning it"
  {:tag String
   :added "1.0"
   :static true}
  [& xs]
  (with-out-str
    (apply print xs)))

(defn println-str
  "println to a string, returning it"
  {:tag String
   :added "1.0"
   :static true}
  [& xs]
  (with-out-str
    (apply println xs)))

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


(def ^{:tag String
       :doc "Returns escape string for char or nil if none"
       :added "1.0"}
  char-escape-string0
  {\newline "\\n"
   \tab  "\\t"
   \return "\\r"
   \" "\\\""
   \\  "\\\\"
   \formfeed "\\f"
   \backspace "\\b"})

(defn write-escaped-string0
  [^String s ^java.io.Writer w]
  (.append w \")
  (dotimes [n (count s)]
    (let [c (.charAt s n)
          e (char-escape-string0 c)]
      (if e (.write w e) (.append w c))))
  (.append w \"))


(defn write-escaped-string1
  [^String s ^java.io.Writer w]
  (.append w \")
  (dotimes [n (.length s)]
    (let [c (.charAt s n)]
      (case c
        \newline (.write w "\\n")
        \tab  (.write w "\\t")
        \return (.write w "\\r")
        \" (.write w "\\\"")
        \\  (.write w "\\\\")
        \formfeed (.write w "\\f")
        \backspace (.write w "\\b")
        (.append w c))))
  (.append w \"))


(comment
  (do
    (println "------------------")
    (dotimes [_ 10]
      (time
       (dotimes [_ 1e7]
         (let [w (java.io.Writer/nullWriter)]
           (write-escaped-string0 "abcdefghijklmnopqrstuvwxyz\n" w)))))
    (println "------------------")
    (dotimes [_ 10]
      (time
       (dotimes [_ 1e7]
         (let [w (java.io.Writer/nullWriter)]
           (write-escaped-string1 "abcdefghijklmnopqrstuvwxyz\n" w)))))
    (println "------------------")
    (dotimes [_ 10]
      (time
       (dotimes [_ 1e7]
         (let [w (java.io.Writer/nullWriter)]
           (StringWriter/writeEscaped "abcdefghijklmnopqrstuvwxyz\n" w)))))))

(comment
  (require '[clj-async-profiler.core :as prof])
  (prof/serve-ui 8888)
  (prof/profile
   (dotimes [_ 10]
     (time
      (dotimes [_ 1e7]
        (pr-str 1 2 3)))))
  )
