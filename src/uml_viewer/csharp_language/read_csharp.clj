(ns uml-viewer.csharp-language.read-csharp
  "Declarations of one C# source file: namespaces, usings, types, their bases
  and public members. Works on a masked copy, so comments and literals never
  look like code, and every offset matches the original text."
  (:require [clojure.string :as str]
            [uml-viewer.graph :as graph]))

;; ---------------------------------------------------------------- masking

(defn- blank-char [c]
  (if (= c \newline) \newline \space))

(defn- char-at [^String s i]
  (when (< -1 i (count s)) (.charAt s i)))

(defn- quote-run [source i]
  (count (take-while #(= \" %) (map #(char-at source %) (range i (+ i 32))))))

(defn- raw-end
  "Index after a raw literal: three or more quotes, closed by the same run."
  [source i n]
  (let [run (quote-run source i)
        close (str/index-of source (apply str (repeat run \")) (+ i run))]
    (if close (+ close run) n)))

(defn- verbatim-end
  "Index after a verbatim literal, where `\"\"` is an escaped quote."
  [source i n]
  (loop [j (inc i)]
    (cond
      (>= j n) n
      (not= \" (char-at source j)) (recur (inc j))
      (= \" (char-at source (inc j))) (recur (+ j 2))
      :else (inc j))))

(defn- verbatim? [source i]
  (or (= \@ (char-at source (dec i)))
      (and (= \$ (char-at source (dec i))) (= \@ (char-at source (- i 2))))))

(defn- literal-end [source i c n]
  (cond
    (= c \') (graph/scan-quoted source i c n)
    (>= (quote-run source i) 3) (raw-end source i n)
    (verbatim? source i) (verbatim-end source i n)
    :else (graph/scan-quoted source i c n)))

(defn- mask-literal
  "Keep the first and last character of the literal at `i`, blank the rest."
  [source sb i end]
  (.append ^StringBuilder sb (char-at source i))
  (doseq [k (range (inc i) (dec end))]
    (.append ^StringBuilder sb (blank-char (char-at source k))))
  (when (> (dec end) i)
    (.append ^StringBuilder sb (char-at source (dec end))))
  end)

(defn- directive?
  "A `#` that starts a line: #if, #region, #nullable, ..."
  [source i]
  (let [start (inc (or (str/last-index-of source \newline (dec i)) -1))]
    (str/blank? (subs source start i))))

(defn- mask-step [source sb i n]
  (let [c (char-at source i)
        nxt (graph/next-char source i)]
    (cond
      (graph/line-comment? c nxt) (graph/mask-line-comment source sb i n)
      (graph/block-comment? c nxt) (graph/mask-block-comment source sb i n)
      (and (= c \#) (directive? source i)) (graph/mask-line-comment source sb i n)
      (#{\" \'} c) (mask-literal source sb i (literal-end source i c n))
      :else (do (.append ^StringBuilder sb c) (inc i)))))

(defn mask
  "`source` with comments, directives, and literal contents blanked."
  [source]
  (let [n (count source)
        sb (StringBuilder. n)]
    (loop [i 0]
      (if (>= i n)
        (str sb)
        (recur (mask-step source sb i n))))))

;; ---------------------------------------------------------------- brackets

(def ^:private partners {\{ \} \( \) \[ \] \< \>})

(defn- depth-step [open close depth c]
  (cond (= c open) (inc depth)
        (= c close) (dec depth)
        :else depth))

(defn matching
  "Index of the bracket that closes the one at `i` in `code`, or nil."
  [^String code i]
  (let [open (.charAt code i)
        close (partners open)]
    (loop [j (inc i) depth 1]
      (when (< j (count code))
        (let [depth (depth-step open close depth (.charAt code j))]
          (if (zero? depth) j (recur (inc j) depth)))))))

(defn- block-end [code i to]
  (min (or (matching code i) (dec to)) (dec to)))

(defn flatten-blocks
  "Text of `code` from `from` to `to` with the inside of every brace block blanked."
  [^String code from to]
  (let [sb (StringBuilder.)]
    (loop [i from]
      (if (>= i to)
        (str sb)
        (let [c (.charAt code i)]
          (if (= c \{)
            (let [close (block-end code i to)]
              (.append sb c)
              (doseq [k (range (inc i) close)] (.append sb (blank-char (.charAt code k))))
              (.append sb (.charAt code close))
              (recur (inc close)))
            (do (.append sb c) (recur (inc i)))))))))

(defn- header-end
  "Index of the `{` or `;` that ends a type header starting at `i`."
  [^String code i n]
  (loop [j i depth 0]
    (if (>= j n)
      n
      (let [c (.charAt code j)]
        (cond
          (#{\( \<} c) (recur (inc j) (inc depth))
          (#{\) \>} c) (recur (inc j) (max 0 (dec depth)))
          (and (zero? depth) (#{\{ \;} c)) j
          :else (recur (inc j) depth))))))

;; ---------------------------------------------------------------- bases and ops

(defn- split-top
  "Pieces of `text` cut at commas outside angle brackets and parentheses."
  [text]
  (loop [[c & more] (seq text) depth 0 cur [] acc []]
    (cond
      (nil? c) (conj acc (apply str cur))
      (#{\< \(} c) (recur more (inc depth) (conj cur c) acc)
      (#{\> \)} c) (recur more (dec depth) (conj cur c) acc)
      (and (= c \,) (zero? depth)) (recur more depth [] (conj acc (apply str cur)))
      :else (recur more depth (conj cur c) acc))))

(defn- bare-name [text]
  (-> text (str/replace #"^\s*global::" "") (str/split #"[<(]") first str/trim))

(defn bases-of
  "Names in the base list of a type header, without generic arguments."
  [header]
  (let [head (first (str/split header #"\bwhere\b" 2))]
    (if-let [colon (str/index-of head ":")]
      (->> (split-top (subs head (inc colon))) (map bare-name) (remove str/blank?) vec)
      [])))

(def ^:private ident "[A-Za-z_]\\w*")
;; A method's type-parameter list never nests: `Load<T>`, `Map<TKey, TValue>`.
(def ^:private generic-args "(?:<[\\w\\s,]*>)?")
(def ^:private public-method
  (re-pattern (str "\\bpublic\\b[^;{}()=]*?\\b(" ident ")\\s*" generic-args "\\s*\\(")))
(def ^:private public-property
  (re-pattern (str "\\bpublic\\b[^;{}()=]*?\\b(" ident ")\\s*(?:\\{|=>)")))
(def ^:private any-method (re-pattern (str "\\b(" ident ")\\s*" generic-args "\\s*\\(")))
(def ^:private any-property (re-pattern (str "\\b(" ident ")\\s*\\{")))
(def ^:private not-a-member
  #"\b(?:class|struct|interface|record|enum|delegate|event|operator|new|this|base|typeof|nameof|default)\b")

(defn- hits [re text]
  (let [m (re-matcher re text)]
    (loop [acc []]
      (if (.find m)
        (recur (conj acc {:at (.start m) :end (.end m) :name (.group m 1) :text (.group m 0)}))
        acc))))

(defn- member-patterns [kind]
  (case kind
    :enum []
    :interface [any-method any-property]
    [public-method public-property]))

(defn- auto-property?
  "`{ get; set; }`: accessors with no body hold no code to score."
  [code from {:keys [end text]}]
  (when (str/ends-with? text "{")
    (let [open (+ from (dec end))
          close (or (matching code open) open)]
      (not (re-find #"\{|=>" (subs code (inc open) close))))))

(defn- skipped-member? [code from kind type-name hit]
  (or (= (:name hit) type-name)
      (re-find not-a-member (:text hit))
      (and (not= :interface kind) (auto-property? code from hit))))

(defn ops-of
  "Members declared in the body between `from` and `to`, in source order: the
  public ones that hold code, or every member of an interface."
  [code from to kind type-name]
  (let [top (str/replace (flatten-blocks code from to) #"\[[^\]]*\]" #(apply str (repeat (count %) \space)))]
    (->> (member-patterns kind)
         (mapcat #(hits % top))
         (remove #(skipped-member? code from kind type-name %))
         (sort-by :at)
         (map :name)
         distinct
         (mapv (fn [n] {:name n})))))

;; ---------------------------------------------------------------- declarations

(def ^:private modifiers
  "(?:public|private|protected|internal|static|sealed|abstract|partial|readonly|unsafe|new|file|ref)")
(def ^:private type-head
  (str "\\b((?:" modifiers "\\s+)*)(class|interface|struct|enum|record(?:\\s+struct|\\s+class)?)\\s+(" ident ")"))
(def ^:private type-re (re-pattern type-head))
(def ^:private decl-re
  (re-pattern (str "\\b(?:(global)\\s+)?using\\s+(static\\s+)?(?:(" ident ")\\s*=\\s*)?((?:global::)?[\\w.]+)[^;{}]*;"
                   "|\\bnamespace\\s+([\\w.]+)\\s*([;{])"
                   "|" type-head)))

(defn- kind-of [text]
  (case text
    "class" :class
    "interface" :interface
    "struct" :struct
    "enum" :enum
    :record))

(defn- blank-spans
  "`text` (which starts at `offset`) with each `[start end)` span blanked."
  [text offset spans]
  (let [chars (char-array text)]
    (doseq [[s e] spans
            k (range (max 0 (- s offset)) (min (count text) (- e offset)))]
      (aset chars k (blank-char (aget chars k))))
    (String. chars)))

(declare read-type)

(defn- nested-types
  "Types declared directly in the body between `from` and `to`, and theirs."
  [code from to ctx]
  (let [top (flatten-blocks code from to)
        m (re-matcher type-re top)]
    (loop [acc []]
      (if (.find m)
        (let [real (doto (re-matcher type-re code) (.region (+ from (.start m)) to))]
          (.lookingAt real)
          (recur (into acc (:types (read-type code real ctx 1)))))
        acc))))

(defn- type-span [code name-end]
  (let [n (count code)
        hend (header-end code name-end n)
        body? (= \{ (char-at code hend))]
    {:header (subs code name-end (min hend n))
     :open (when body? hend)
     :end (inc (if body? (block-end code hend n) (min hend (dec n))))}))

(defn- read-type
  "The type matched by `m` (groups from `g`: modifiers, kind, name) and its nested types."
  [code m ctx g]
  (let [mods (or (.group m (int g)) "")
        kind (kind-of (str/replace (.group m (int (+ g 1))) #"\s+.*" ""))
        name (.group m (int (+ g 2)))
        {:keys [header open end]} (type-span code (.end m (int (+ g 2))))
        path (conj (:path ctx) name)
        nested (if open (nested-types code (inc open) (dec end) (assoc ctx :path path)) [])]
    {:types (into [{:name name
                    :path path
                    :kind kind
                    :namespace (:ns ctx)
                    :partial (boolean (re-find #"\bpartial\b" mods))
                    :bases (bases-of header)
                    :ops (if open (ops-of code (inc open) (dec end) kind name) [])
                    :usings (:usings ctx)
                    :start (.start m)
                    :text (blank-spans (subs code (.start m) end) (.start m)
                                       (map (juxt :start :end) nested))
                    :end end}]
                  nested)
     :end end}))

(defn- record-namespace [acc ctx]
  (if (str/blank? (:ns ctx))
    acc
    (update-in acc [:namespace-usings (:ns ctx)] (fnil into []) (:usings ctx))))

(defn- using-of [m]
  {:name (str/replace (.group m 4) #"^global::" "")
   :alias (.group m 3)
   :static (boolean (.group m 2))})

(declare walk)

(defn- on-using [m ctx acc]
  (if (.group m 1)
    [(.end m) ctx (update acc :global-usings conj (using-of m))]
    [(.end m) (update ctx :usings conj (using-of m)) acc]))

(defn- on-namespace [code m ctx acc]
  (let [ns (graph/ns-join (:ns ctx) (.group m 5))]
    (if (= ";" (.group m 6))
      [(.end m) (assoc ctx :ns ns) acc]
      (let [open (dec (.end m))
            close (block-end code open (count code))]
        [(inc close) ctx (walk code (inc open) close (assoc ctx :ns ns) acc)]))))

(defn- on-type [code m ctx acc]
  (let [{:keys [types end]} (read-type code m ctx 7)]
    [end ctx (update acc :types into types)]))

(defn- on-match [code m ctx acc]
  (cond
    (.group m 4) (on-using m ctx acc)
    (.group m 5) (on-namespace code m ctx acc)
    :else (on-type code m ctx acc)))

(defn- walk
  "Usings, namespaces, and types between `from` and `to`."
  [code from to ctx acc]
  (let [m (doto (re-matcher decl-re code) (.region from to))]
    (if (.find m)
      (let [[next-from ctx acc] (on-match code m ctx acc)]
        (recur code next-from to ctx acc))
      (record-namespace acc ctx))))

(defn read-file
  "Declarations of the C# `source`:
  `{:types [...] :global-usings [...] :namespace-usings {ns [using ...]}}`.
  A type is `{:name :path :kind :namespace :partial :bases :ops :usings :start :end :text}`.
  `:path` is the chain of enclosing type names. `:text` is the masked
  declaration with nested types blanked, starting at offset `:start`."
  [source]
  (let [code (mask source)
        acc (walk code 0 (count code)
                  {:ns "" :usings [] :path []}
                  {:types [] :global-usings [] :namespace-usings {}})]
    (update acc :namespace-usings
            #(into {} (map (fn [[k v]] [k (vec (distinct v))])) %))))
