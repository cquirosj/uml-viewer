(ns uml-viewer.csharp-language.graph-csharp
  "C# LanguageGraph: one class per namespace that declares types, and one per
  type, nested types included. `:ns` is the C# namespace or `Namespace.Type`,
  the names crapper and mutator write. Usings are namespace dependencies,
  base lists are inheritance or implements, and project types named in a
  type's own text are dependencies."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [uml-viewer.csharp-language.read-csharp :as read-cs]
            [uml-viewer.graph :as graph]))

;; ---------------------------------------------------------------- files

(def ^:private skipped-dirs #{"bin" "obj" "node_modules" "packages" "TestResults" "Migrations"})
(def ^:private test-dirs #{"test" "tests" "spec" "specs" "__tests__"})
(def ^:private test-suffixes ["Tests" "Test" "Specs" "Spec"])
(def ^:private generated-suffixes [".g.cs" ".g.i.cs" ".Designer.cs" ".designer.cs" "AssemblyInfo.cs"])

(defn- canonical [file]
  (.getCanonicalFile (io/file file)))

(defn- relative [root file]
  (str/replace (str (.relativize (.toPath root) (.toPath file))) #"\\" "/"))

(defn- test-name? [s]
  (boolean (some #(str/ends-with? s %) test-suffixes)))

(defn- skipped-dir?
  "Build output, hidden directories, and test projects (`Acme.Tests`, `Acme.UnitTests`)."
  [seg]
  (or (contains? skipped-dirs seg)
      (contains? test-dirs seg)
      (str/starts-with? seg ".")
      (some test-name? (str/split seg #"\."))))

(defn- cs-source? [root file]
  (let [name (.getName file)
        dirs (butlast (str/split (relative root file) #"/"))]
    (and (.isFile file)
         (str/ends-with? name ".cs")
         (not (test-name? (subs name 0 (- (count name) 3))))
         (not-any? #(str/ends-with? name %) generated-suffixes)
         (not-any? skipped-dir? dirs))))

(defn- cs-files [root]
  (graph/source-files root cs-source?))

(defn- parse-file [file]
  (let [parsed (read-cs/read-file (slurp file))]
    (assoc parsed
      :file file
      :types (mapv #(assoc % :file file) (:types parsed)))))

;; ---------------------------------------------------------------- project model

(defn full-name
  "`Namespace.Outer.Inner` of type `t`."
  [t]
  (graph/ns-join (:namespace t) (str/join "." (:path t))))

(defn- home-first
  "Parts of a partial type, the file named after the type first."
  [parts]
  (sort-by (juxt #(not= (str (:name %) ".cs") (.getName (:file %)))
                 #(.getPath (:file %)))
           parts))

(defn- merge-parts [parts]
  (let [[home :as parts] (home-first parts)]
    (assoc home
      :ops (vec (distinct (mapcat :ops parts)))
      :bases (vec (distinct (mapcat :bases parts)))
      :usings (vec (distinct (mapcat :usings parts)))
      :text (str/join "\n" (map :text parts)))))

(defn- project-types [files]
  (->> (mapcat :types files)
       (group-by full-name)
       (sort-by key)
       (mapv (comp merge-parts val))))

(defn- parents-of
  "`A.B.C` and each enclosing namespace, down to the global namespace."
  [ns]
  (loop [n ns acc []]
    (if (str/blank? n)
      (conj acc "")
      (recur (subs n 0 (or (str/last-index-of n ".") 0)) (conj acc n)))))

(defn- scopes
  "Names a simple name inside `t` is looked up under, innermost first."
  [t]
  (concat (->> (rest (reductions conj [] (:path t)))
               reverse
               (map #(graph/ns-join (:namespace t) (str/join "." %))))
          (parents-of (:namespace t))))

(defn- alias-target [usings name]
  (let [[head more] (str/split name #"\." 2)]
    (some (fn [u]
            (when (= head (:alias u))
              (if more (str (:name u) "." more) (:name u))))
          usings)))

(defn- opened [usings global]
  (->> (concat usings global) (remove :alias) (remove :static) (map :name)))

(defn- resolve-type
  "Project type that `name` means inside `t`, or nil."
  [project t name]
  (let [name (str/replace name #"^global::" "")
        candidates (concat (map #(graph/ns-join % name) (scopes t))
                           (keep identity [(alias-target (:usings t) name)])
                           (map #(graph/ns-join % name) (opened (:usings t) (:global project))))]
    (some (:index project) candidates)))

;; ---------------------------------------------------------------- edges

(def ^:private name-re #"(?<![\w.])(?:global::)?[A-Za-z_]\w*(?:\.[A-Za-z_]\w*)*")

(defn- prefixes [dotted]
  (let [parts (str/split dotted #"\.")]
    (map #(str/join "." (take % parts)) (range (count parts) 0 -1))))

(defn- refs
  "Project types `t` names in its own text."
  [project t]
  (->> (re-seq name-re (:text t))
       distinct
       (keep (fn [token] (some #(resolve-type project t %) (prefixes token))))
       distinct))

(defn- base-kind [t target]
  (if (and (= :interface (:kind target)) (not= :interface (:kind t)))
    :implements
    :inheritance))

(defn- base-edges [project id-of t]
  (for [b (:bases t)
        :let [target (resolve-type project t b)]
        :when target]
    {:from (id-of t) :to (id-of target) :kind (base-kind t target)}))

(defn- dependency-edges [project id-of t]
  (for [target (refs project t)]
    {:from (id-of t) :to (id-of target) :kind :dependency}))

(defn- using-target [project ns-id {:keys [name]}]
  (cond
    (contains? (:namespaces project) name) (ns-id name)
    (get (:index project) name) (ns-id name)
    :else (keyword name)))

(defn- using-edges [project ns-id]
  (for [[ns usings] (:namespace-usings project)
        :when (contains? (:namespaces project) ns)
        u usings]
    {:from (ns-id ns) :to (using-target project ns-id u) :kind :dependency}))

;; ---------------------------------------------------------------- classes

(defn- qualified
  "`full` under `ns-prefix`, unless it already starts with it."
  [ns-prefix full]
  (if (or (str/blank? ns-prefix)
          (= full ns-prefix)
          (str/starts-with? full (str ns-prefix ".")))
    full
    (graph/ns-join ns-prefix full)))

(defn- last-segment [dotted]
  (last (str/split dotted #"\.")))

(defn- class-map [m]
  (cond-> (assoc m :lang :csharp :file (graph/relative-path (:file m)))
    (empty? (:ops m)) (dissoc :ops)))

(defn- namespace-class [ns-id ns file]
  (class-map {:id (ns-id ns) :name (last-segment ns) :ns ns :file file}))

(defn- type-class [id-of t]
  (class-map (cond-> {:id (id-of t) :name (:name t) :ns (full-name t) :file (:file t)
                      :ops (mapv (fn [{:keys [name]}] {:name name :text name}) (:ops t))}
               (= :interface (:kind t)) (assoc :stereotype :interface))))

(defn- index-project [files]
  (let [types (project-types files)]
    {:types types
     :index (into {} (map (juxt full-name identity)) types)
     :namespaces (set (remove str/blank? (map :namespace types)))
     :global (vec (distinct (mapcat :global-usings files)))
     :namespace-usings (apply merge-with into (map :namespace-usings files))
     :ns-files (into {} (for [t (reverse types)] [(:namespace t) (:file t)]))}))

(defn scan-csharp
  "Classes and edges for the C# sources under `root`."
  [root opts]
  (let [ns-prefix (or (:ns-prefix opts) (:prefix opts))
        ns-id #(graph/id-of (qualified ns-prefix %) (:prefix opts))
        id-of (comp ns-id full-name)
        project (index-project (mapv parse-file (cs-files (canonical root))))
        types (:types project)
        edges (->> (concat (mapcat #(base-edges project id-of %) types)
                           (mapcat #(dependency-edges project id-of %) types)
                           (using-edges project ns-id))
                   (remove #(= (:from %) (:to %)))
                   distinct
                   vec)
        classes (into (mapv type-class (repeat id-of) types)
                      (for [ns (sort (:namespaces project))
                            :when (not (get (:index project) ns))]
                        (namespace-class ns-id ns (get (:ns-files project) ns))))
        project-ids (set (map :id classes))]
    {:classes (into classes (->> (map :to edges) (remove project-ids) distinct (map graph/foreign-class)))
     :edges edges}))

(defrecord CSharpGraph []
  graph/LanguageGraph
  (scan [_ root opts] (scan-csharp root opts)))

(def impl (->CSharpGraph))

(graph/register! :csharp impl)
