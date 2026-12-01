(ns uml-viewer.csharp-language.source-csharp
  "C# LanguageSource: find a member's declaration inside its own type, in any
  file of a partial type. Calls, comments, strings, and nested types are not
  declarations."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [uml-viewer.csharp-language.read-csharp :as read-cs]
            [uml-viewer.graph :as graph]
            [uml-viewer.source :as source])
  (:import [java.util.regex Pattern]))

(def ^:private not-a-type
  (str "(?!(?:return|await|new|throw|yield|else|case|var|in|is|as|using|goto|if|while|for"
       "|foreach|switch|when|not|and|or|class|struct|interface|record|enum|namespace)\\b)"))

(def ^:private lead
  "Line start, inline attributes, then modifiers and a type."
  (str "(?m)^[ \\t]*(?:\\[[^\\]\\n]*\\][ \\t]*)*(?:" not-a-type "[\\w<>\\[\\],.?]+[ \\t]+)+"))

(defn- patterns [member-name]
  (let [q (Pattern/quote (str member-name))]
    [(str lead q "\\s*(?:<[\\w\\s,]*>)?\\s*\\(")
     (str lead q "\\s*(?:\\{|=>)")
     (str "(?m)^[ \\t]*~" q "\\s*\\(")]))

(defn- find-in [text member-name]
  (some (fn [p]
          (let [m (.matcher (Pattern/compile p) text)]
            (when (.find m) (.start m))))
        (patterns member-name)))

(defn- type-named [text ns-name]
  (some #(when (= ns-name (graph/ns-join (:namespace %) (str/join "." (:path %)))) %)
        (:types (read-cs/read-file text))))

(defn member-start
  "Index of the declaration of `member-name` in the type `ns-name` of `text`, or nil."
  [text ns-name member-name]
  (when (and text (seq (str member-name)))
    (when-let [t (type-named text ns-name)]
      (when-let [at (find-in (:text t) member-name)]
        (+ (:start t) at)))))

(defn- sibling-files
  "`file` first, then the other C# files in its directory."
  [file]
  (let [f (io/file file)
        others (->> (.listFiles (.getParentFile (.getAbsoluteFile f)))
                    (filter #(str/ends-with? (.getName %) ".cs"))
                    (remove #(= (.getName %) (.getName f)))
                    (sort-by #(.getName %)))]
    (cons f others)))

(def impl
  (source/start-source #(member-start %1 (:ns %2) (:name %2)) sibling-files))

(source/register! :csharp impl)
