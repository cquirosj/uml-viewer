(ns uml-viewer.csharp-language.read-csharp-spec
  (:require [clojure.string :as str]
            [speclj.core :refer :all]
            [uml-viewer.csharp-language.read-csharp :as read-cs]))

(defn- types-by-name [source]
  (into {} (map (juxt #(str/join "." (:path %)) identity)) (:types (read-cs/read-file source))))

(describe "csharp reader"
  (it "blanks comments and literal contents at the same offsets"
    (let [source (str "var a = \"class A {\"; // class B\n"
                      "var b = @\"class \"\"C\"\" {\"; /* class D */\n"
                      "var c = $\"class {E} {{\"; var d = '{';\n"
                      "var e = \"\"\"\nclass F {\n\"\"\";\n"
                      "#region class G\n")
          code (read-cs/mask source)]
      (should= (count source) (count code))
      (should-not (re-find #"class" code))
      (should-not (re-find #"\{" code))
      (should= (count (re-seq #"\n" source)) (count (re-seq #"\n" code)))))

  (it "finds the bracket that closes an opening one, or nil when none does"
    (should= 8 (read-cs/matching "{ { } ( }" 0))
    (should= 8 (read-cs/matching "f(a, (b))" 1))
    (should= 4 (read-cs/matching "<T<U>>" 2))
    (should-be-nil (read-cs/matching "{ { }" 0)))

  (it "reads file-scoped and block namespaces and nested types"
    (let [file (str "namespace Acme.Billing;\n\n"
                    "public class Invoice\n{\n"
                    "    public class Line { }\n"
                    "    private record struct Key(int Id);\n"
                    "}\n"
                    "public enum Status { Open, Paid }\n")
          blocks (str "namespace Acme\n{\n"
                      "    namespace Shipping\n    {\n"
                      "        public interface IParcel { }\n"
                      "        internal sealed partial class Parcel<T> where T : class { }\n"
                      "    }\n}\n"
                      "class Loose { }\n")
          a (types-by-name file)
          b (types-by-name blocks)]
      (should= #{"Invoice" "Invoice.Line" "Invoice.Key" "Status"} (set (keys a)))
      (should= "Acme.Billing" (:namespace (a "Invoice.Line")))
      (should= :class (:kind (a "Invoice")))
      (should= :record (:kind (a "Invoice.Key")))
      (should= :enum (:kind (a "Status")))
      (should= #{"IParcel" "Parcel" "Loose"} (set (keys b)))
      (should= "Acme.Shipping" (:namespace (b "Parcel")))
      (should= :interface (:kind (b "IParcel")))
      (should (:partial (b "Parcel")))
      (should= "" (:namespace (b "Loose")))))

  (it "reads base lists without generic arguments or constraints"
    (let [t ((types-by-name (str "namespace N;\n"
                                 "public class Repo<T> : Base<T, int>, Acme.Core.IRepo<T>, IDisposable\n"
                                 "    where T : class, new()\n{ }\n"
                                 "public record Money(decimal Amount) : Value(Amount);\n"))
             "Repo")
          money ((types-by-name "namespace N;\npublic record Money(decimal Amount) : Value(Amount);\n") "Money")]
      (should= ["Base" "Acme.Core.IRepo" "IDisposable"] (:bases t))
      (should= ["Value"] (:bases money))))

  (it "lists public members as ops, and every member of an interface"
    (let [by-name (types-by-name
                    (str "namespace N;\n"
                         "public class Invoice\n{\n"
                         "    public Invoice(int first) { }\n"
                         "    public int Total() { return Size > 0 ? 1 : 0; }\n"
                         "    public async Task<List<int>> LoadAsync<T>(T id) => await Fetch(id);\n"
                         "    public string Size => \"x\";\n"
                         "    public int Count { get; private set; }\n"
                         "    public int Limit { get => _limit; set { _limit = value; } }\n"
                         "    public static Invoice operator +(Invoice a, Invoice b) => a;\n"
                         "    private int Hidden() { return 1; }\n"
                         "    internal void Shared() { }\n"
                         "    public class Line { public bool IsCredit() => true; }\n"
                         "}\n"
                         "public interface IPayable\n{\n"
                         "    decimal Due();\n"
                         "    string Name { get; }\n"
                         "}\n"))]
      ;; an auto-property holds no code, so nothing scores it
      (should= ["Total" "LoadAsync" "Size" "Limit"] (map :name (:ops (by-name "Invoice"))))
      (should= ["IsCredit"] (map :name (:ops (by-name "Invoice.Line"))))
      (should= ["Due" "Name"] (map :name (:ops (by-name "IPayable"))))))

  (it "reads usings, aliases, static and global usings, scoped to their namespace block"
    (let [parsed (read-cs/read-file
                   (str "global using System.Linq;\n"
                        "using System.Collections.Generic;\n"
                        "using Money = Acme.Core.Money;\n"
                        "using static Acme.Core.Guard;\n"
                        "namespace Acme.Billing\n{\n"
                        "    using Acme.Shipping;\n"
                        "    class Invoice { }\n"
                        "}\n"
                        "namespace Acme.Other\n{\n"
                        "    class Report { }\n"
                        "}\n"))
          by-name (into {} (map (juxt :name identity)) (:types parsed))]
      (should= ["System.Linq"] (map :name (:global-usings parsed)))
      (should= #{"System.Collections.Generic" "Acme.Core.Money" "Acme.Core.Guard" "Acme.Shipping"}
               (set (map :name (:usings (by-name "Invoice")))))
      (should= "Money" (:alias (some #(when (= "Acme.Core.Money" (:name %)) %)
                                     (:usings (by-name "Invoice")))))
      (should-not (some #(= "Acme.Shipping" (:name %)) (:usings (by-name "Report"))))
      (should= {"Acme.Billing" #{"System.Collections.Generic" "Acme.Core.Money" "Acme.Core.Guard"
                                 "Acme.Shipping"}
                "Acme.Other" #{"System.Collections.Generic" "Acme.Core.Money" "Acme.Core.Guard"}}
               (into {} (map (fn [[k v]] [k (set (map :name v))])) (:namespace-usings parsed)))))

  (it "keeps a type's own text and leaves out its nested types"
    (let [by-name (types-by-name (str "namespace N;\n"
                                      "class Outer\n{\n"
                                      "    Parcel p;\n"
                                      "    class Inner { Ledger l; }\n"
                                      "}\n"))]
      (should (str/includes? (:text (by-name "Outer")) "Parcel"))
      (should-not (str/includes? (:text (by-name "Outer")) "Ledger"))
      (should (str/includes? (:text (by-name "Outer.Inner")) "Ledger")))))
