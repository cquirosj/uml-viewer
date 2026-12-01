(ns uml-viewer.csharp-language.graph-csharp-spec
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [speclj.core :refer :all]
            [uml-viewer.csharp-language.graph-csharp]
            [uml-viewer.graph :as graph]))

(defn- spit-file [dir rel content]
  (let [f (io/file dir rel)]
    (io/make-parents f)
    (spit f content)
    f))

(defn- temp-solution []
  (io/file (System/getProperty "java.io.tmpdir") (str "uml-cs-" (System/nanoTime))))

(defn- scan [dir opts]
  (let [g (graph/scan (graph/lookup :csharp) dir opts)]
    {:by-id (into {} (map (juxt :id identity) (:classes g)))
     :edges (set (map (juxt :from :to :kind) (:edges g)))}))

(defn- shop []
  (let [dir (temp-solution)]
    (spit-file dir "src/Acme.Domain/Billing/Invoice.cs"
               (str "using System.Collections.Generic;\n"
                    "using Acme.Domain.Shipping;\n\n"
                    "namespace Acme.Domain.Billing;\n\n"
                    "public class Invoice : IPayable\n{\n"
                    "    private readonly List<Parcel> _parcels = new();\n"
                    "    public Money Due() => new Money(0);\n"
                    "    public int Total() { return _parcels.Count; }\n"
                    "    private int Hidden() => 1;\n"
                    "    public class Line { public Invoice Owner { get; set; } }\n"
                    "}\n"))
    (spit-file dir "src/Acme.Domain/Billing/IPayable.cs"
               (str "namespace Acme.Domain.Billing;\n\n"
                    "public interface IPayable : INamed\n{\n    Money Due();\n}\n"
                    "public interface INamed\n{\n    string Name { get; }\n}\n"))
    (spit-file dir "src/Acme.Domain/Money.cs"
               "namespace Acme.Domain;\n\npublic record Money(decimal Amount);\n")
    (spit-file dir "src/Acme.Domain/Shipping/Item.cs"
               "namespace Acme.Domain.Shipping;\n\npublic abstract class Item { }\n")
    (spit-file dir "src/Acme.Domain/Shipping/Parcel.cs"
               (str "namespace Acme.Domain.Shipping;\n\n"
                    "public partial class Parcel : Item, System.IDisposable\n{\n"
                    "    public void Dispose() { }\n}\n"))
    (spit-file dir "src/Acme.Domain/Shipping/Parcel.Weight.cs"
               (str "namespace Acme.Domain.Shipping;\n\n"
                    "public partial class Parcel\n{\n    public int Weight() => 1;\n}\n"))
    (spit-file dir "src/Acme.Domain/obj/Debug/net10.0/Acme.Domain.AssemblyInfo.cs"
               "namespace Acme.Generated;\nclass Attr { }\n")
    (spit-file dir "src/Acme.Domain/View.g.cs" "namespace Acme.Generated;\nclass View { }\n")
    (spit-file dir "tests/Acme.Domain.Tests/InvoiceTests.cs"
               "namespace Acme.Domain.Tests;\npublic class InvoiceTests { }\n")
    (spit-file dir "src/Acme.Domain.UnitTests/More.cs"
               "namespace Acme.Domain.UnitTests;\npublic class More { }\n")
    dir))

(describe "csharp graph"
  (it "makes one class per namespace and per type, named the way crapper and mutator name them"
    (let [{:keys [by-id]} (scan (shop) {:prefix "Acme"})]
      (should= #{:Domain :Domain.Money
                 :Domain.Billing :Domain.Billing.Invoice :Domain.Billing.Invoice.Line
                 :Domain.Billing.IPayable :Domain.Billing.INamed
                 :Domain.Shipping :Domain.Shipping.Item :Domain.Shipping.Parcel
                 :System.Collections.Generic}
               (set (keys by-id)))
      (should= "Acme.Domain.Billing.Invoice" (:ns (by-id :Domain.Billing.Invoice)))
      (should= "Acme.Domain.Billing.Invoice.Line" (:ns (by-id :Domain.Billing.Invoice.Line)))
      (should= "Acme.Domain.Billing" (:ns (by-id :Domain.Billing)))
      (should= "Line" (:name (by-id :Domain.Billing.Invoice.Line)))
      (should= "Billing" (:name (by-id :Domain.Billing)))
      (should= :csharp (:lang (by-id :Domain.Billing.Invoice)))
      (should (str/ends-with? (:file (by-id :Domain.Billing.Invoice)) "Billing/Invoice.cs"))
      (should (:foreign (by-id :System.Collections.Generic)))))

  (it "lists public members as ops and marks interfaces"
    (let [{:keys [by-id]} (scan (shop) {:prefix "Acme"})]
      (should= ["Due" "Total"] (map :name (:ops (by-id :Domain.Billing.Invoice))))
      (should= [] (map :name (:ops (by-id :Domain.Billing.Invoice.Line))))
      (should= ["Due"] (map :name (:ops (by-id :Domain.Billing.IPayable))))
      (should= :interface (:stereotype (by-id :Domain.Billing.IPayable)))
      (should-not (:stereotype (by-id :Domain.Billing.Invoice)))
      (should-not (:ops (by-id :Domain.Billing)))))

  (it "merges a partial class written across files"
    (let [{:keys [by-id]} (scan (shop) {:prefix "Acme"})
          parcel (by-id :Domain.Shipping.Parcel)]
      (should= ["Dispose" "Weight"] (map :name (:ops parcel)))
      (should (str/ends-with? (:file parcel) "Shipping/Parcel.cs"))))

  (it "links bases, type references, and usings"
    (let [{:keys [edges]} (scan (shop) {:prefix "Acme"})]
      (should (contains? edges [:Domain.Billing.Invoice :Domain.Billing.IPayable :implements]))
      (should (contains? edges [:Domain.Billing.IPayable :Domain.Billing.INamed :inheritance]))
      (should (contains? edges [:Domain.Shipping.Parcel :Domain.Shipping.Item :inheritance]))
      (should (contains? edges [:Domain.Billing.Invoice :Domain.Shipping.Parcel :dependency]))
      (should (contains? edges [:Domain.Billing.Invoice :Domain.Money :dependency]))
      (should (contains? edges [:Domain.Billing.IPayable :Domain.Money :dependency]))
      (should (contains? edges [:Domain.Billing.Invoice.Line :Domain.Billing.Invoice :dependency]))
      (should (contains? edges [:Domain.Billing :Domain.Shipping :dependency]))
      (should (contains? edges [:Domain.Billing :System.Collections.Generic :dependency]))
      (should-not (some (fn [[from to]] (= from to)) edges))
      (should-not (some (fn [[_ to]] (= :System.IDisposable to)) edges))))

  (it "skips test projects, build output, and generated files"
    (let [{:keys [by-id]} (scan (shop) {:prefix "Acme"})]
      (should-not (some #(str/includes? (name %) "Tests") (keys by-id)))
      (should-not (some #(str/includes? (name %) "Generated") (keys by-id)))))

  (it "resolves aliases, static usings, and qualified names"
    (let [dir (temp-solution)]
      (spit-file dir "Core/Guard.cs" "namespace Acme.Core;\npublic static class Guard { }\n")
      (spit-file dir "Core/Ledger.cs" "namespace Acme.Core;\npublic class Ledger { }\n")
      (spit-file dir "Core/Clock.cs" "namespace Acme.Core;\npublic class Clock { }\n")
      (spit-file dir "App/Report.cs"
                 (str "using L = Acme.Core.Ledger;\n"
                      "using static Acme.Core.Guard;\n"
                      "namespace Acme.App;\n"
                      "public class Report\n{\n"
                      "    L ledger;\n"
                      "    Acme.Core.Clock clock;\n"
                      "}\n"))
      (let [{:keys [edges]} (scan dir {:prefix "Acme"})]
        (should (contains? edges [:App.Report :Core.Ledger :dependency]))
        (should (contains? edges [:App.Report :Core.Clock :dependency]))
        (should (contains? edges [:App :Core.Guard :dependency]))
        (should (contains? edges [:App :Core.Ledger :dependency])))))

  (it "joins a namespace under a source prefix it does not already start with"
    (let [{:keys [by-id]} (scan (shop) {:prefix "shop" :ns-prefix "shop.dotnet"})]
      (should (contains? by-id :dotnet.Acme.Domain.Billing.Invoice))
      (should= "Acme.Domain.Billing.Invoice" (:ns (by-id :dotnet.Acme.Domain.Billing.Invoice)))))

  (it "keeps a type outside any namespace as its own name"
    (let [dir (temp-solution)]
      (spit-file dir "Program.cs" "var app = new App();\napp.Run();\nclass App { public void Run() { } }\n")
      (let [{:keys [by-id]} (scan dir {})]
        (should= "App" (:ns (by-id :App)))
        (should= ["Run"] (map :name (:ops (by-id :App))))))))
