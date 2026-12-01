(ns uml-viewer.csharp-language.source-csharp-spec
  (:require [clojure.java.io :as io]
            [speclj.core :refer :all]
            [uml-viewer.csharp-language.source-csharp]
            [uml-viewer.source :as source]))

(defn- billing-dir []
  (let [dir (io/file (System/getProperty "java.io.tmpdir") (str "uml-cs-src-" (System/nanoTime)))]
    (io/make-parents (io/file dir "x"))
    (spit (io/file dir "Invoice.cs")
          (str "namespace Acme.Billing;\n"                      ; 1
               "\n"                                             ; 2
               "public partial class Invoice\n"                 ; 3
               "{\n"                                            ; 4
               "    public string Size => Total() switch { 0 => \"empty\", _ => \"some\" };\n" ; 5
               "\n"                                             ; 6
               "    public Invoice(int first) { Total(); }\n"   ; 7
               "\n"                                             ; 8
               "    [Obsolete]\n"                               ; 9
               "    public int Total()\n"                       ; 10
               "    {\n"                                        ; 11
               "        return IsCredit() ? 0 : 1;\n"           ; 12
               "    }\n"                                        ; 13
               "\n"                                             ; 14
               "    // public bool IsCredit() in a comment\n"   ; 15
               "    public class Line\n"                        ; 16
               "    {\n"                                        ; 17
               "        public bool IsCredit() => true;\n"      ; 18
               "    }\n"                                        ; 19
               "}\n"))
    (spit (io/file dir "Invoice.Credit.cs")
          (str "namespace Acme.Billing;\n"
               "\n"
               "public partial class Invoice\n"
               "{\n"
               "    private bool IsCredit() => false;\n"
               "}\n"))
    dir))

(defn- find-member [dir ns-name member]
  (source/member-source {:lang :csharp
                         :ns ns-name
                         :file (.getPath (io/file dir "Invoice.cs"))
                         :name member}))

(describe "csharp extractor"
  (it "finds a method declaration, not an earlier call to it"
    (let [found (find-member (billing-dir) "Acme.Billing.Invoice" "Total")]
      (should= :csharp (:lang found))
      (should= 10 (:line found))))

  (it "finds properties and constructors"
    (let [dir (billing-dir)]
      (should= 5 (:line (find-member dir "Acme.Billing.Invoice" "Size")))
      (should= 7 (:line (find-member dir "Acme.Billing.Invoice" "Invoice")))))

  (it "finds a member of a nested type inside that type"
    (let [found (find-member (billing-dir) "Acme.Billing.Invoice.Line" "IsCredit")]
      (should= 18 (:line found))))

  (it "opens the other file of a partial class when the member is there"
    (let [dir (billing-dir)
          found (find-member dir "Acme.Billing.Invoice" "IsCredit")]
      (should= (.getPath (io/file dir "Invoice.Credit.cs")) (:file found))
      (should= 5 (:line found))))

  (it "opens the file for a class with no member"
    (let [dir (billing-dir)
          found (find-member dir "Acme.Billing.Invoice" nil)]
      (should= (.getPath (io/file dir "Invoice.cs")) (:file found)))))
