(ns lesart.office-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [lesart.core :as lesart]
            [lesart.office :as office])
  (:import [java.io ByteArrayOutputStream]
           [java.util.zip ZipEntry ZipOutputStream]))

;; ---------------------------------------------------------------------------
;; Files

(defn- package ^bytes [parts]
  (let [out (ByteArrayOutputStream.)]
    (with-open [zip (ZipOutputStream. out)]
      (doseq [[name content] parts]
        (.putNextEntry zip (ZipEntry. ^String name))
        (.write zip (.getBytes (str content) "UTF-8"))
        (.closeEntry zip)))
    (.toByteArray out)))

(def ^:private relationships "http://schemas.openxmlformats.org/officeDocument/2006/relationships")

(defn- relations [targets]
  (str "<Relationships>"
       (str/join (for [[id target] targets]
                   (str "<Relationship Id='" id "' Target='" target "'"
                        (when (str/includes? target "://") " TargetMode='External'") "/>")))
       "</Relationships>"))

(defn- workbook
  "`sheets` is `{name {address value}}`, where a value is a number, a string or
  the XML of a cell in a vector."
  [sheets & [{:keys [names parts]}]]
  (package
   (merge
    {"xl/workbook.xml" (str "<workbook xmlns:r='" relationships "'><sheets>"
                            (str/join (map-indexed (fn [i [name]] (str "<sheet name='" name "' r:id='r" i "'/>")) sheets))
                            "</sheets><definedNames>"
                            (str/join (for [[name target] names]
                                        (str "<definedName name='" name "'>" target "</definedName>")))
                            "</definedNames></workbook>")
     "xl/_rels/workbook.xml.rels" (relations (map-indexed (fn [i _] [(str "r" i) (str "worksheets/s" i ".xml")]) sheets))
     "xl/sharedStrings.xml" "<sst><si><r><t>Tax </t></r><r><t>rate</t></r></si></sst>"}
    (into {} (map-indexed
              (fn [i [_ cells]]
                [(str "xl/worksheets/s" i ".xml")
                 (str "<worksheet><sheetData><row>"
                      (str/join (for [[address value] cells]
                                  (cond
                                    (vector? value) (str "<c r='" address "'>" (first value) "</c>")
                                    (= :shared value) (str "<c r='" address "' t='s'><v>0</v></c>")
                                    (string? value) (str "<c r='" address "' t='inlineStr'><is><t>" value "</t></is></c>")
                                    :else (str "<c r='" address "'><v>" value "</v></c>"))))
                      "</row></sheetData></worksheet>")])
              sheets))
    parts)))

(defn- formula [text] [(str "<f>" text "</f><v>0</v>")])

(defn- document [body & [parts]]
  (package (merge {"word/document.xml" (str "<w:document xmlns:w='w' xmlns:r='" relationships "'><w:body>" body "</w:body></w:document>")
                   "word/styles.xml" "<w:styles xmlns:w='w'><w:style w:styleId='berschrift1'><w:name w:val='heading 1'/></w:style></w:styles>"
                   "word/_rels/document.xml.rels" (relations {"l" "https://example.org/x"})}
                  parts)))

(defn- p [text & [style]]
  (str "<w:p>" (when style (str "<w:pPr><w:pStyle w:val='" style "'/></w:pPr>")) "<w:r><w:t>" text "</w:t></w:r></w:p>"))

(defn- budget [rate & [options]]
  (workbook {"Assumptions" {"A1" :shared "B1" rate}
             "Q1 2026" {"A1" "Paper" "B1" 100 "B2" 200
                        "B3" (formula "SUM(B1:B2)")
                        "B4" (formula "B3*(1+Assumptions!$B$1)")
                        "B5" (formula "ROUND(B4,2)")}}
            options))

(defn- read-file [path bytes] ((:read (office/reader)) path bytes))
(defn- by-name [{:keys [forms]}] (into {} (map (juxt :name identity)) forms))

;; ---------------------------------------------------------------------------

(deftest workbooks
  (let [found (by-name (read-file "b.xlsx" (budget 0.19)))]
    (is (= {:ns "b.xlsx" :kind :value :role :value :name "Assumptions!A1" :text "Tax rate"
            :defines #{"b.xlsx#Assumptions!A1"} :uses #{}}
           (found "Assumptions!A1")))
    (is (= "0.19" (:text (found "Assumptions!B1"))))
    (is (= {:kind :formula :text "=B3*(1+Assumptions!$B$1)"
            :uses #{"b.xlsx#Q1 2026!B3" "b.xlsx#Assumptions!B1"}}
           (select-keys (found "Q1 2026!B4") [:kind :text :uses])))
    (is (= #{"b.xlsx#Q1 2026!B1" "b.xlsx#Q1 2026!B2"} (:uses (found "Q1 2026!B3"))))))

(deftest what-formulas-refer-to
  (let [uses (fn [text]
               (-> (workbook {"S" {"A1" (formula text)}} {:names {"Rate" "Other!$C$3"}})
                   (->> (read-file "x")) by-name (get "S!A1") :uses
                   (->> (into (sorted-set) (map #(subs % 2))))))]
    (is (= #{"S!B1" "S!C2"} (uses "B1+$C$2")))
    (is (= #{"S!Z1" "S!AA1" "S!AB1"} (uses "SUM(Z1:AB1)")))
    (is (= #{"S!A1:B9999"} (uses "SUM($A$1:B9999)")) "a large range is one name")
    (is (= #{"S!C:D" "S!2:5"} (uses "SUM(C:D)+SUM($2:$5)")))
    (is (= #{"Bob's Q1!A1" "Other!B2"} (uses "'Bob''s Q1'!A1+Other!B2")))
    (is (= #{"Rate"} (uses "rate*2")))
    (is (= #{"S!B2"} (uses "['file:///x.ods'#$Other.A1:.B9]+B2")) "not what is in another file")
    (is (= #{} (uses "LOG10(5)&amp;\"A1\"&amp;TRUE+1E5+Unknown")) "neither functions, strings nor numbers")))

(deftest references-to-several-sheets
  (let [sheets (fn [f] {"Jan" {"A1" 1} "Feb 1" {} "Mar" {"A1" 3} "Sum" {"A1" (formula f)}})
        uses #(into (sorted-set) (map (fn [use] (subs use 2))) (:uses ((by-name (read-file "x" (workbook (sheets %)))) "Sum!A1")))]
    (is (= #{"Jan!A1" "Feb 1!A1" "Mar!A1"} (uses "SUM(Jan:Mar!A1)") (uses "SUM('Jan:Mar'!A1)") (uses "SUM('Jan':'Mar'!A1)")))
    (is (= #{"Feb 1!A1" "Mar!A1" "Sum!B1"} (uses "SUM('Feb 1:Mar'!A1)+B1")))
    (is (= #{"Mar!A1"} (uses "SUM(Gone:Mar!A1)")))))

(deftest shared-formulas-are-those-of-each-cell
  (let [found (by-name (read-file "x" (workbook
                                       {"S" {"B1" ["<f t='shared' ref='B1:C3' si='0'>A1*$D$1+'A1 x'!A1&amp;\"A1\"</f>"]
                                             "C3" ["<f t='shared' si='0'/>"]}})))]
    (is (= "=B3*$D$1+'A1 x'!B3&\"A1\"" (:text (found "S!C3"))))
    (is (= #{"x#S!B3" "x#S!D1" "x#A1 x!B3"} (:uses (found "S!C3"))))))

(deftest cells-without-an-address-are-the-next-ones
  (let [sheet "<worksheet><sheetData><row><c><v>1</v></c><c r='D1'><v>2</v></c><c><v>3</v></c></row><row/><row><c/><c><v>4</v></c></row></sheetData></worksheet>"]
    (is (= {"S!A1" "1" "S!D1" "2" "S!E1" "3" "S!B3" "4"}
           (update-vals (by-name (read-file "x" (workbook {"S" {}} {:parts {"xl/worksheets/s0.xml" sheet}}))) :text)))))

(deftest large-workbooks-are-read-in-part
  (let [cells (into {"B1" "Total" "C1" (formula "SUM(A1:A6000)")} (map (fn [i] [(str "A" (inc i)) i])) (range 6000))
        bytes (workbook {"S" cells})]
    (is (= {:names ["S!B1" "S!C1"] :error "Only 2 of 6002 cells: formulas and text"}
           (let [{:keys [forms error]} (read-file "x" bytes)] {:names (sort (map :name forms)) :error error})))
    (is (= 6002 (count (:forms ((:read (office/reader {:every-cell? true})) "x" bytes)))))))

(deftest documents
  (let [bytes (document (str (p "Draft") (p "Scope" "berschrift1") (p "We cover 2027.")
                             "<w:tbl><w:tr><w:tc>" (p "a") "</w:tc><w:tc>" (p "b") "</w:tc></w:tr></w:tbl>"
                             (p "Sources" "berschrift1")
                             "<w:p><w:hyperlink r:id='l'><w:r><w:t>here</w:t></w:r></w:hyperlink><w:del><w:r><w:delText>gone</w:delText></w:r></w:del></w:p>")
                        {"word/comments.xml" (str "<w:comments xmlns:w='w'>" (p "Really?") "</w:comments>")})]
    (is (= [[:document nil "Draft" #{"r.docx"}]
            [:section "Scope" "Scope\nWe cover 2027.\na | b" #{"r.docx#Scope"}]
            [:section "Sources" "Sources\nhere" #{"r.docx#Sources"}]
            [:part "comments" "Really?" #{"r.docx#comments"}]]
           (map (juxt :kind :name :text :defines) (:forms (read-file "r.docx" bytes)))))
    (is (= #{"https://example.org/x"} (:uses ((by-name (read-file "r.docx" bytes)) "Sources"))))))

(deftest comments-refer-to-their-cells
  (let [relation (fn [id type target]
                   (str "<Relationship Id='" id "' Type='" relationships "/" type "' Target='" target "'/>"))
        file (budget 0.19 {:parts {"xl/worksheets/_rels/s0.xml.rels"
                                   (str "<Relationships>" (relation "c" "comments" "../comments1.xml")
                                        (relation "t" "threadedComment" "../threadedComments/t1.xml") "</Relationships>")
                                   "xl/comments1.xml"
                                   (str "<comments><commentList>"
                                        "<comment ref='A1'><text><r><t>Ada: </t></r><r><t>from 2027?</t></r></text></comment>"
                                        "<comment ref='B1'><text><t>[Threaded comment] Your version of Excel</t></text></comment>"
                                        "</commentList></comments>")
                                   "xl/threadedComments/t1.xml"
                                   (str "<ThreadedComments><threadedComment ref='B1'><text>Why 19%?</text></threadedComment>"
                                        "<threadedComment ref='B1'><text>It is the law.</text></threadedComment></ThreadedComments>")}})
        forms (:forms ((:read (office/reader)) "b.xlsx" file))]
    (is (= [["Assumptions!A1 comment" "Ada: from 2027?" #{"b.xlsx#Assumptions!A1"}]
            ["Assumptions!B1 comment" "Why 19%?\nIt is the law." #{"b.xlsx#Assumptions!B1"}]]
           (map (juxt :name :text :uses) (filter #(= :comment (:kind %)) forms))))))

(deftest cells-in-content-controls
  (let [cell (fn [text] (str "<w:tc>" (p text) "</w:tc>"))
        file (document (str "<w:tbl><w:tr><w:sdt><w:sdtContent>" (cell "Title") "</w:sdtContent></w:sdt>" (cell "Date") "</w:tr></w:tbl>"))]
    (is (= ["Title | Date"] (map :text (:forms ((:read (office/reader)) "d.docx" file)))))))

(deftest documents-under-another-name
  (let [file (package {"_rels/.rels" (str "<Relationships><Relationship Id='a' Type='" relationships "/officeDocument' Target='/word/document2.xml'/></Relationships>")
                       "word/document2.xml" (str "<w:document xmlns:w='w'><w:body>" (p "Text") "</w:body></w:document>")})]
    (is (= ["Text"] (map :text (:forms ((:read (office/reader)) "d.docx" file)))))))

(deftest presentations
  (let [slide (fn [text] (str "<p:sld xmlns:p='p' xmlns:a='a'><a:p><a:r><a:t>" text "</a:t></a:r></a:p></p:sld>"))
        bytes (package {"ppt/presentation.xml" (str "<p:presentation xmlns:p='p' xmlns:r='" relationships "'><p:sldIdLst>"
                                                    "<p:sldId id='257' r:id='b'/><p:sldId id='256' r:id='a'/></p:sldIdLst></p:presentation>")
                        "ppt/_rels/presentation.xml.rels" (relations {"a" "slides/slide1.xml" "b" "/ppt/slides/slide2.xml"})
                        "ppt/slides/slide1.xml" (slide "One") "ppt/slides/slide2.xml" (slide "Two")
                        "ppt/slides/_rels/slide1.xml.rels" (relations {"n" "../notesSlides/n1.xml"})
                        "ppt/notesSlides/n1.xml" (slide "Say hello")})]
    (is (= [["Two" "Two" #{"t.pptx#slide-257"}] ["One" "One\nNotes:\nSay hello" #{"t.pptx#slide-256"}]]
           (map (juxt :name :text :defines) (:forms (read-file "t.pptx" bytes)))))))

(deftest text-that-is-there-twice-is-read-once
  (let [box (fn [text] (str "<w:txbxContent>" (p text) "</w:txbxContent>"))]
    (is (= ["Before\n" "In a box"]
           (->> (document (str (p "Before") "<w:p><AlternateContent><Choice>" (box "In a box") "</Choice><Fallback>"
                               (box "In a box") "</Fallback></AlternateContent></w:p>"))
                (read-file "r.docx") :forms first :text
                (re-find #"(?s)(Before\n)(.*)") rest)))))

(deftest part-names-in-other-spellings
  (let [parts (update-keys (with-open [zip (java.util.zip.ZipInputStream. (java.io.ByteArrayInputStream. (budget 1)))]
                             (loop [found {}]
                               (if-let [entry (.getNextEntry zip)]
                                 (recur (assoc found (.getName entry) (String. (.readAllBytes zip) "UTF-8")))
                                 found)))
                           #(str/upper-case (str/replace % "/" "\\")))]
    (is (= (:forms (read-file "b.xlsx" (budget 1))) (:forms (read-file "b.xlsx" (package parts)))))))

;; ---------------------------------------------------------------------------
;; LibreOffice

(defn- open-document [type body & [parts]]
  (package (merge {"mimetype" (str "application/vnd.oasis.opendocument." type)
                   "content.xml" (str "<office:document-content xmlns:office='o' xmlns:table='t' xmlns:text='x' xmlns:style='s'"
                                      " xmlns:draw='d' xmlns:presentation='p' xmlns:xlink='l'>"
                                      "<office:automatic-styles><style:style style:name='P1' style:parent-style-name='Title'/></office:automatic-styles>"
                                      "<office:body>" body "</office:body></office:document-content>")}
                  parts)))

(deftest open-document-spreadsheets
  (let [cell (fn [type value & [more]]
               (str "<table:table-cell office:value-type='" type "' office:" (case type "date" "date-value" "boolean" "boolean-value" "value")
                    "='" value "' " more "><text:p>shown</text:p></table:table-cell>"))
        text (fn [s & [more]] (str "<table:table-cell office:value-type='string' " more "><text:p>" s "</text:p></table:table-cell>"))
        formula (fn [f] (str "<table:table-cell office:value-type='float' office:value='1' table:formula=\"" f "\"/>"))
        row (fn [cells & [more]] (str "<table:table-row " more ">" cells "</table:table-row>"))
        bytes (open-document
               "spreadsheet"
               (str "<table:tracked-changes><table:table-row>" (text "gone") "</table:table-row></table:tracked-changes>"
                    "<table:table table:name='Assumptions'>"
                    (row (str (text "Tax<text:s text:c='2'/>rate") (cell "percentage" "0.19")))
                    "</table:table><table:table table:name='Q1 2026'>"
                    (row "<table:table-cell/>" "table:number-rows-repeated='3'")
                    "<table:table-row-group>"
                    (row (str "<table:table-cell table:number-columns-repeated='2'/>" (cell "float" "7" "table:number-columns-repeated='2'")
                              (cell "date" "2026-12-24") (cell "boolean" "true")
                              "<table:table-cell office:value-type='float' office:value='1'><office:annotation><text:p>Checked</text:p></office:annotation></table:table-cell>")
                         "table:number-rows-repeated='2'")
                    "</table:table-row-group>"
                    (row (str (formula "of:=SUM([.C4:.D5])*(1+[$Assumptions.$B$1])") (formula "of:=IF([.A6]&gt;1;&quot;a;[.B1]&quot;;Rate)")
                              (formula "of:=[$'Q1 2026'.A6]+['file:///x.ods'#$Sheet1.A1]+SUM({1;2|3;4})")))
                    (row "<table:table-cell table:number-columns-repeated='16384'/>" "table:number-rows-repeated='1048570'")
                    "</table:table><table:named-expressions>"
                    "<table:named-range table:name='Rate' table:cell-range-address='$Assumptions.$B$1'/>"
                    "</table:named-expressions>"))
        found (by-name (read-file "b.ods" bytes))]
    (is (= {"Assumptions!A1" "Tax  rate" "Assumptions!B1" "0.19"
            "Q1 2026!C4" "7" "Q1 2026!D4" "7" "Q1 2026!E4" "2026-12-24" "Q1 2026!F4" "TRUE" "Q1 2026!G4" "1"
            "Q1 2026!C5" "7" "Q1 2026!D5" "7" "Q1 2026!E5" "2026-12-24" "Q1 2026!F5" "TRUE" "Q1 2026!G5" "1"
            "Q1 2026!A6" "=SUM(C4:D5)*(1+Assumptions!$B$1)"
            "Q1 2026!B6" "=IF(A6>1,\"a;[.B1]\",Rate)"
            "Q1 2026!C6" "='Q1 2026'!A6+['file:///x.ods'#$Sheet1.A1]+SUM({1,2;3,4})"
            "Rate" "=Assumptions!$B$1" "comments" "Checked"}
           (update-vals found :text)))
    (is (= #{"b.ods#Q1 2026!C4" "b.ods#Q1 2026!D4" "b.ods#Q1 2026!C5" "b.ods#Q1 2026!D5" "b.ods#Assumptions!B1"}
           (:uses (found "Q1 2026!A6"))))
    (is (= #{"b.ods#Q1 2026!A6" "b.ods#Rate"} (:uses (found "Q1 2026!B6"))))
    (is (= #{"b.ods#Q1 2026!A6"} (:uses (found "Q1 2026!C6"))))
    (is (= #{"b.ods#Assumptions!B1"} (:uses (found "Rate"))))
    (is (= "1" (:result (found "Q1 2026!A6"))))
    (is (= [nil nil] (map :result [(found "Rate") (found "Assumptions!B1")])))))

(defn- refused
  "Why a file is not read, nil if it is."
  [bytes]
  (try (read-file "x" bytes) nil
       (catch clojure.lang.ExceptionInfo e (is (= ::office/unreadable (:type (ex-data e)))) (ex-message e))))

(deftest a-few-bytes-do-not-become-many-cells
  (let [sheet (fn [n] (open-document "spreadsheet"
                                     (str "<table:table table:name='S'><table:table-row table:number-rows-repeated='" n "'>"
                                          "<table:table-cell table:number-columns-repeated='" n "' office:value-type='float' office:value='1'/>"
                                          "</table:table-row></table:table>")))]
    (is (= "Too many cells" (refused (sheet 1000000))))))

(deftest open-document-texts
  (let [bytes (open-document
               "text"
               (str "<text:tracked-changes><text:p>gone</text:p></text:tracked-changes>"
                    "<text:p text:style-name='P1'>Report</text:p><text:p>By <text:span>Ada</text:span></text:p>"
                    "<text:h>Scope</text:h><text:p>We cover<text:tab/>2027.<text:note><text:note-citation>1</text:note-citation>"
                    "<text:note-body><text:p>Mostly.</text:p></text:note-body></text:note></text:p>"
                    "<text:list><text:list-item><text:p>One <text:a xlink:href='https://example.org/x'>link</text:a></text:p></text:list-item></text:list>"
                    "<table:table><table:table-row><table:table-cell><text:p>a</text:p></table:table-cell><table:table-cell><text:p>b</text:p></table:table-cell></table:table-row></table:table>")
               {"styles.xml" "<x xmlns:style='s' xmlns:text='x'><style:footer><text:p>Page</text:p></style:footer></x>"})
        forms (:forms (read-file "r.odt" bytes))]
    (is (= [[:section "Report" "Report\nBy Ada"]
            [:section "Scope" "Scope\nWe cover\t2027.\nOne link\na | b"]
            [:part "footnotes" "Mostly."]
            [:part "footer" "Page"]]
           (map (juxt :kind :name :text) forms)))
    (is (= #{"https://example.org/x"} (:uses (second forms))))))

(deftest open-document-presentations
  (is (= [["Hello" "Hello\nNotes:\nSmile" #{"t.odp#page1"}] ["end" "" #{"t.odp#end"}]]
         (map (juxt :name :text :defines)
              (:forms (read-file "t.odp" (open-document "presentation"
                                                        (str "<draw:page draw:name='page1'><draw:frame><draw:text-box><text:p>Hello</text:p></draw:text-box></draw:frame>"
                                                             "<presentation:notes><draw:frame><text:p>Smile</text:p></draw:frame></presentation:notes></draw:page>"
                                                             "<draw:page draw:name='end'/>"))))))))

(deftest hostile-files
  (let [error refused]
    (is (= "Not an Office file, or encrypted" (error (.getBytes "not a zip"))))
    (is (= "Not an Office file" (error (package {"a.txt" "a"}))))
    (is (= "Not an Office file" (error (open-document "graphics" ""))))
    (is (= "Not an Office file, or encrypted"
           (error (open-document "spreadsheet" "" {"META-INF/manifest.xml" "<m><encryption-data/></m>"}))))
    (is (= "Invalid XML in xl/workbook.xml" (error (package {"xl/workbook.xml" "<workbook><sheets>"}))))
    (testing "entities are not expanded, or read from elsewhere"
      (is (= "Invalid XML in xl/sharedStrings.xml"
             (error (budget 1 {:parts {"xl/sharedStrings.xml" "<!DOCTYPE x [<!ENTITY e SYSTEM 'file:///etc/passwd'>]><sst><si><t>&e;</t></si></sst>"}})))))
    (testing "nor is more unpacked than allowed"
      (with-redefs [office/max-unpacked-bytes 100]
        (is (= "Too large when unpacked" (error (budget 1))))))
    (testing "nor is deep nesting a problem"
      (is (some? (error (budget 1 {:parts {"xl/sharedStrings.xml" (str "<sst><si>" (str/join (repeat 200000 "<r>")))}})))))))

;; Comparing versions is up to others, such as Geschichte, with more tests.
(deftest rows-that-moved
  (let [{:keys [moves follow undo]} (office/reader)
        book (fn [rows total] (:forms (read-file "i.xlsx" (workbook {"Items" (into {"C1" (formula total)}
                                                                                   (map-indexed (fn [i text] [(str "A" (inc (long i))) text])) rows)}))))
        old (book ["Paper" "Ink" "Pens"] "LEN(A2)")
        new (book ["Paper" "Glue" "Ink" "Pens"] "LEN(A3)")
        moved (moves old new)
        followed (into {} (map (juxt (juxt :kind :name) (juxt :was :text))) (map (follow moved) old))]
    (is (= [{:sheet "Items" :inserted "2:2"}] moved))
    (is (= [{:sheet "Items" :deleted "2:2"}] (undo moved) (moves new old)))
    (is (= {[:value "Items!A1"] [nil "Paper"] [:value "Items!A3"] ["Items!A2" "Ink"] [:value "Items!A4"] ["Items!A3" "Pens"]
            [:formula "Items!C1"] [nil "=LEN(A3)"]}
           followed))
    (is (nil? (moves old old)))))

(deftest workbooks-in-a-project
  (let [cells (into {"B1" (formula "SUM(A1:A600)") "B2" (formula "A7+1")} (map (fn [i] [(str "A" (inc (long i))) i])) (range 600))
        files {"b.xlsx" (workbook {"S" cells}) "a.py" (.getBytes "x = 1") "bad.docx" (.getBytes "no")}
        project (lesart/project (keys files) files {:formats [:office]})]
    (is (= ["b.xlsx"] (keys (:files project))))
    (is (= {"bad.docx" "Not an Office file, or encrypted"} (:unreadable project)))
    (is (= [{:path "b.xlsx" :in "S!B1"} {:path "b.xlsx" :in "S!B2"}]
           (sort-by :in (lesart/uses project "b.xlsx#S!A7"))) "also by a large range")
    (is (= [{:path "b.xlsx" :in "S!B1"}] (lesart/uses project "b.xlsx#S!A8")))
    (is (= [[:formula :value "=A7+1"]] (map (juxt :kind :role :text) (lesart/definitions project "b.xlsx#S!B2"))))))
