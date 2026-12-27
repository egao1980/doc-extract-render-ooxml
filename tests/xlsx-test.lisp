(in-package #:doc-extract-render-ooxml/tests)

(deftest-parametrize column-names
    ((col name)
     (0 "A") (25 "Z") (26 "AA") (51 "AZ") (52 "BA") (701 "ZZ") (702 "AAA") (16383 "XFD"))
  (ok (string= name (ooxml::column-name col))))

(deftest-parametrize excel-serials
    ((value type serial date1904)
     ("1900-01-01" :date 1 nil)
     ("1900-02-28" :date 59 nil)
     ("1900-03-01" :date 61 nil)
     ("2025-11-30" :date 45991 nil)
     ("2025-11-30T12:00:00" :datetime 91983/2 nil)
     ("1904-01-02" :date 1 t)
     ("06:00:00" :time 1/4 nil)
     (5400 :duration 1/16 nil))
  (ok (= serial (ooxml:excel-serial value type :date1904 date1904))))

(deftest-parametrize sheet-names
    ((title taken name)
     ("Sales" () "Sales")
     ("Sales" (list "sales") "Sales (2)")
     ("Q1/Q2: [draft]" () "Q1_Q2_ _draft_")
     ("" () "Sheet1")
     (nil (list "Sheet1") "Sheet2")
     ("'quoted'" () "quoted")
     ("abcdefghijklmnopqrstuvwxyz0123456789" () "abcdefghijklmnopqrstuvwxyz01234"))
  (ok (string= name (ooxml:sheet-name title taken))))

(deftest-parametrize plain-numbers
    ((text number-p)
     ("120" t) ("-1.5e3" t) ("98.25" t) ("0.5" t) ("0" t)
     ("007" nil) ("1." nil) (".5" nil) ("1,000" nil) ("" nil) ("-" nil)
     ("1234567890123456" nil) ("12 " nil))
  (ok (eq number-p (and (ooxml::%plain-number-p text) t))))

(deftest xlsx-round-trip
  (let* ((octets (render:render-document (sample-workbook) :xlsx))
         (doc (reread octets :xlsx))
         (sections (doc-sections doc)))
    (testing "package"
      (ok (= #x50 (aref octets 0)))
      (ok (equal '("Sales" "Notes" "Q1_Q2_ _draft_" "Empty")
                 (mapcar #'dx:section-title sections)))
      (ok (equal '(:state :hidden) (dx:block-attrs (second sections))))
      (ok (null (dx:section-children (fourth sections))))
      (ok (equal "Quarterly report"
                 (dx:document-metadata-title (dx:extracted-document-metadata doc)))))
    (let ((tb (first-table (first sections))))
      (testing "strings and general numbers"
        (ok (equal "region" (cell-text tb 0 0)))
        (ok (equal "120" (cell-text tb 1 1)))
        (ok (equal '(:value-type :number :value 120) (cell-attrs tb 1 1)))
        (ok (equal "Süd – café" (cell-text tb 2 0)))
        (ok (equal "007" (cell-text tb 3 0)))
        (ok (equal "123" (cell-text tb 3 1)))
        (ok (equal "  padded " (cell-text tb 4 0)))
        (ok (equal "line one
line two" (cell-text tb 6 0))))
      (testing "booleans"
        (ok (equal "TRUE" (cell-text tb 3 2))))
      (testing "number formats"
        (ok (equal "12.5%" (cell-text tb 1 2)))
        (ok (equal '(:value-type :number :value 0.125d0 :number-format "0.0%")
                   (cell-attrs tb 1 2)))
        (ok (equal "1,234.50" (cell-text tb 2 2))))
      (testing "dates and times"
        (ok (equal "2025-11-30" (cell-text tb 1 3)))
        (ok (equal "2025-11-30T00:00:00" (getf (cell-attrs tb 1 3) :value)))
        (ok (equal "2025-12-01T14:05:09" (getf (cell-attrs tb 2 3) :value)))
        (ok (equal "yyyy-mm-dd h:mm:ss" (getf (cell-attrs tb 2 3) :number-format)))
        (ok (equal '(:value-type :time :value "14:30:00" :number-format "h:mm:ss")
                   (cell-attrs tb 3 3)))
        (ok (equal "1900-02-28T00:00:00" (getf (cell-attrs tb 4 2) :value)))
        (ok (equal '(:value-type :duration :value 5400 :number-format "[h]:mm:ss")
                   (cell-attrs tb 4 3))))
      (testing "merged cells"
        (ok (= 2 (dx:table-cell-col-span (cell-at tb 5 0))))
        (ok (= 1 (length (dx:table-block-merged tb))))))
    (testing "escaped text"
      (ok (equal "R&D <only>" (cell-text (first-table (second sections)) 0 0))))))

(deftest xlsx-second-render-is-stable
  (testing "render → parse → render keeps every cell"
    (let* ((once (reread (render:render-document (sample-workbook) :xlsx) :xlsx))
           (twice (reread (render:render-document once :xlsx) :xlsx)))
      (ok (equal (dx:document-text once :layer :all)
                 (dx:document-text twice :layer :all))))))

;;; #9: the attrs decide the cell type, the text never does.
(deftest xlsx-types-from-attrs
  (let* ((doc (dx:make-extracted-document
               :blocks (list (table 1 5 (list (cell 0 0 "120")
                                              (cell 0 1 (tx "120" :value-type :number :value 120))
                                              (cell 0 2 "TRUE")
                                              (cell 0 3 (tx "FALSE" :value-type :boolean :value nil))
                                              (cell 0 4 "-1.5e3"))))))
         (octets (render:render-document doc :xlsx))
         (once (first-table (first (doc-sections (reread octets :xlsx)))))
         (twice (first-table (first (doc-sections
                                     (reread (render:render-document (reread octets :xlsx) :xlsx)
                                             :xlsx))))))
    (dolist (tb (list once twice))
      (ok (equal '("120" "120" "TRUE" "FALSE" "-1.5e3")
                 (loop for c below 5 collect (cell-text tb 0 c))))
      (ok (equal '(nil (:value-type :number :value 120) nil (:value-type :boolean :value nil) nil)
                 (loop for c below 5 collect (cell-attrs tb 0 c)))
          "text without attrs stays a string"))))

(deftest xlsx-date1904
  (let* ((doc (dx:make-extracted-document
               :blocks (list (table 1 1 (list (cell 0 0 (tx "2025-11-30" :value-type :date
                                                                           :value "2025-11-30")))))))
         (back (reread (render:render-document doc :xlsx :date1904 t) :xlsx))
         (tb (first-table (first (doc-sections back)))))
    (ok (equal "2025-11-30T00:00:00" (getf (cell-attrs tb 0 0) :value)))))

(deftest xlsx-no-tables
  (let ((back (reread (render:render-document
                       (dx:make-extracted-document :blocks (list (tx "just text")))
                       :xlsx)
                      :xlsx)))
    (ok (equal '("Sheet1") (mapcar #'dx:section-title (doc-sections back))))))

(deftest xlsx-illegal-characters
  (let ((doc (dx:make-extracted-document
              :blocks (list (table 1 1 (list (cell 0 0 (format nil "a~cb" (code-char 1)))))))))
    (testing "dropped by default"
      (ok (equal "ab" (cell-text (first-table (first (doc-sections
                                                      (reread (render:render-document doc :xlsx)
                                                              :xlsx))))
                                 0 0))))
    (testing ":error signals; use-value replaces"
      (let ((ooxml:*illegal-xml-characters* :error))
        (ok (signals (render:render-document doc :xlsx) 'ooxml:illegal-xml-character))
        (let ((octets (handler-bind ((ooxml:illegal-xml-character
                                       (lambda (c) (declare (ignore c)) (use-value "?"))))
                        (render:render-document doc :xlsx))))
          (ok (equal "a?b" (cell-text (first-table (first (doc-sections (reread octets :xlsx))))
                                      0 0))))))))

(deftest xlsx-to-stream
  (let ((path (uiop:tmpize-pathname (merge-pathnames "ooxml-test.xlsx" (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (with-open-file (out path :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :supersede)
             (render:render-document (sample-workbook) :xlsx :stream out))
           (ok (equal '("Sales" "Notes" "Q1_Q2_ _draft_" "Empty")
                      (mapcar #'dx:section-title (doc-sections (reread path :xlsx))))))
      (uiop:delete-file-if-exists path))))

;;; Gold: what openpyxl reads from the written file (make-gold.py).

(defparameter +xlsx-expected+
  ;; sheet, state, merged ranges, cells: (ref data-type value number-format bold)
  '(("Sales" "visible" ("A6:B6")
     (("A1" "s" "region" "General" t) ("B1" "s" "q1" "General" t)
      ("C1" "s" "share" "General" t) ("D1" "s" "booked" "General" t)
      ("A2" "s" "North" "General" nil) ("B2" "n" "120" "General" nil)
      ("C2" "n" "0.125" "0.0%" nil) ("D2" "d" "2025-11-30T00:00:00" "yyyy-mm-dd" nil)
      ("A3" "s" "Süd – café" "General" nil) ("B3" "n" "98.25" "General" nil)
      ("C3" "n" "1234.5" "#,##0.00" nil)
      ("D3" "d" "2025-12-01T14:05:09" "yyyy-mm-dd h:mm:ss" nil)
      ("A4" "s" "007" "General" nil) ("B4" "s" "123" "General" nil)
      ("C4" "b" "TRUE" "General" nil) ("D4" "d" "14:30:00" "h:mm:ss" nil)
      ("A5" "s" "  padded " "General" nil) ("B5" "n" "-1500.0" "General" nil)
      ("C5" "d" "1900-02-28T00:00:00" "yyyy-mm-dd" nil)
      ("D5" "d" "5400.0" "[h]:mm:ss" nil)
      ("A6" "s" "merged across" "General" nil)
      ("A7" "s" "line one
line two" "General" nil)))
    ("Notes" "hidden" () (("A1" "s" "R&D <only>" "General" nil)))
    ("Q1_Q2_ _draft_" "visible" () (("A1" "s" "a" "General" nil) ("B1" "n" "1" "General" nil)))
    ("Empty" "visible" () ())))

(deftest xlsx-openpyxl-gold
  (let ((octets (render:render-document (sample-workbook) :xlsx)))
    (ok (check-written-fixture octets "written/report.xlsx")
        "render matches the frozen written file")
    (let ((gold (read-gold "openpyxl-gold.sexp")))
      (ok (with-agreement ("openpyxl")
            (agree "sheet names" (mapcar #'first +xlsx-expected+)
                   (mapcar (lambda (s) (getf s :title)) (getf gold :sheets)))
            (agree "core title" "Quarterly report" (getf gold :title))
            (agree "core creator" "Ada" (getf gold :creator))
            (loop for (name state merged cells) in +xlsx-expected+
                  for sheet in (getf gold :sheets)
                  do (agree (format nil "~a state" name) state (getf sheet :state))
                     (agree (format nil "~a merged" name) merged (getf sheet :merged))
                     (let ((read (getf sheet :cells)))
                       (agree (format nil "~a cell count" name)
                              (length cells)
                              (length read))
                       (dolist (c cells)
                         (agree (format nil "~a!~a" name (first c))
                                c (find (first c) read :key #'first :test #'string=))))))
          "openpyxl reads what was written"))))

(deftest xlsx-libreoffice-opens
  (let ((csv (soffice-convert (render:render-document (sample-workbook) :xlsx) "xlsx" "csv")))
    (if (null csv)
        (skip "LibreOffice not installed")
        (progn
          (ok (search "region" csv))
          (ok (search "North" csv))))))

(deftest-parametrize text-widths
    ((text width)
     ("" 0) ("abc" 3) ("line one
line two!" 9) ("日本語" 6) ("ｱ" 1) ("Ａ" 2))
  (ok (= width (ooxml::text-width text))))

(deftest-parametrize column-widths
    ((chars width)
     (0 nil) (6 nil) (7 9) (10 12) (200 80))
  (ok (eql width (ooxml::column-width chars))))

(deftest xlsx-column-widths
  (let ((sheet (package-part (render:render-document (sample-workbook) :xlsx)
                             "xl/worksheets/sheet1.xml")))
    (testing "fit to the longest line; short and spanned columns keep the default"
      (ok (search "<cols><col min=\"1\" max=\"1\" width=\"12\" customWidth=\"1\"/><col min=\"3\" max=\"3\" width=\"12\" customWidth=\"1\"/><col min=\"4\" max=\"4\" width=\"21\" customWidth=\"1\"/></cols>"
                  sheet))
      (ok (< (search "<cols>" sheet) (search "<sheetData>" sheet))))))
