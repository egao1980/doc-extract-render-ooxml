(in-package #:doc-extract-render-ooxml)

;;; XLSX (SpreadsheetML) writer: each table block is a worksheet.
;;; Cell types come from the cell's text block attrs, as the reader in
;;; doc-extract-protocol leaves them:
;;;   (:value-type :number   :value 1234.5 :number-format "#,##0.00")
;;;   (:value-type :datetime :value "2025-11-30T14:05:09" :number-format "yyyy-mm-dd")
;;;   (:value-type :date     :value "2025-11-30")
;;;   (:value-type :time     :value "14:05:09")
;;;   (:value-type :duration :value 5400)        ; seconds
;;;   (:value-type :boolean  :value t)
;;;   (:value-type :string)                      ; never a number
;;; Without attrs, text that reads as a plain decimal number is a General
;;; number (the reader gives General numbers no attrs), else a string.

(defparameter +ns-sml+ "http://schemas.openxmlformats.org/spreadsheetml/2006/main")
(defparameter +ct-sheet-main+
  "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml")
(defparameter +ct-worksheet+
  "application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml")
(defparameter +ct-sml-styles+
  "application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml")
(defparameter +ct-shared-strings+
  "application/vnd.openxmlformats-officedocument.spreadsheetml.sharedStrings+xml")

(defparameter +default-number-formats+
  '((:datetime . "yyyy-mm-dd h:mm:ss") (:date . "yyyy-mm-dd")
    (:time . "h:mm:ss") (:duration . "[h]:mm:ss"))
  "Number format of a typed value without :number-format (openpyxl's).")

;;; Values

(defun excel-serial (value type &key date1904)
  "Excel serial (a real) of the ISO 8601 VALUE: TYPE :datetime
   \"YYYY-MM-DDTHH:MM:SS[.f]\", :date \"YYYY-MM-DD\", :time \"HH:MM:SS[.f]\";
   :duration seconds. Inverse of the reader's (and openpyxl's) reading:
   1900 dates before March count the phantom 1900-02-29."
  (flet ((day-serial (date)
           (let ((days (- (stack-datetime:date-rd date)
                          (stack-datetime:date-rd (if date1904
                                                      (stack-datetime:make-date 1904 1 1)
                                                      (stack-datetime:make-date 1899 12 30))))))
             (if (and (not date1904) (< 0 days 61)) (1- days) days)))
         (time-fraction (tod)
           (/ (stack-datetime:time-of-day-nanos-of-day tod) (* 86400 1000000000))))
    (ecase type
      (:duration (/ (rational value) 86400))
      (:time (time-fraction (stack-datetime:parse-iso-time value)))
      (:date (day-serial (stack-datetime:parse-iso-date value)))
      (:datetime
       (if (= (length value) 10)
           (day-serial (stack-datetime:parse-iso-date value))
           (let ((m (stack-datetime:parse-moment value)))
             (+ (day-serial (stack-datetime:moment-date m))
                (time-fraction (stack-datetime:moment-time m)))))))))

(defun %number-text (n)
  "N as an xsd:double literal."
  (etypecase n
    (integer (format nil "~d" n))
    (ratio (%number-text (coerce n 'double-float)))
    (float
     (let ((d (coerce n 'double-float)))
       (if (and (= d (ftruncate d)) (< (abs d) 1d15))
           (format nil "~d" (truncate d))
           (let ((*read-default-float-format* 'double-float))
             (substitute #\E #\e (prin1-to-string d))))))))

(defun %serial-text (serial)
  "SERIAL (a rational) to millisecond precision, as Excel and openpyxl keep it."
  (let ((ms (round (* serial 86400000))))
    (if (zerop (mod ms 86400000))
        (format nil "~d" (/ ms 86400000))
        (%number-text (/ ms 86400000d0)))))

(defun %plain-number-p (text)
  "TEXT is -?digits[.digits][e±digits], no leading zero, at most 15
   significant digits (what Excel keeps)."
  (let* ((n (length text))
         (i (if (and (plusp n) (char= #\- (char text 0))) 1 0))
         (digits 0)
         (start i))
    (flet ((run ()
             (let ((j i))
               (loop while (and (< i n) (digit-char-p (char text i))) do (incf i))
               (- i j))))
      (let ((int (run)))
        (when (or (zerop int)
                  (and (> int 1) (char= #\0 (char text start))))
          (return-from %plain-number-p nil))
        (incf digits int)
        (when (and (< i n) (char= #\. (char text i)))
          (incf i)
          (let ((frac (run)))
            (when (zerop frac) (return-from %plain-number-p nil))
            (incf digits frac)))
        (when (and (< i n) (char-equal #\e (char text i)))
          (incf i)
          (when (and (< i n) (find (char text i) "+-")) (incf i))
          (when (zerop (run)) (return-from %plain-number-p nil)))
        (and (= i n) (<= digits 15))))))

(defun %cell-text (cell)
  "Text of a table CELL: its blocks' text joined by newlines."
  (format nil "~{~a~^~%~}"
          (loop for b in (or (doc-extract-protocol:table-cell-content cell) '())
                for text = (doc-extract-protocol:block-plain-text b)
                when (plusp (length text)) collect text)))

(defun %cell-attrs (cell)
  (let ((content (doc-extract-protocol:table-cell-content cell)))
    (and (= 1 (length content))
         (doc-extract-protocol:block-attrs (first content)))))

(defun cell-value (cell &key date1904)
  "How CELL is written → (values kind value number-format). KIND :string
   (VALUE its text), :number (VALUE an xsd:double literal), :boolean (\"1\"
   / \"0\"); NIL for an empty cell."
  (let* ((attrs (%cell-attrs cell))
         (type (getf attrs :value-type))
         (value (getf attrs :value))
         (code (getf attrs :number-format))
         (text (%cell-text cell)))
    (case type
      (:string (values :string text nil))
      (:boolean (values :boolean (if (and value (not (equal value "FALSE"))) "1" "0") nil))
      (:number
       ;; A General number keeps its text when that is a plain number ("-1.5e3").
       (cond ((and (null code) (%plain-number-p text)) (values :number text nil))
             ((realp value) (values :number (%number-text value) code))
             (t (values :string text nil))))
      ((:datetime :date :time :duration)
       (values :number
               (%serial-text (excel-serial value type :date1904 date1904))
               (or code (cdr (assoc type +default-number-formats+)))))
      (t (cond ((zerop (length text)) nil)
               ((%plain-number-p text) (values :number text nil))
               (t (values :string text nil)))))))

;;; Sheets from the block tree

(defun sheet-name (title taken)
  "A worksheet name for TITLE: []:*?/\\ become _, at most 31 characters,
   not empty, not in TAKEN (a list, case ignored): \"Sales (2)\"."
  (let* ((base (substitute-if #\_ (lambda (c) (find c "[]:*?/\\")) (or title "")))
         (base (string-trim "'" base))
         (base (if (zerop (length base)) "Sheet" base)))
    (flet ((fit (suffix)
             (concatenate 'string
                          (subseq base 0 (min (length base) (- 31 (length suffix))))
                          suffix)))
      (if (and (string/= base "Sheet") (not (member (fit "") taken :test #'string-equal)))
          (fit "")
          (loop for k from (if (string= base "Sheet") 1 2)
                for name = (fit (if (string= base "Sheet") (format nil "~d" k) (format nil " (~d)" k)))
                unless (member name taken :test #'string-equal)
                  return name)))))

(defun %body-p (block)
  (eq :body (or (doc-extract-protocol:block-layer block) :body)))

(defun document-sheets (doc)
  "Worksheets of DOC → list of (name table state): one per :body table
   block in reading order, named after the closest section; an empty
   top-level section is an empty sheet (as the reader reads one). STATE:
   section attrs :state (:hidden / :very-hidden)."
  (let ((out '())
        (taken '()))
    (labels ((add (title table state)
               (let ((name (sheet-name title taken)))
                 (push name taken)
                 (push (list name table state) out)))
             (walk (blocks title state top)
               (dolist (b blocks)
                 (when (%body-p b)
                   (typecase b
                     (doc-extract-protocol:section
                      (let ((title (doc-extract-protocol:section-title b))
                            (state (or (getf (doc-extract-protocol:block-attrs b) :state) state))
                            (children (doc-extract-protocol:section-children b)))
                        (if (and top (null children))
                            (add title nil state)
                            (walk children title state nil))))
                     (doc-extract-protocol:table-block (add title b state))
                     (doc-extract-protocol:list-block
                      (walk (doc-extract-protocol:list-block-items b) title state nil)))))))
      (walk (doc-extract-protocol:extracted-document-blocks doc) nil nil t))
    (let ((sheets (nreverse out)))
      (cond ((null sheets) (list (list "Sheet1" nil nil)))
            ;; Excel refuses a workbook with no visible sheet.
            ((every #'third sheets) (setf (third (first sheets)) nil) sheets)
            (t sheets)))))

;;; Parts

(defun column-name (col)
  "0 → A, 25 → Z, 26 → AA."
  (let ((out '()))
    (loop for n = (1+ col) then (floor (1- n) 26)
          while (plusp n)
          do (push (code-char (+ 65 (mod (1- n) 26))) out))
    (coerce out 'string)))

(defun cell-reference (row col)
  (format nil "~a~d" (column-name col) (1+ row)))

(defstruct (%styles (:constructor %make-styles))
  (formats (make-hash-table :test #'equal))   ; code → numFmtId
  (xfs (list (cons nil nil)))                 ; (code . bold) by index, reversed
  (next-format 164))

(defun %style-index (styles code bold)
  "cellXfs index of CODE (NIL = General) with BOLD."
  (let* ((code (and code (not (string-equal code "General")) code))
         (key (cons code (and bold t)))
         (pos (position key (reverse (%styles-xfs styles)) :test #'equal)))
    (or pos
        (progn
          (when (and code (not (gethash code (%styles-formats styles))))
            (setf (gethash code (%styles-formats styles)) (%styles-next-format styles))
            (incf (%styles-next-format styles)))
          (push key (%styles-xfs styles))
          (1- (length (%styles-xfs styles)))))))

(defun %styles-part (styles)
  (let ((custom (sort (loop for code being the hash-keys of (%styles-formats styles)
                              using (hash-value id) collect (cons id code))
                      #'< :key #'car)))
    (xml-part
     (x "styleSheet" (list "xmlns" +ns-sml+)
        (and custom
             (apply #'x "numFmts" (list "count" (length custom))
                    (loop for (id . code) in custom
                          collect (x "numFmt" (list "numFmtId" id "formatCode" code)))))
        (x "fonts" (list "count" 2)
           (x "font" nil (x "sz" (list "val" 11)) (x "name" (list "val" "Calibri")))
           (x "font" nil (x "b" nil) (x "sz" (list "val" 11)) (x "name" (list "val" "Calibri"))))
        (x "fills" (list "count" 2)
           (x "fill" nil (x "patternFill" (list "patternType" "none")))
           (x "fill" nil (x "patternFill" (list "patternType" "gray125"))))
        (x "borders" (list "count" 1)
           (x "border" nil (x "left" nil) (x "right" nil) (x "top" nil) (x "bottom" nil)
              (x "diagonal" nil)))
        (x "cellStyleXfs" (list "count" 1)
           (x "xf" (list "numFmtId" 0 "fontId" 0 "fillId" 0 "borderId" 0)))
        (apply #'x "cellXfs" (list "count" (length (%styles-xfs styles)))
               (loop for (code . bold) in (reverse (%styles-xfs styles))
                     collect (x "xf" (list "numFmtId" (if code (gethash code (%styles-formats styles)) 0)
                                           "fontId" (if bold 1 0) "fillId" 0 "borderId" 0 "xfId" 0
                                           "applyNumberFormat" (and code 1)
                                           "applyFont" (and bold 1)))))
        (x "cellStyles" (list "count" 1)
           (x "cellStyle" (list "name" "Normal" "xfId" 0 "builtinId" 0)))))))

(defun %preserve-p (text)
  (and (plusp (length text))
       (or (member (char text 0) '(#\Space #\Tab #\Newline))
           (member (char text (1- (length text))) '(#\Space #\Tab #\Newline))
           (search "  " text))))

(defun %t-element (text)
  (x "t" (list "xml:space" (and (%preserve-p text) "preserve")) text))

;;; Column widths

(defparameter +default-column-width+ 8.43
  "Excel's default column width (characters of the default font).")

(defparameter +max-column-width+ 80
  "Widest column written from text length; longer text wraps or spills.")

(defun %wide-char-p (c)
  "C takes two columns (East Asian wide / fullwidth, roughly)."
  (let ((code (char-code c)))
    (or (<= #x1100 code #x115F) (<= #x2E80 code #xA4CF) (<= #xAC00 code #xD7A3)
        (<= #xF900 code #xFAFF) (<= #xFE30 code #xFE4F) (<= #xFF00 code #xFF60)
        (<= #xFFE0 code #xFFE6) (<= #x20000 code #x3FFFD))))

(defun text-width (text)
  "Width of TEXT's longest line in characters (wide characters count 2)."
  (loop with best = 0 and n = 0
        for c across text
        do (if (char= c #\Newline)
               (setf best (max best n) n 0)
               (incf n (if (%wide-char-p c) 2 1)))
        finally (return (max best n))))

(defun column-width (chars)
  "Column width for text CHARS wide, or NIL when the default fits: CHARS
   plus 2 for padding, at most +MAX-COLUMN-WIDTH+."
  (let ((w (min +max-column-width+ (+ chars 2))))
    (and (> w +default-column-width+) w)))

(defun %cols-element (widths)
  "<cols> of WIDTHS (column → text width), NIL when every column fits."
  (let ((cols (loop for c in (sort (loop for k being the hash-keys of widths collect k) #'<)
                    for w = (column-width (gethash c widths))
                    when w collect (x "col" (list "min" (1+ c) "max" (1+ c)
                                                  "width" w "customWidth" 1)))))
    (and cols (apply #'x "cols" nil cols))))

(defun %sheet-part (table styles strings date1904)
  "Worksheet octets of TABLE (NIL = empty). STRINGS: shared-string table
   (hash text → index, plus fill pointer vector)."
  (let ((rows (make-hash-table))
        (max-row -1) (max-col -1)
        (widths (make-hash-table)))
    (when table
      (dolist (cell (doc-extract-protocol:table-block-cells table))
        (push cell (gethash (doc-extract-protocol:table-cell-row cell) rows))))
    (let ((row-elements
            (loop for r in (sort (loop for k being the hash-keys of rows collect k) #'<)
                  for cells = (sort (copy-list (gethash r rows)) #'<
                                    :key #'doc-extract-protocol:table-cell-col)
                  for cs = (loop for cell in cells
                                 for c = (doc-extract-protocol:table-cell-col cell)
                                 for header = (doc-extract-protocol:table-cell-header-p cell)
                                 nconc (multiple-value-bind (kind value code)
                                           (cell-value cell :date1904 date1904)
                                         (when (or kind header)
                                           (setf max-row (max max-row r) max-col (max max-col c))
                                           (when (= 1 (doc-extract-protocol:table-cell-col-span cell))
                                             (setf (gethash c widths)
                                                   (max (gethash c widths 0)
                                                        (text-width (%cell-text cell)))))
                                           (let ((s (%style-index styles code header))
                                                 (ref (cell-reference r c)))
                                             (list
                                              (ecase kind
                                                ((nil) (x "c" (list "r" ref "s" s)))
                                                (:number (x "c" (list "r" ref "s" (and (plusp s) s))
                                                            (x "v" nil value)))
                                                (:boolean (x "c" (list "r" ref "s" (and (plusp s) s) "t" "b")
                                                             (x "v" nil value)))
                                                (:string
                                                 (let ((value (xml-safe value)))
                                                   (x "c" (list "r" ref "s" (and (plusp s) s) "t" "s")
                                                      (x "v" nil (princ-to-string
                                                                  (%shared-string strings value))))))))))))
                  when cs collect (apply #'x "row" (list "r" (1+ r)) cs)))
          (merged (and table
                       (loop for m in (doc-extract-protocol:table-block-merged table)
                             for r = (doc-extract-protocol:merged-region-row m)
                             for c = (doc-extract-protocol:merged-region-col m)
                             for rs = (doc-extract-protocol:merged-region-row-span m)
                             for cspan = (doc-extract-protocol:merged-region-col-span m)
                             when (or (> rs 1) (> cspan 1))
                               collect (x "mergeCell"
                                          (list "ref" (format nil "~a:~a" (cell-reference r c)
                                                              (cell-reference (+ r rs -1)
                                                                              (+ c cspan -1)))))))))
      (xml-part
       (x "worksheet" (list "xmlns" +ns-sml+ "xmlns:r" +ns-r+)
          (x "dimension" (list "ref" (if (minusp max-row)
                                         "A1"
                                         (format nil "A1:~a" (cell-reference max-row max-col)))))
          (%cols-element widths)
          (apply #'x "sheetData" nil row-elements)
          (and merged (apply #'x "mergeCells" (list "count" (length merged)) merged)))))))

(defun %shared-string (strings text)
  (destructuring-bind (index . list) strings
    (or (gethash text index)
        (setf (gethash text index)
              (prog1 (vector-push-extend text list))))))

(defun %shared-strings-part (strings count)
  (let ((list (cdr strings)))
    (xml-part
     (apply #'x "sst" (list "xmlns" +ns-sml+ "count" count "uniqueCount" (length list))
            (loop for text across list collect (x "si" nil (%t-element text)))))))

(defun render-xlsx (doc &key date1904)
  "XLSX octets of DOC."
  (let* ((*format* :xlsx)
         (sheets (document-sheets doc))
         (styles (%make-styles))
         (strings (cons (make-hash-table :test #'equal)
                        (make-array 0 :adjustable t :fill-pointer 0)))
         (sheet-parts (loop for (nil table) in sheets
                            for i from 1
                            collect (list (format nil "xl/worksheets/sheet~d.xml" i)
                                          +ct-worksheet+
                                          (%sheet-part table styles strings date1904))))
         (string-count (length (cdr strings)))
         (workbook
           (xml-part
            (x "workbook" (list "xmlns" +ns-sml+ "xmlns:r" +ns-r+)
               (and date1904 (x "workbookPr" (list "date1904" 1)))
               (apply #'x "sheets" nil
                      (loop for (name nil state) in sheets
                            for i from 1
                            collect (x "sheet" (list "name" name "sheetId" i
                                                     "state" (case state
                                                               (:hidden "hidden")
                                                               (:very-hidden "veryHidden"))
                                                     "r:id" (format nil "rId~d" i))))))))
         (n (length sheets))
         (rels (rels-part
                (append (loop for i from 1 to n
                              collect (list (format nil "rId~d" i) "worksheet"
                                            (format nil "worksheets/sheet~d.xml" i)))
                        (list (list (format nil "rId~d" (+ n 1)) "styles" "styles.xml"))
                        (and (plusp string-count)
                             (list (list (format nil "rId~d" (+ n 2)) "sharedStrings"
                                         "sharedStrings.xml")))))))
    (write-package doc (cons "xl/workbook.xml" workbook) +ct-sheet-main+ rels
                   (append sheet-parts
                           (list (list "xl/styles.xml" +ct-sml-styles+ (%styles-part styles)))
                           (and (plusp string-count)
                                (list (list "xl/sharedStrings.xml" +ct-shared-strings+
                                            (%shared-strings-part strings string-count))))))))

(defmethod doc-extract-render:render-document
    (doc (format (eql :xlsx)) &key stream date1904 &allow-other-keys)
  "Workbook of DOC's tables (see DOCUMENT-SHEETS). DATE1904: the 1904 date
   system. Octets, or STREAM after writing them."
  (emit-octets (render-xlsx doc :date1904 date1904) stream))

(defmethod doc-extract-render:parse-document
    (input (format (eql :xlsx)) &key &allow-other-keys)
  (doc-extract-protocol:extract-document
   (doc-extract-protocol:find-extractor :xlsx) (%octets-or-path input) :format :xlsx))

(defun %octets-or-path (input)
  (etypecase input
    ((or pathname (vector (unsigned-byte 8))) input)
    (string (pathname input))))
