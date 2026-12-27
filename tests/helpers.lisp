(in-package #:doc-extract-render-ooxml/tests)

(defun fixture (name)
  (asdf:system-relative-pathname "doc-extract-render-ooxml/tests"
                                 (concatenate 'string "tests/fixtures/" name)))

(defun read-octets (path)
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((v (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence v in)
      v)))

(defun regenerate-p ()
  "DOC_EXTRACT_OOXML_REGEN=1 rewrites the written fixtures (then rerun the
   Python gold script, see tests/fixtures/make-gold.py)."
  (equal (uiop:getenv "DOC_EXTRACT_OOXML_REGEN") "1"))

(defun check-written-fixture (octets name)
  "OCTETS equal tests/fixtures/NAME (written once with REGENERATE-P)."
  (let ((path (fixture name)))
    (when (regenerate-p)
      (with-open-file (out path :element-type '(unsigned-byte 8)
                                :direction :output :if-exists :supersede)
        (write-sequence octets out)))
    (equalp (read-octets path) octets)))

(defun read-gold (name)
  (with-open-file (in (fixture name) :external-format :utf-8)
    (let ((*read-eval* nil)
          (*package* (find-package :doc-extract-render-ooxml/tests)))
      (read in))))

(defvar *agree* 0)
(defvar *total* 0)

(defun agree (label expected actual)
  "Count one gold comparison; report a mismatch."
  (incf *total*)
  (if (equal expected actual)
      (progn (incf *agree*) t)
      (progn (format t "~&  gold mismatch ~a: expected ~s, Python read ~s~%"
                     label expected actual)
             nil)))

(defmacro with-agreement ((label) &body body)
  "Run BODY counting AGREE calls; print N of M; true when all agree."
  `(let ((*agree* 0) (*total* 0))
     ,@body
     (format t "~&  ~a: ~d of ~d agree~%" ,label *agree* *total*)
     (and (plusp *total*) (= *agree* *total*))))

;;; Builders

(defun tx (text &rest attrs)
  (dx:make-text-block :text text :attrs attrs))

(defun cell (row col content &key header (row-span 1) (col-span 1))
  (dx:make-table-cell :row row :col col :header-p header
                      :row-span row-span :col-span col-span
                      :content (list (if (stringp content) (tx content) content))))

(defun table (rows cols cells &optional merged)
  (dx:make-table-block :rows rows :cols cols :cells cells :merged merged))

(defun merge-region (row col row-span col-span)
  (make-instance 'dx:merged-region :row row :col col :row-span row-span :col-span col-span))

(defun sample-workbook ()
  "Typed cells, number formats, dates, a merge, a hidden sheet, an unsafe
   sheet name, an empty sheet."
  (dx:make-extracted-document
   :metadata (dx:make-document-metadata :title "Quarterly report" :authors '("Ada"))
   :blocks
   (list
    (dx:make-section-block
     :title "Sales" :level 1
     :children
     (list
      (table 7 4
             (list (cell 0 0 "region" :header t) (cell 0 1 "q1" :header t)
                   (cell 0 2 "share" :header t) (cell 0 3 "booked" :header t)
                   (cell 1 0 "North") (cell 1 1 (tx "120" :value-type :number :value 120))
                   (cell 1 2 (tx "12.5%" :value-type :number :value 0.125d0 :number-format "0.0%"))
                   (cell 1 3 (tx "2025-11-30" :value-type :datetime :value "2025-11-30T00:00:00"
                                              :number-format "yyyy-mm-dd"))
                   (cell 2 0 "Süd – café") (cell 2 1 (tx "98.25" :value-type :number :value 98.25d0))
                   (cell 2 2 (tx "1,234.50" :value-type :number :value 1234.5d0 :number-format "#,##0.00"))
                   (cell 2 3 (tx "2025-12-01 14:05:09" :value-type :datetime
                                                       :value "2025-12-01T14:05:09"))
                   (cell 3 0 "007") (cell 3 1 (tx "123" :value-type :string))
                   (cell 3 2 (tx "TRUE" :value-type :boolean :value t))
                   (cell 3 3 (tx "14:30:00" :value-type :time :value "14:30:00"))
                   (cell 4 0 "  padded ") (cell 4 1 (tx "-1.5e3" :value-type :number :value -1500))
                   (cell 4 2 (tx "1900-02-28" :value-type :date :value "1900-02-28"))
                   (cell 4 3 (tx "1:30:00" :value-type :duration :value 5400))
                   (cell 5 0 "merged across" :col-span 2)
                   (cell 6 0 (tx "line one
line two")))
             (list (merge-region 5 0 1 2)))))
    (dx:make-section-block
     :title "Notes" :level 1 :attrs '(:state :hidden)
     :children (list (table 1 1 (list (cell 0 0 "R&D <only>")))))
    (dx:make-section-block
     :title "Q1/Q2: [draft]" :level 1
     :children (list (table 1 2 (list (cell 0 0 "a") (cell 0 1 (tx "1" :value-type :number :value 1))))))
    (dx:make-section-block :title "Empty" :level 1))))

(defun reread (octets format)
  (render:parse-document octets format))

(defun doc-sections (doc)
  (remove-if-not (lambda (b) (typep b 'dx:section)) (dx:extracted-document-blocks doc)))

(defun first-table (section)
  (find-if (lambda (b) (typep b 'dx:table-block)) (dx:section-children section)))

(defun cell-at (table row col)
  (find-if (lambda (c) (and (= row (dx:table-cell-row c)) (= col (dx:table-cell-col c))))
           (dx:table-block-cells table)))

(defun cell-text (table row col)
  (let ((c (cell-at table row col)))
    (and c (dx:block-plain-text (first (dx:table-cell-content c))))))

(defun cell-attrs (table row col)
  (let ((c (cell-at table row col)))
    (and c (dx:block-attrs (first (dx:table-cell-content c))))))

;;; Optional: LibreOffice opens the file headless (skipped when absent).

(defun soffice-path ()
  (or (let ((env (uiop:getenv "SOFFICE"))) (and env (probe-file env)))
      (find-if #'probe-file
               '("/Applications/LibreOffice.app/Contents/MacOS/soffice"
                 "/usr/bin/soffice" "/usr/bin/libreoffice"
                 "/usr/local/bin/soffice" "/opt/homebrew/bin/soffice"))))

(defun soffice-convert (octets type to)
  "Text of OCTETS (a TYPE file) converted by LibreOffice to TO (\"csv\",
   \"txt\"), or NIL when LibreOffice is not installed."
  (let ((soffice (soffice-path)))
    (when soffice
      (let* ((dir (merge-pathnames (format nil "ooxml-soffice-~36r-~36r/" (get-universal-time)
                                         (random (expt 36 8) (make-random-state t)))
                                 (uiop:temporary-directory)))
             (in (merge-pathnames (format nil "in.~a" type) dir)))
        (ensure-directories-exist dir)
        (unwind-protect
             (progn
               (with-open-file (out in :direction :output :element-type '(unsigned-byte 8))
                 (write-sequence octets out))
               (process-protocol:run (list (namestring soffice) "--headless"
                                           (format nil "-env:UserInstallation=file://~a"
                                                   (namestring (merge-pathnames "profile/" dir)))
                                           "--convert-to" to "--outdir" (namestring dir)
                                           (namestring in))
                                     :output nil :error-output nil :timeout 120)
               (let ((result (merge-pathnames (format nil "in.~a" to) dir)))
                 (if (probe-file result)
                     (uiop:read-file-string result :external-format :utf-8)
                     "")))
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))))

;;; Package entries

(defun package-entries (octets)
  "((name method date) …) of the zip OCTETS."
  (let ((archive (compression-protocol:open-archive octets :format :zip)))
    (unwind-protect
         (mapcar (lambda (e)
                   (list (compression-protocol:archive-entry-name e)
                         (compression-protocol:archive-entry-method e)
                         (compression-protocol:archive-entry-date e)))
                 (compression-protocol:archive-entries archive))
      (compression-protocol:close-archive archive))))

(defun package-part (octets name)
  "Part NAME of the zip OCTETS, one char per octet (enough to look for ASCII markup)."
  (let ((archive (compression-protocol:open-archive octets :format :zip)))
    (unwind-protect
         (map 'string #'code-char (compression-protocol:read-entry archive name))
      (compression-protocol:close-archive archive))))
