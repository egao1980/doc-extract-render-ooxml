(in-package #:doc-extract-render-ooxml/tests)

(defun span (start end kind &optional target)
  (dx:make-annotation-span :start start :end end :kind kind :target target))

(defun para (text &key (kind :para) annotations)
  (dx:make-text-block :text text :kind kind :annotations annotations))

(defun sample-document ()
  "Headings on two levels, styled runs and a link, nested lists, quote,
   code, key-value, a table with both spans, header and footer."
  (dx:make-extracted-document
   :metadata (dx:make-document-metadata :title "Design notes" :authors '("Ada"))
   :blocks
   (list
    (dx:make-text-block :text "ACME confidential" :layer :furniture
                        :attrs '(:role :page-header))
    (para "Design notes" :kind :title)
    (dx:make-section-block
     :title "Introduction" :level 1
     :children
     (list
      (para "Plain paragraph with bold, italic and a link."
            :annotations (list (span 21 25 :strong) (span 27 33 :emphasis)
                               (span 38 44 :link "https://example.com/")))
      (para (format nil "tab~chere~%next line" #\Tab))
      (dx:make-section-block
       :title "Details" :level 2
       :children
       (list
        (dx:make-list-block
         :items (list (para "first") (para "second")
                      (dx:make-list-block :ordered-p t :items (list (para "one") (para "two")))
                      (para "third")))
        (para "A quoted line" :kind :quote)
        (dx:make-code-block :language "lisp" :text (format nil "(+ 1 2)~%(* 3 4)"))
        (dx:make-key-value-block :key "Owner" :value "Ada")))))
    (dx:make-section-block
     :title "Data" :level 1
     :children
     (list
      (table 3 3
             (list (cell 0 0 "Name" :header t) (cell 0 1 "Qty" :header t)
                   (cell 0 2 "Note" :header t)
                   (cell 1 0 "apple") (cell 1 1 "3") (cell 1 2 "fresh & crisp" :row-span 2)
                   (cell 2 0 "pear" :col-span 2))
             (list (merge-region 1 2 2 1) (merge-region 2 0 1 2)))
      (dx:make-list-block :ordered-p t :items (list (para "alpha") (para "beta")))
      (para "R&D <end>")))
    (dx:make-text-block :text "Page footer" :layer :furniture
                        :attrs '(:role :page-footer)))))

(defun body-blocks (doc)
  (remove :furniture (dx:extracted-document-blocks doc) :key #'dx:block-layer))

(defun texts (blocks)
  (mapcar #'dx:block-plain-text blocks))

(deftest docx-round-trip
  (let* ((octets (render:render-document (sample-document) :docx))
         (doc (reread octets :docx))
         (body (body-blocks doc)))
    (testing "metadata and furniture"
      (ok (equal "Design notes" (dx:document-metadata-title (dx:extracted-document-metadata doc))))
      (ok (equal '("ACME confidential" "Page footer")
                 (texts (remove :body (dx:extracted-document-blocks doc) :key #'dx:block-layer))))
      (ok (equal '(:page-header :page-footer)
                 (mapcar (lambda (b) (getf (dx:block-attrs b) :role))
                         (remove :body (dx:extracted-document-blocks doc) :key #'dx:block-layer)))))
    (testing "headings nest"
      (ok (equal '("Design notes" "Introduction" "Data") (texts body)))
      (let ((intro (second body)))
        (ok (= 1 (dx:section-level intro)))
        (ok (equal '("Plain paragraph with bold, italic and a link."
                     "tab	here
next line"
                     "Details")
                   (texts (dx:section-children intro))))
        (ok (= 2 (dx:section-level (third (dx:section-children intro)))))))
    (let* ((details (third (dx:section-children (second body))))
           (kids (dx:section-children details))
           (list (first kids)))
      (testing "lists"
        (ok (typep list 'dx:list-block))
        (ok (not (dx:list-block-ordered-p list)))
        (ok (equal '("first" "second" "" "third") (texts (dx:list-block-items list))))
        (let ((inner (third (dx:list-block-items list))))
          (ok (typep inner 'dx:list-block))
          (ok (dx:list-block-ordered-p inner))
          (ok (equal '("one" "two") (texts (dx:list-block-items inner))))
          (ok (equal "1." (getf (dx:block-attrs (first (dx:list-block-items inner))) :marker)))))
      (testing "quote, code, key-value"
        (ok (equal (list "A quoted line" (format nil "(+ 1 2)~%(* 3 4)") "Owner: Ada")
                   (texts (rest kids))))))
    (let* ((data (third body))
           (tb (first (dx:section-children data))))
      (testing "table"
        (ok (typep tb 'dx:table-block))
        (ok (= 3 (dx:table-block-rows tb)))
        (ok (= 3 (dx:table-block-cols tb)))
        (ok (equal "Note" (cell-text tb 0 2)))
        (ok (dx:table-cell-header-p (cell-at tb 0 0)))
        (ok (not (dx:table-cell-header-p (cell-at tb 1 0))))
        (ok (equal "fresh & crisp" (cell-text tb 1 2)))
        (ok (= 2 (dx:table-cell-row-span (cell-at tb 1 2))))
        (ok (= 2 (dx:table-cell-col-span (cell-at tb 2 0))))
        (ok (equal "pear" (cell-text tb 2 0))))
      (testing "ordered list restarts"
        (let ((ol (second (dx:section-children data))))
          (ok (dx:list-block-ordered-p ol))
          (ok (equal '("1." "2.") (mapcar (lambda (b) (getf (dx:block-attrs b) :marker))
                                          (dx:list-block-items ol))))))
      (ok (equal "R&D <end>" (dx:block-plain-text (third (dx:section-children data))))))))

(deftest docx-second-render-is-stable
  (let* ((once (reread (render:render-document (sample-document) :docx) :docx))
         (twice (reread (render:render-document once :docx) :docx)))
    (ok (equal (dx:document-text once :layer :all)
               (dx:document-text twice :layer :all)))))

(deftest docx-empty-document
  (let ((back (reread (render:render-document (dx:make-extracted-document) :docx) :docx)))
    (ok (null (dx:extracted-document-blocks back)))))

(deftest docx-list-styles
  (ok (equal '("ListBullet" "ListBullet2" "ListNumber" "ListNumber5" "ListNumber5")
             (list (ooxml::%list-style nil 0) (ooxml::%list-style nil 1)
                   (ooxml::%list-style t 0) (ooxml::%list-style t 4)
                   (ooxml::%list-style t 7)))))

;;; Gold: what python-docx reads from the written file (make-gold.py).

(defparameter +docx-expected+
  ;; (style text ilvl) per paragraph, or (:table rows) with python-docx's
  ;; repeated text in spanned cells.
  '(("Title" "Design notes" nil)
    ("Heading 1" "Introduction" nil)
    ("Normal" "Plain paragraph with bold, italic and a link." nil)
    ("Normal" "tab	here
next line" nil)
    ("Heading 2" "Details" nil)
    ("List Bullet" "first" 0)
    ("List Bullet" "second" 0)
    ("List Number 2" "one" 1)
    ("List Number 2" "two" 1)
    ("List Bullet" "third" 0)
    ("Quote" "A quoted line" nil)
    ("Code" "(+ 1 2)
(* 3 4)" nil)
    ("Normal" "Owner: Ada" nil)
    ("Heading 1" "Data" nil)
    (:table (("Name" "Qty" "Note") ("apple" "3" "fresh & crisp") ("pear" "pear" "fresh & crisp")))
    ("List Number" "alpha" 0)
    ("List Number" "beta" 0)
    ("Normal" "R&D <end>" nil)))

(defparameter +docx-expected-runs+
  '(("Plain paragraph with bold, italic and a link."
     (("Plain paragraph with " nil nil) ("bold" t nil) (", " nil nil) ("italic" nil t)
      (" and " nil nil) ("." nil nil))
     (("https://example.com/" "a link")))
    ("Owner: Ada" (("Owner" t nil) (": " nil nil) ("Ada" nil nil)) ())))

(deftest docx-python-docx-gold
  (let ((octets (render:render-document (sample-document) :docx)))
    (ok (check-written-fixture octets "written/report.docx")
        "render matches the frozen written file")
    (let ((gold (read-gold "python-docx-gold.sexp")))
      (ok (with-agreement ("python-docx")
            (agree "core title" "Design notes" (getf gold :title))
            (agree "core author" "Ada" (getf gold :author))
            (agree "header" '("ACME confidential") (getf gold :header))
            (agree "footer" '("Page footer") (getf gold :footer))
            (let ((body (getf gold :body)))
              (agree "body length" (length +docx-expected+) (length body))
              (loop for e in +docx-expected+
                    for g in body
                    for i from 0
                    do (if (eq (first e) :table)
                           (agree (format nil "#~d table" i) (second e) (getf g :table))
                           (destructuring-bind (style text ilvl) e
                             (agree (format nil "#~d style" i) style (getf g :p))
                             (agree (format nil "#~d text" i) text (getf g :text))
                             (agree (format nil "#~d ilvl" i) ilvl (getf g :ilvl)))))
              (loop for (text runs links) in +docx-expected-runs+
                    for g = (find text body :key (lambda (g) (getf g :text)) :test #'equal)
                    do (agree (format nil "~s runs" text) runs (getf g :runs))
                       (agree (format nil "~s links" text) links (getf g :links)))))
          "python-docx reads what was written"))))

(deftest docx-libreoffice-opens
  (let ((txt (soffice-convert (render:render-document (sample-document) :docx) "docx" "txt")))
    (if (null txt)
        (skip "LibreOffice not installed")
        (progn
          (ok (search "Introduction" txt))
          (ok (search "R&D <end>" txt))))))

(deftest package-deflated-fixed-date
  (dolist (format '(:xlsx :docx))
    (let ((doc (if (eq format :xlsx) (sample-workbook) (sample-document))))
      (testing (format nil "~(~a~)" format)
        (let ((entries (package-entries (render:render-document doc format))))
          (ok (every (lambda (e) (eql 8 (second e))) entries))
          (ok (every (lambda (e) (eql ooxml:*package-date* (third e))) entries)))
        (let ((ooxml:*package-date* (encode-universal-time 0 0 12 1 6 2024 0)))
          (ok (every (lambda (e) (eql ooxml:*package-date* (third e)))
                     (package-entries (render:render-document doc format)))))))))

(deftest docx-part-local-hyperlinks
  (flet ((linked (role target)
           (dx:make-text-block :text "link" :annotations (list (span 0 4 :link target))
                               :layer (if role :furniture :body) :attrs (list :role role))))
    (let* ((doc (dx:make-extracted-document
                 :blocks (list (linked :page-header "https://example.org/header")
                               (linked nil "https://example.org/body")
                               (linked :page-footer "https://example.org/footer"))))
           (bytes (render:render-document doc :docx)))
      (loop for (name target) in '(("document" "body") ("header1" "header") ("footer1" "footer"))
            for xml = (stack-xml:decode (package-part bytes (format nil "word/~a.xml" name)))
            for rels = (stack-xml:document-root-element
                        (stack-xml:decode (package-part bytes (format nil "word/_rels/~a.xml.rels" name))))
            for links = (stack-xml:xpath-select "//w:hyperlink" xml :namespaces (list (cons "w" ooxml::+ns-w+)))
            for id = (and links (stack-xml:xml-attr (first links) "r:id"))
            for rel = (find id (stack-xml:xml-children-named rels "Relationship")
                            :test #'equal :key (lambda (r) (stack-xml:xml-attr r "Id")))
            do (ok (= 1 (length links)))
               (ok (and rel
                        (equal (concatenate 'string ooxml::+rel-base+ "hyperlink") (stack-xml:xml-attr rel "Type"))
                        (equal "External" (stack-xml:xml-attr rel "TargetMode"))
                        (equal (format nil "https://example.org/~a" target) (stack-xml:xml-attr rel "Target"))))))))

(defun image-document ()
  (let ((png (read-octets (fixture "two-pixels.png"))))
    (dx:make-extracted-document
     :blocks (list (dx:make-image-block :octets png :alt "Two & one")
                   (dx:make-image-block :octets png :alt "Header image"
                                        :layer :furniture :attrs '(:role :page-header))
                   (dx:make-image-block :alt "Image unavailable")
                   (dx:make-image-block :octets #(1 2 3) :alt "Unknown format")))))

(deftest docx-embedded-pictures
  (let* ((bytes (render:render-document (image-document) :docx))
         (png (read-octets (fixture "two-pixels.png")))
         (archive (compression-protocol:open-archive bytes :format :zip))
         (ns '(("wp" . "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing")
               ("a" . "http://schemas.openxmlformats.org/drawingml/2006/main")))
         (types (stack-xml:document-root-element (stack-xml:decode (package-part bytes "[Content_Types].xml"))))
         (ids nil))
    (unwind-protect
         (loop for (name alt) in '(("document" "Two & one") ("header1" "Header image"))
               for part = (stack-xml:decode (package-part bytes (format nil "word/~a.xml" name)))
               for rels = (stack-xml:document-root-element
                           (stack-xml:decode (package-part bytes (format nil "word/_rels/~a.xml.rels" name))))
               for blip = (first (stack-xml:xpath-select "//a:blip" part :namespaces ns))
               for props = (first (stack-xml:xpath-select "//wp:docPr" part :namespaces ns))
               for extent = (first (stack-xml:xpath-select "//wp:extent" part :namespaces ns))
               for rel = (find (stack-xml:xml-attr blip "r:embed") (stack-xml:xml-children-named rels "Relationship")
                               :key (lambda (r) (stack-xml:xml-attr r "Id")) :test #'equal)
               for media = (concatenate 'string "word/" (stack-xml:xml-attr rel "Target"))
               for override = (find (concatenate 'string "/" media) (stack-xml:xml-children-named types "Override")
                                    :key (lambda (el) (stack-xml:xml-attr el "PartName")) :test #'equal)
               do (ok (equal "image/png" (stack-xml:xml-attr override "ContentType")))
                  (ok (equalp png (compression-protocol:read-entry archive media)))
                  (ok (equal alt (stack-xml:xml-attr props "descr")))
                  (ok (equal "19050" (stack-xml:xml-attr extent "cx")))
                  (ok (equal "9525" (stack-xml:xml-attr extent "cy")))
                  (push (stack-xml:xml-attr props "id") ids))
      (compression-protocol:close-archive archive))
    (ok (= 2 (length (remove-duplicates ids :test #'equal))))
    (let ((body (package-part bytes "word/document.xml")))
      (ok (search "Image unavailable" body))
      (ok (search "Unknown format" body)))))
