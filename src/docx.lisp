(in-package #:doc-extract-render-ooxml)

;;; DOCX (WordprocessingML) writer.
;;;   section      → "heading N" paragraph, then its children
;;;   text block   → paragraph (kind :title / :quote / :caption → that style);
;;;                  annotations → bold / italic / strike / code runs, links
;;;   list block   → "List Bullet" / "List Number" paragraphs (+ " 2".." 5"
;;;                  when nested) numbered through word/numbering.xml
;;;   code block   → "Code" paragraph, lines as w:br
;;;   key-value    → bold key, ": ", value
;;;   table block  → w:tbl: gridSpan / vMerge for spans, w:tblHeader rows
;;;   :furniture blocks with (:role :page-header) / (:role :page-footer)
;;;                → header1.xml / footer1.xml
;;; Images and notes are not written yet.

(defparameter +ns-w+ "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
(defparameter +ct-document-main+
  "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml")
(defparameter +ct-wml-styles+
  "application/vnd.openxmlformats-officedocument.wordprocessingml.styles+xml")
(defparameter +ct-numbering+
  "application/vnd.openxmlformats-officedocument.wordprocessingml.numbering+xml")
(defparameter +ct-header+
  "application/vnd.openxmlformats-officedocument.wordprocessingml.header+xml")
(defparameter +ct-footer+
  "application/vnd.openxmlformats-officedocument.wordprocessingml.footer+xml")

(defparameter +text-kind-styles+
  '((:title . "Title") (:quote . "Quote") (:caption . "Caption"))
  "Paragraph style id of a text block KIND; others are Normal.")

;;; Writer state: relationships and numbering instances of document.xml.

(defvar *rels* nil "(id type target external-p), newest first.")
(defvar *nums* nil "(num-id . ordered-p), newest first.")

(defvar *media-parts* nil "Image parts for the whole package, newest first.")
(defun %add-rel (type target &optional external)
  (let ((id (format nil "rId~d" (1+ (length *rels*)))))
    (push (list id type target external) *rels*)
    id))

(defun %new-num (ordered)
  (let ((id (1+ (length *nums*))))
    (push (cons id ordered) *nums*)
    id))

;;; Runs

(defun %run-text-elements (text)
  "w:t / w:tab / w:br elements of TEXT."
  (let ((out '())
        (start 0))
    (flet ((flush (end)
             (when (< start end)
               (let ((s (subseq text start end)))
                 (push (x "w:t" (list "xml:space" (and (%preserve-p s) "preserve")) s) out)))))
      (loop for i from 0 below (length text)
            for c = (char text i)
            do (case c
                 (#\Tab (flush i) (push (x "w:tab" nil) out) (setf start (1+ i)))
                 (#\Newline (flush i) (push (x "w:br" nil) out) (setf start (1+ i)))
                 (#\Return (flush i) (setf start (1+ i)))))
      (flush (length text)))
    (nreverse out)))

(defun %run (text &key bold italic strike code style)
  (apply #'x "w:r" nil
         (and (or bold italic strike code style)
              (x "w:rPr" nil
                 (and style (x "w:rStyle" (list "w:val" style)))
                 (and code (x "w:rFonts" (list "w:ascii" "Courier New" "w:hAnsi" "Courier New"
                                               "w:cs" "Courier New")))
                 (and bold (x "w:b" nil))
                 (and italic (x "w:i" nil))
                 (and strike (x "w:strike" nil))))
         (%run-text-elements text)))

(defun %span (a kind)
  (and (eq kind (doc-extract-protocol:annotation-span-kind a)) a))

(defun %inline-elements (text annotations)
  "Runs (and w:hyperlink groups) of TEXT with ANNOTATIONS (code-point spans)."
  (let* ((n (length text))
         (spans (remove-if-not (lambda (a)
                                 (let ((s (doc-extract-protocol:annotation-span-start a))
                                       (e (doc-extract-protocol:annotation-span-end a)))
                                   (and (integerp s) (integerp e) (<= 0 s) (< s e))))
                               annotations))
         (cuts (sort (remove-duplicates
                      (remove-if-not (lambda (k) (<= 0 k n))
                                     (append (list 0 n)
                                             (mapcar #'doc-extract-protocol:annotation-span-start spans)
                                             (mapcar #'doc-extract-protocol:annotation-span-end spans))))
                     #'<))
         (out '())
         (link nil) (link-runs '()))
    (flet ((close-link ()
             (when link
               (push (apply #'x "w:hyperlink" (list "r:id" (%add-rel "hyperlink" link t))
                            (nreverse link-runs))
                     out)
               (setf link nil link-runs '()))))
      (loop for (a b) on cuts
            while b
            do (let* ((active (remove-if-not
                               (lambda (s) (and (<= (doc-extract-protocol:annotation-span-start s) a)
                                                (>= (doc-extract-protocol:annotation-span-end s) b)))
                               spans))
                      (target (let ((l (some (lambda (s) (%span s :link)) active)))
                                (and l (slot-boundp l 'doc-extract-protocol::target)
                                     (doc-extract-protocol:annotation-span-target l))))
                      (run (%run (subseq text a b)
                                 :bold (some (lambda (s) (%span s :strong)) active)
                                 :italic (some (lambda (s) (%span s :emphasis)) active)
                                 :strike (some (lambda (s) (%span s :strike)) active)
                                 :code (some (lambda (s) (%span s :code)) active)
                                 :style (and target "Hyperlink"))))
                 (unless (equal target link) (close-link))
                 (if target
                     (progn (setf link target) (push run link-runs))
                     (push run out))))
      (close-link))
    (nreverse out)))

(defun %paragraph (style children &key num)
  "w:p with STYLE (an id or NIL), NUM (num-id . ilvl), CHILDREN."
  (apply #'x "w:p" nil
         (and (or style num)
              (x "w:pPr" nil
                 (and style (x "w:pStyle" (list "w:val" style)))
                 (and num (x "w:numPr" nil
                             (x "w:ilvl" (list "w:val" (cdr num)))
                             (x "w:numId" (list "w:val" (car num)))))))
         children))

(defun %text-paragraph (block style &key num)
  (%paragraph style
              (%inline-elements (or (doc-extract-protocol:text-block-text block) "")
                                (doc-extract-protocol:text-block-annotations block))
              :num num))

;;; Blocks

(defun %list-style (ordered depth)
  (format nil "~:[ListBullet~;ListNumber~]~[~:;~:*~d~]" ordered
          (let ((level (1+ (min depth 4)))) (if (= level 1) 0 level))))

(defun %list-elements (list depth)
  (let ((num (%new-num (doc-extract-protocol:list-block-ordered-p list)))
        (style (%list-style (doc-extract-protocol:list-block-ordered-p list) depth)))
    (loop for item in (doc-extract-protocol:list-block-items list)
          nconc (typecase item
                  (doc-extract-protocol:list-block (%list-elements item (1+ depth)))
                  (doc-extract-protocol:text-block
                   (list (%text-paragraph item style :num (cons num (min depth 8)))))
                  (doc-extract-protocol:code-block
                   (list (%paragraph style (%run-text-elements-runs
                                            (doc-extract-protocol:code-block-text item) :code t)
                                     :num (cons num (min depth 8)))))
                  (t (block-elements item))))))

(defun %run-text-elements-runs (text &rest keys)
  (list (apply #'%run text keys)))

(defun %table-header-row-p (cells-in-row)
  (and cells-in-row (every #'doc-extract-protocol:table-cell-header-p cells-in-row)))

(defun %cell-blocks-elements (cell)
  "Block elements of CELL, ending in a paragraph as w:tc requires."
  (let ((els (loop for b in (or (doc-extract-protocol:table-cell-content cell) '())
                   nconc (block-elements b))))
    (if (and els (equal "w:p" (first (car (last els)))))
        els
        (append els (list (%paragraph nil nil))))))

(defun %table-element (table)
  (let* ((rows (or (doc-extract-protocol:table-block-rows table) 0))
         (cols (or (doc-extract-protocol:table-block-cols table) 0))
         (cells (doc-extract-protocol:table-block-cells table))
         (start (make-hash-table :test #'equal))
         (covered (make-hash-table :test #'equal)))
    ;; Merged regions with no matching span on their origin cell.
    (dolist (cell cells)
      (setf (gethash (cons (doc-extract-protocol:table-cell-row cell)
                           (doc-extract-protocol:table-cell-col cell))
                     start)
            cell))
    (flet ((spans (cell)
             (let ((m (find-if (lambda (m)
                                 (and (= (doc-extract-protocol:merged-region-row m)
                                         (doc-extract-protocol:table-cell-row cell))
                                      (= (doc-extract-protocol:merged-region-col m)
                                         (doc-extract-protocol:table-cell-col cell))))
                               (doc-extract-protocol:table-block-merged table))))
               (values (max 1 (doc-extract-protocol:table-cell-row-span cell)
                            (if m (doc-extract-protocol:merged-region-row-span m) 1))
                       (max 1 (doc-extract-protocol:table-cell-col-span cell)
                            (if m (doc-extract-protocol:merged-region-col-span m) 1))))))
      (dolist (cell cells)
        (multiple-value-bind (rs cs) (spans cell)
          (loop for dr from 1 below rs
                do (setf (gethash (cons (+ dr (doc-extract-protocol:table-cell-row cell))
                                        (doc-extract-protocol:table-cell-col cell))
                                  covered)
                         cs))))
      (let ((width (if (plusp cols) (floor 9000 cols) 9000)))
        (apply #'x "w:tbl" nil
               (x "w:tblPr" nil
                  (x "w:tblStyle" (list "w:val" "TableGrid"))
                  (x "w:tblW" (list "w:w" 0 "w:type" "auto"))
                  (x "w:tblLook" (list "w:val" "04A0" "w:firstRow" 1 "w:lastRow" 0
                                       "w:firstColumn" 1 "w:lastColumn" 0
                                       "w:noHBand" 0 "w:noVBand" 1)))
               (apply #'x "w:tblGrid" nil
                      (loop repeat cols collect (x "w:gridCol" (list "w:w" width))))
               (loop for r from 0 below rows
                     for row-cells = (remove r cells :key #'doc-extract-protocol:table-cell-row
                                                     :test-not #'eql)
                     collect
                     (apply #'x "w:tr" nil
                            (and (%table-header-row-p row-cells)
                                 (x "w:trPr" nil (x "w:tblHeader" nil)))
                            (loop with c = 0
                                  while (< c cols)
                                  collect (let ((cell (gethash (cons r c) start))
                                                (below (gethash (cons r c) covered)))
                                            (cond
                                              (below
                                               (prog1 (x "w:tc" nil
                                                         (x "w:tcPr" nil
                                                            (x "w:tcW" (list "w:w" (* below width) "w:type" "dxa"))
                                                            (and (> below 1) (x "w:gridSpan" (list "w:val" below)))
                                                            (x "w:vMerge" nil))
                                                         (%paragraph nil nil))
                                                 (incf c below)))
                                              (cell
                                               (multiple-value-bind (rs cs) (spans cell)
                                                 (let ((cs (min cs (- cols c))))
                                                   (prog1 (apply #'x "w:tc" nil
                                                                 (x "w:tcPr" nil
                                                                    (x "w:tcW" (list "w:w" (* cs width) "w:type" "dxa"))
                                                                    (and (> cs 1) (x "w:gridSpan" (list "w:val" cs)))
                                                                    (and (> rs 1) (x "w:vMerge" (list "w:val" "restart"))))
                                                                 (%cell-blocks-elements cell))
                                                     (incf c cs)))))
                                              (t
                                               (prog1 (x "w:tc" nil
                                                         (x "w:tcPr" nil (x "w:tcW" (list "w:w" width "w:type" "dxa")))
                                                         (%paragraph nil nil))
                                                 (incf c)))))))))))))

(defun %picture-run (id name rel alt cx cy)
  (let ((picture-ns "http://schemas.openxmlformats.org/drawingml/2006/picture"))
    (x "w:r" nil
       (x "w:drawing" nil
          (x "wp:inline" (list "xmlns:wp" "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing")
             (x "wp:extent" (list "cx" cx "cy" cy))
             (x "wp:docPr" (list "id" id "name" name "descr" alt))
             (x "a:graphic" (list "xmlns:a" "http://schemas.openxmlformats.org/drawingml/2006/main")
                (x "a:graphicData" (list "uri" picture-ns)
                   (x "pic:pic" (list "xmlns:pic" picture-ns)
                      (x "pic:nvPicPr" nil
                         (x "pic:cNvPr" (list "id" 0 "name" name))
                         (x "pic:cNvPicPr" nil))
                      (x "pic:blipFill" nil
                         (x "a:blip" (list "r:embed" rel))
                         (x "a:stretch" nil (x "a:fillRect" nil)))
                      (x "pic:spPr" nil
                         (x "a:xfrm" nil
                            (x "a:off" (list "x" 0 "y" 0))
                            (x "a:ext" (list "cx" cx "cy" cy)))
                         (x "a:prstGeom" (list "prst" "rect") (x "a:avLst" nil)))))))))))

(defun %image-elements (block)
  (let* ((data (and (slot-boundp block 'doc-extract-protocol::octets)
                    (doc-extract-protocol:image-block-octets block)))
         (octets (typecase data
                   ((vector (unsigned-byte 8)) data)
                   (sequence (when (every (lambda (b) (typep b '(unsigned-byte 8))) data)
                               (coerce data '(simple-array (unsigned-byte 8) (*)))))))
         (alt (and (slot-boundp block 'doc-extract-protocol::alt)
                   (doc-extract-protocol:image-block-alt block)))
         (format (and octets (image-protocol:sniff-format octets))))
    (multiple-value-bind (width height) (image-protocol:peek-dimensions format octets)
      (cond ((and width height (plusp width) (plusp height))
             (let* ((id (1+ (length *media-parts*)))
                    (name (format nil "image~d.~(~a~)" id format))
                    (target (concatenate 'string "media/" name))
                    (rel (%add-rel "image" target)))
               (push (list (concatenate 'string "word/" target)
                           (format nil "image/~(~a~)" format) octets) *media-parts*)
               ;; One CSS pixel at 96 DPI occupies 9525 English Metric Units.
               (list (%paragraph nil (list (%picture-run id name rel alt (* width 9525) (* height 9525)))))))
            ((plusp (length alt)) (list (%paragraph nil (list (%run alt)))))))))

(defun block-elements (block)
  "WordprocessingML body elements of BLOCK."
  (typecase block
    (doc-extract-protocol:section
     (let ((title (doc-extract-protocol:section-title block))
           (level (max 1 (min 9 (or (doc-extract-protocol:section-level block) 1)))))
       (append (and (plusp (length title))
                    (list (%paragraph (format nil "Heading~d" level)
                                      (list (%run title)))))
               (loop for c in (doc-extract-protocol:section-children block)
                     nconc (block-elements c)))))
    (doc-extract-protocol:text-block
     (list (%text-paragraph block (cdr (assoc (doc-extract-protocol:text-block-kind block)
                                              +text-kind-styles+)))))
    (doc-extract-protocol:list-block (%list-elements block 0))
    (doc-extract-protocol:code-block
     (list (%paragraph "Code" (%run-text-elements-runs
                               (doc-extract-protocol:code-block-text block)))))
    (doc-extract-protocol:key-value-block
     (let ((k (doc-extract-protocol:key-value-block-key block))
           (v (doc-extract-protocol:key-value-block-value block)))
       (list (%paragraph nil (remove nil
                                     (list (and (plusp (length k)) (%run k :bold t))
                                           (and (plusp (length k)) (plusp (length v)) (%run ": "))
                                           (and (plusp (length v)) (%run v))))))))
    (doc-extract-protocol:image-block (%image-elements block))
    (doc-extract-protocol:table-block (list (%table-element block)))
    (t '())))

;;; Parts

(defun %role (block)
  (getf (doc-extract-protocol:block-attrs block) :role))

(defun %style (type id name &key based-on default ppr rpr next)
  (x "w:style" (list "w:type" type "w:styleId" id "w:default" (and default 1))
     (x "w:name" (list "w:val" name))
     (and based-on (x "w:basedOn" (list "w:val" based-on)))
     (and next (x "w:next" (list "w:val" next)))
     (and (member type '("paragraph" "character") :test #'string=)
          (not default) (x "w:qFormat" nil))
     ppr rpr))

(defun %styles-xml ()
  (let ((heading-sizes #(32 26 24 22 22 22 22 22 22)))
    (xml-part
     (apply #'x "w:styles" (list "xmlns:w" +ns-w+)
            (x "w:docDefaults" nil
               (x "w:rPrDefault" nil
                  (x "w:rPr" nil
                     (x "w:rFonts" (list "w:ascii" "Calibri" "w:hAnsi" "Calibri" "w:cs" "Calibri"))
                     (x "w:sz" (list "w:val" 22)))))
            (%style "paragraph" "Normal" "Normal" :default t)
            (%style "character" "DefaultParagraphFont" "Default Paragraph Font" :default t)
            (%style "table" "TableNormal" "Normal Table" :default t)
            (%style "paragraph" "Title" "Title" :based-on "Normal" :next "Normal"
                    :rpr (x "w:rPr" nil (x "w:sz" (list "w:val" 56))))
            (append
             (loop for n from 1 to 9
                   collect (%style "paragraph" (format nil "Heading~d" n) (format nil "heading ~d" n)
                                   :based-on "Normal" :next "Normal"
                                   :ppr (x "w:pPr" nil (x "w:keepNext" nil)
                                           (x "w:outlineLvl" (list "w:val" (1- n))))
                                   :rpr (x "w:rPr" nil (x "w:b" nil)
                                           (x "w:sz" (list "w:val" (aref heading-sizes (1- n)))))))
             (list
              (%style "paragraph" "Quote" "Quote" :based-on "Normal" :next "Normal"
                      :rpr (x "w:rPr" nil (x "w:i" nil)))
              (%style "paragraph" "Caption" "caption" :based-on "Normal" :next "Normal"
                      :rpr (x "w:rPr" nil (x "w:i" nil) (x "w:sz" (list "w:val" 18))))
              (%style "paragraph" "Code" "Code" :based-on "Normal"
                      :rpr (x "w:rPr" nil (x "w:rFonts" (list "w:ascii" "Courier New"
                                                               "w:hAnsi" "Courier New"
                                                               "w:cs" "Courier New"))))
              (%style "character" "Hyperlink" "Hyperlink" :based-on "DefaultParagraphFont"
                      :rpr (x "w:rPr" nil (x "w:color" (list "w:val" "0563C1"))
                              (x "w:u" (list "w:val" "single"))))
              (%style "table" "TableGrid" "Table Grid" :based-on "TableNormal"
                      :ppr (x "w:tblPr" nil
                              (apply #'x "w:tblBorders" nil
                                     (loop for side in '("top" "left" "bottom" "right"
                                                         "insideH" "insideV")
                                           collect (x (concatenate 'string "w:" side)
                                                      (list "w:val" "single" "w:sz" 4
                                                            "w:space" 0 "w:color" "auto")))))))
             (loop for kind in '("Bullet" "Number")
                   nconc (loop for k from 1 to 5
                               collect (%style "paragraph"
                                               (format nil "List~a~[~:;~:*~d~]" kind (if (= k 1) 0 k))
                                               (format nil "List ~a~[~:; ~:*~d~]" kind (if (= k 1) 0 k))
                                               :based-on "Normal"))))))))

(defun %numbering-xml ()
  (flet ((abstract (id ordered)
           (apply #'x "w:abstractNum" (list "w:abstractNumId" id)
                  (x "w:multiLevelType" (list "w:val" "hybridMultilevel"))
                  (loop for l from 0 below 9
                        collect (x "w:lvl" (list "w:ilvl" l)
                                   (x "w:start" (list "w:val" 1))
                                   (x "w:numFmt" (list "w:val" (if ordered "decimal" "bullet")))
                                   (x "w:lvlText" (list "w:val" (if ordered
                                                                    (format nil "%~d." (1+ l))
                                                                    (string (char "•◦▪" (mod l 3))))))
                                   (x "w:lvlJc" (list "w:val" "left"))
                                   (x "w:pPr" nil (x "w:ind" (list "w:left" (* 720 (1+ l))
                                                                   "w:hanging" 360))))))))
    (xml-part
     (apply #'x "w:numbering" (list "xmlns:w" +ns-w+)
            (append
             (list (abstract 0 nil) (abstract 1 t))
             (loop for (id . ordered) in (reverse *nums*)
                   collect (apply #'x "w:num" (list "w:numId" id)
                                  (x "w:abstractNumId" (list "w:val" (if ordered 1 0)))
                                  (and ordered
                                       (list (x "w:lvlOverride" (list "w:ilvl" 0)
                                                (x "w:startOverride" (list "w:val" 1))))))))))))

(defun %header-footer-parts (root name type blocks)
  "Return the word part and, when needed, its own relationships."
  (when blocks
    (let* ((*rels* nil)
           (elements (loop for block in blocks nconc (block-elements block)))
           (xml (xml-part (apply #'x root (list "xmlns:w" +ns-w+ "xmlns:r" +ns-r+)
                                 (or elements (list (%paragraph nil nil)))))))
      (cons (list (concatenate 'string "word/" name) type xml)
            (when *rels*
              (list (list (format nil "word/_rels/~a.rels" name) +ct-rels+
                          (rels-part (reverse *rels*)))))))))

(defun render-docx (doc)
  "DOCX octets of DOC."
  (let* ((*format* :docx)
         (*rels* '())
         (*nums* '())
         (*media-parts* nil)
         (blocks (doc-extract-protocol:extracted-document-blocks doc))
         (body-blocks (remove-if-not #'%body-p blocks))
         (headers (remove-if-not (lambda (b) (and (not (%body-p b)) (eq (%role b) :page-header)))
                                 blocks))
         (footers (remove-if-not (lambda (b) (and (not (%body-p b)) (eq (%role b) :page-footer)))
                                 blocks))
         (styles-id (%add-rel "styles" "styles.xml"))
         (body (loop for b in body-blocks nconc (block-elements b)))
         (header-parts (%header-footer-parts "w:hdr" "header1.xml" +ct-header+ headers))
         (footer-parts (%header-footer-parts "w:ftr" "footer1.xml" +ct-footer+ footers))
         (header-id (and header-parts (%add-rel "header" "header1.xml")))
         (footer-id (and footer-parts (%add-rel "footer" "footer1.xml")))
         (numbering-id (and *nums* (%add-rel "numbering" "numbering.xml")))
         (document
           (xml-part
            (x "w:document" (list "xmlns:w" +ns-w+ "xmlns:r" +ns-r+)
               (apply #'x "w:body" nil
                      (append body
                              (list (x "w:sectPr" nil
                                       (and header-id (x "w:headerReference"
                                                         (list "w:type" "default" "r:id" header-id)))
                                       (and footer-id (x "w:footerReference"
                                                         (list "w:type" "default" "r:id" footer-id)))
                                       (x "w:pgSz" (list "w:w" 11906 "w:h" 16838))
                                       (x "w:pgMar" (list "w:top" 1440 "w:right" 1440
                                                          "w:bottom" 1440 "w:left" 1440
                                                          "w:header" 708 "w:footer" 708
                                                          "w:gutter" 0))))))))))
    (declare (ignore styles-id numbering-id))
    (write-package doc (cons "word/document.xml" document) +ct-document-main+
                   (rels-part (reverse *rels*))
                   (append (list (list "word/styles.xml" +ct-wml-styles+ (%styles-xml)))
                           (and *nums* (list (list "word/numbering.xml" +ct-numbering+
                                                   (%numbering-xml))))
                           header-parts footer-parts (nreverse *media-parts*)))))

(defmethod doc-extract-render:render-document
    (doc (format (eql :docx)) &key stream &allow-other-keys)
  "Word document of DOC's blocks. Octets, or STREAM after writing them."
  (emit-octets (render-docx doc) stream))

(defmethod doc-extract-render:parse-document
    (input (format (eql :docx)) &key &allow-other-keys)
  (doc-extract-protocol:extract-document
   (doc-extract-protocol:find-extractor :docx) (%octets-or-path input) :format :docx))
