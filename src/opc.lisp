(in-package #:doc-extract-render-ooxml)

;;; Open Packaging Conventions: parts as xml-protocol nodes, the package as a
;;; zip from compression-protocol. Shared by the :xlsx and :docx writers.

(define-condition illegal-xml-character (doc-extract-render:render-error)
  ((char :initarg :char :reader illegal-xml-character-char))
  (:report (lambda (c s)
             (format s "~@[~(~a~): ~]character U+~4,'0X is not allowed in XML"
                     (doc-extract-protocol:doc-extract-error-format c)
                     (char-code (illegal-xml-character-char c))))))

(defvar *illegal-xml-characters* :drop
  ":DROP (default) leaves out characters XML 1.0 cannot hold (C0 controls
   but Tab, LF, CR; U+FFFE, U+FFFF; lone surrogates). :ERROR signals
   ILLEGAL-XML-CHARACTER with restarts CONTINUE (drop it) and USE-VALUE (a
   replacement string).")

(defvar *format* nil "Format being written, for conditions.")

(defun %xml-char-p (c)
  (let ((code (char-code c)))
    (or (= code 9) (= code 10) (= code 13)
        (<= #x20 code #xD7FF)
        (<= #xE000 code #xFFFD)
        (<= #x10000 code #x10FFFF))))

(defun xml-safe (string)
  "STRING without characters XML cannot hold (see *ILLEGAL-XML-CHARACTERS*)."
  (if (every #'%xml-char-p string)
      string
      (with-output-to-string (s)
        (loop for c across string
              do (if (%xml-char-p c)
                     (write-char c s)
                     (ecase *illegal-xml-characters*
                       (:drop)
                       (:error
                        (restart-case
                            (error 'illegal-xml-character :char c :format *format*
                                                          :message "illegal XML character")
                          (continue ()
                            :report "Leave the character out.")
                          (use-value (replacement)
                            :report "Write a replacement string."
                            (write-string replacement s))))))))))

(defun %attrs (&rest plist)
  "Alist of PLIST's attributes, NIL values left out."
  (loop for (k v) on plist by #'cddr
        when v collect (cons k (if (stringp v) (xml-safe v) (princ-to-string v)))))

(defun x (name attrs &rest children)
  "Element sexp NAME with ATTRS (a plist) and CHILDREN (NIL ones dropped)."
  (list* name (apply #'%attrs attrs)
         (loop for c in children
               when c collect (if (stringp c) (xml-safe c) c))))

(defun xml-part (sexp)
  "UTF-8 octets of the part whose root element is SEXP."
  (stack-xml:encode-to-octets
   (stack-xml:make-xml-document :standalone t
                                :children (list (stack-xml:node-from-sexp sexp)))
   :pretty nil))

;;; Namespaces and types

(defparameter +ns-rels+ "http://schemas.openxmlformats.org/package/2006/relationships")
(defparameter +ns-ct+ "http://schemas.openxmlformats.org/package/2006/content-types")
(defparameter +ns-r+ "http://schemas.openxmlformats.org/officeDocument/2006/relationships")
(defparameter +rel-base+ "http://schemas.openxmlformats.org/officeDocument/2006/relationships/")
(defparameter +rel-core+
  "http://schemas.openxmlformats.org/package/2006/relationships/metadata/core-properties")
(defparameter +ct-rels+ "application/vnd.openxmlformats-package.relationships+xml")
(defparameter +ct-core+ "application/vnd.openxmlformats-package.core-properties+xml")

(defun rels-part (relationships)
  "_rels part of RELATIONSHIPS: (id type target &optional external-p).
   TYPE is a full URI or a short name under +REL-BASE+."
  (xml-part
   (apply #'x "Relationships" (list "xmlns" +ns-rels+)
          (loop for (id type target external) in relationships
                collect (x "Relationship"
                           (list "Id" id
                                 "Type" (if (search "://" type)
                                            type
                                            (concatenate 'string +rel-base+ type))
                                 "Target" target
                                 "TargetMode" (and external "External")))))))

(defun content-types-part (overrides)
  "[Content_Types].xml: rels and xml defaults, OVERRIDES ((part-name . type))."
  (xml-part
   (apply #'x "Types" (list "xmlns" +ns-ct+)
          (x "Default" (list "Extension" "rels" "ContentType" +ct-rels+))
          (x "Default" (list "Extension" "xml" "ContentType" "application/xml"))
          (loop for (name . type) in overrides
                collect (x "Override" (list "PartName" name "ContentType" type))))))

(defun %metadata-slot (metadata accessor slot)
  (and metadata (slot-boundp metadata slot) (funcall accessor metadata)))

(defun core-properties (doc)
  "docProps/core.xml octets from DOC's metadata (title, first author,
   language, dates :created / :modified), or NIL when it has none."
  (let* ((m (doc-extract-protocol:extracted-document-metadata doc))
         (title (%metadata-slot m #'doc-extract-protocol:document-metadata-title 'doc-extract-protocol::title))
         (authors (%metadata-slot m #'doc-extract-protocol:document-metadata-authors 'doc-extract-protocol::authors))
         (author (if (listp authors) (first authors) authors))
         (language (%metadata-slot m #'doc-extract-protocol:document-metadata-language 'doc-extract-protocol::language))
         (dates (%metadata-slot m #'doc-extract-protocol:document-metadata-dates 'doc-extract-protocol::dates))
         (created (and (listp dates) (getf dates :created)))
         (modified (and (listp dates) (getf dates :modified))))
    (when (or title author language created modified)
      (flet ((date (name value)
               (and (stringp value)
                    (x name (list "xsi:type" "dcterms:W3CDTF") value))))
        (xml-part
         (x "cp:coreProperties"
            (list "xmlns:cp" "http://schemas.openxmlformats.org/package/2006/metadata/core-properties"
                  "xmlns:dc" "http://purl.org/dc/elements/1.1/"
                  "xmlns:dcterms" "http://purl.org/dc/terms/"
                  "xmlns:xsi" "http://www.w3.org/2001/XMLSchema-instance")
            (and (stringp title) (x "dc:title" nil title))
            (and (stringp author) (x "dc:creator" nil author))
            (and (stringp language) (x "dc:language" nil language))
            (date "dcterms:created" created)
            (date "dcterms:modified" modified)))))))

(defvar *package-date* (encode-universal-time 0 0 0 1 1 1980 0)
  "Date of every zip entry, a universal time read as UTC. Fixed (default
   1980-01-01 00:00) so the same document gives the same bytes.")

(defun write-package (doc main-part main-type main-rels parts)
  "Zip octets of an OPC package: MAIN-PART (name . octets) of content type
   MAIN-TYPE, related from the package root; MAIN-RELS (its _rels part, or
   NIL); PARTS ((name type octets)) the other parts; docProps/core.xml from
   DOC's metadata."
  (let* ((core (core-properties doc))
         (main-name (car main-part))
         (slash (position #\/ main-name :from-end t))
         (main-rels-name (format nil "~a_rels/~a.rels"
                                 (subseq main-name 0 (1+ slash))
                                 (subseq main-name (1+ slash))))
         (overrides (append (list (cons (concatenate 'string "/" main-name) main-type))
                            (loop for (name type) in parts
                                  collect (cons (concatenate 'string "/" name) type))
                            (and core (list (cons "/docProps/core.xml" +ct-core+)))))
         (entries (append
                   (list (list "[Content_Types].xml" (content-types-part overrides))
                         (list "_rels/.rels"
                               (rels-part
                                (append (list (list "rId1" "officeDocument" main-name))
                                        (and core (list (list "rId2" +rel-core+
                                                              "docProps/core.xml"))))))
                         (list main-name (cdr main-part)))
                   (and main-rels (list (list main-rels-name main-rels)))
                   (loop for (name nil octets) in parts collect (list name octets))
                   (and core (list (list "docProps/core.xml" core))))))
    (compression-protocol:write-archive-bytes entries :format :zip :method :deflate
                                                      :date *package-date*)))

(defun emit-octets (octets stream)
  "OCTETS written to STREAM (returned), or OCTETS when STREAM is NIL."
  (if stream
      (progn (write-sequence octets stream) stream)
      (coerce octets '(simple-array (unsigned-byte 8) (*)))))
