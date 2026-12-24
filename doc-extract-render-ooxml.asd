(defsystem "doc-extract-render-ooxml"
  :version "0.4.1"
  :description "XLSX and DOCX render for extracted-document (doc-extract-render backend)"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "doc-extract-render" "0.1.2")
               ;; reader for parse-document :xlsx / :docx (round trip)
               (:version "doc-extract-protocol" "0.6.0")
               ;; parts built as xml-protocol nodes, written by the native backend
               (:version "xml-protocol" "0.1.0") (:version "xml-backend-native" "0.1.1")
               ;; OPC package = deflated zip (write-archive-bytes :method :deflate)
               (:version "compression-protocol" "0.10.0")
               ;; ISO dates → Excel serials
               (:version "image-protocol" "0.3.2")
               (:version "datetime-protocol" "0.4.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "opc")
               (:file "xlsx")
               (:file "docx"))
  :in-order-to ((test-op (test-op "doc-extract-render-ooxml/tests"))))

(defsystem "doc-extract-render-ooxml/tests"
  :depends-on ("doc-extract-render-ooxml" (:version "rove" "0.15.1") (:version "rove-fixtures" "0.1.2") "compression-protocol"
               ;; optional LibreOffice check
               "process-protocol" "process-backend-uiop")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "helpers")
               (:file "xlsx-test")
               (:file "docx-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
