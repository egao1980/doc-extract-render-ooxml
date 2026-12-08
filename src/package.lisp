(defpackage #:doc-extract-render-ooxml
  (:use #:cl)
  (:nicknames #:stack-doc-extract-render-ooxml)
  (:export #:illegal-xml-character
           #:illegal-xml-character-char
           #:*illegal-xml-characters*
           #:*package-date*

           #:excel-serial
           #:sheet-name))

(in-package #:doc-extract-render-ooxml)
