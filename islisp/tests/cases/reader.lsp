;; the reader and printer: escaped tokens are symbols, whatever they look like
(format (standard-output) "~S ~S ~S ~S~%" (symbolp '|123|) (symbolp '1|2|) (symbolp '\1) (symbolp '123))
(format (standard-output) "~S ~S ~S ~S ~S~%" '|123| '|| '|.| '|..| '|1.5|)
(format (standard-output) "~S ~S~%" (eq '|| '||) (length (convert '|| <string>)))
;; a string keeps a backslash before any character but " and \
(format (standard-output) "~A ~A ~S~%" "a\nb" (length "a\qb") "q\"\\")
;; quote is written in the long form; a gensym with #:
(format (standard-output) "~S ~S~%" ''a '(#'car))
(format (standard-output) "~S~%" (list (gensym) 'g))
;; a bar never closed
(format (standard-output) "~S~%" (read (create-string-input-stream "|abc")))
