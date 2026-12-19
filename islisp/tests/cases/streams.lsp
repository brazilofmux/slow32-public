;; §26-28: streams, input and output, files.  An object the end of a
;; stream cuts short is an <end-of-stream>; a binary stream's bytes are
;; of 8 bits; <character> is an element class; a string stream has no
;; file position.  ISSUES 19.
(defun p (x) (format (standard-output) "~S~%" x))
(defun kind (c)
  (cond ((instancep c (class <end-of-stream>)) 'end-of-stream)
        ((instancep c (class <parse-error>)) 'parse-error)
        ((instancep c (class <domain-error>)) 'domain)
        ((instancep c (class <stream-error>)) 'stream-error)
        (t 'other)))
(defmacro try (form)
  `(p (block b
        (with-handler (lambda (c) (return-from b (list 'error (kind c))))
          ,form))))
(defun rd (text) (read (create-string-input-stream text) nil 'eof))
;; the end inside an object
(try (rd "(1 2"))
(try (rd "\"ab"))
(try (rd "#"))
(try (rd "|ab"))
(try (rd "   "))
(try (rd "(1 2)"))
(try (rd ")"))
;; files, characters and bytes
(try (with-open-output-file (o "t.dat") (format o "hello~%λ")))
(try (with-open-input-file (i "t.dat" (class <character>))
       (list (read-line i) (read-char i) (read-char i nil 'eof))))
(try (with-open-input-file (i "t.dat" 8)
       (list (file-position i) (read-byte i) (file-position i))))
(try (list (file-length "t.dat" 8) (file-length "t.dat" 16)
           (file-length "t.dat" (class <character>))
           (file-length "none.dat" 8)))
(try (file-length "t.dat" 7))
(try (open-input-file "t.dat" 16))
(try (let ((o (open-output-file "b.dat" 8)))
       (list (write-byte 255 o) (close o) (file-length "b.dat" 8))))
(try (let ((o (open-output-file "b.dat" 8))) (write-byte 256 o)))
(try (with-open-io-file (io "io.dat")
       (format io "xyz") (set-file-position io 1) (read-char io)))
;; positions are a file's
(try (file-position (create-string-input-stream "abc")))
(try (set-file-position (create-string-output-stream) 0))
(try (finish-output (create-string-input-stream "abc")))
;; a closed stream
(try (let ((s (open-input-file "t.dat"))) (close s) (read-char s)))
(try (let ((s nil))
       (catch 'out (with-open-output-file (o "u.dat") (setq s o) (throw 'out 1)))
       (open-stream-p s)))
;; format
(try (let ((s (create-string-output-stream)))
       (format s "~&Name ~10Tincome ~20Ttax~%~A ~10T~D ~20T~D"
               "Grummy" 23000 7500)
       (get-output-stream-string s)))
(try (let ((s (create-string-output-stream)))
       (format s "~B ~O ~X ~3R ~G ~~ ~C ~S ~A" 150 493 64206 10 1.5 #\a "q" "q")
       (get-output-stream-string s)))
