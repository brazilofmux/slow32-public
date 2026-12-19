;; Appendix A: the limits.  Recursion past the C stack, deep data, and
;; a full root stack are a <storage-exhausted> a handler can take, and
;; the program goes on; they were a memory fault, or an exit past the
;; handlers.  A list of more than 100000 elements was written with a
;; dot after the 100000th; a deep one was cut to "...".  ISSUES 22.
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro caught (form)
  `(block c
     (with-handler
       (lambda (e)
         (return-from c
           (let ((s (create-string-output-stream)))
             (report-condition e s)
             (list (class-of e) (get-output-stream-string s)))))
       ,form)))
(defun f (n) (if (= n 0) 0 (+ 1 (f (- n 1)))))
(p (f 20000))
(p (caught (f 1000000)))
(p (f 20000))
(p (caught (f 1000000)))
(defun nest (n)
  (let ((x nil)) (for ((i 0 (+ i 1))) ((= i n) x) (setq x (list x)))))
(p (caught (equal (nest 200000) (nest 200000))))
(p (equal (nest 20000) (nest 20000)))
(defun text (x)
  (let ((s (create-string-output-stream)))
    (format s "~S" x)
    (get-output-stream-string s)))
(p (length (text (nest 20000))))
(p (caught (length (text (nest 200000)))))
(p (caught (apply #'list (create-list 300000 0))))
(p (length (apply #'list (create-list 200000 0))))
;; a long list is written whole
(let ((s (text (create-list 100003 7))))
  (p (list (length s) (subseq s (- (length s) 8) (length s)))))
;; a circular one is cut
(let ((c (list 1 2)))
  (set-cdr c (cdr c))
  (p (length (text c))))
(p (caught (import (create-string 2000 #\a))))
