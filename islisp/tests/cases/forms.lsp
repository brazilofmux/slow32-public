;; a name at most once in let, flet, labels and tagbody; let* may repeat
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro err (form)
  `(block b (with-handler (lambda (c) (return-from b (class-of c))) ,form)))
(p (err (let ((x 1) (x 2)) x)))
(p (err (flet ((f () 1) (f () 2)) (f))))
(p (err (labels ((f () 1) (f () 2)) (f))))
(p (err (tagbody a a)))
(p (let* ((x 1) (x (+ x 1))) x))
;; a definition inside a let sees the let's variables
(let ((count 0)) (defun next () (setq count (+ count 1))))
(next)
(p (next))
;; a program's constant can be defined again, as in Easy-ISLisp; the language's not
(defconstant limit 10)
(defconstant limit 11)
(p limit)
(p (err (defconstant *pi* 3)))
(p (err (setq limit 12)))
