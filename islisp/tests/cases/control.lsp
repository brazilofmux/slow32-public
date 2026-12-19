;; tagbody: tags are symbols; a number is no tag, a literal is passed over
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro err (form)
  `(block b (with-handler (lambda (c) (return-from b (class-of c))) ,form)))
(p (err (tagbody 1 (go 2) 2)))
(p (tagbody "lit" 1))
(p (let ((n 0)) (tagbody top (setq n (+ n 1)) (if (< n 3) (go top))) n))
;; setf evaluates the place's subforms before the value (§14.2)
(defglobal trail nil)
(defun note (x) (setq trail (cons x trail)) x)
(defglobal v (vector 0 0 0))
(setf (aref (note v) (note 1)) (note 'new))
(p (reverse trail))
;; an exit from a cleanup to a place another exit passes over
(p (err (block a (catch 'between
                   (unwind-protect (return-from a 1) (throw 'between 2))))))
(p (block a (unwind-protect (return-from a 1) (return-from a 2))))
