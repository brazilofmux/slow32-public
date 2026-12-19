;; ,@ splices into a vector, and must give a proper list (§16)
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro err (form)
  `(block b (with-handler (lambda (c) (return-from b (class-of c))) ,form)))
(p `#(1 ,(+ 1 1) ,@(list 3 4)))
(p `#(,@nil))
(p (err `(1 ,@2)))
(p (err `(1 ,@'(2 . 3))))
;; defmacro cannot name a special operator
(p (err (defmacro if () 1)))
(p (if t 'still-if 'broken))
;; convert reads a string as parse-number does, radix forms included
(p (list (convert "#x1F" <integer>) (convert "#b-101" <integer>) (parse-number "#o17")))
(p (err (convert "#x1F" <float>)))
