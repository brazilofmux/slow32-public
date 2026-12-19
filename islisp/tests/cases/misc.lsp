;; §30, and the extensions: identity, the clocks, sleep, eval, gc,
;; system.  Universal time after 2038 needs more than 32 bits, and was
;; cut to them; sleep took no fraction and slept nearly forever for a
;; negative time; run time wrapped after 36 minutes.  ISSUES 21.
(defun p (x) (format (standard-output) "~S~%" x))
(defmacro try (form)
  `(p (block b (with-handler (lambda (c) (return-from b (class-of c))) ,form))))
(let ((x (list 1 2))) (p (list (identity x) (eq x (identity x)))))
(try (identity))
;; universal time: after 2026-12-01 (4005590400), before 2100
(let ((u (get-universal-time)))
  (p (list (integerp u) (> u 4005590400) (< u 6311433600)
           (<= u (get-universal-time)))))
(p (internal-time-units-per-second))
(let ((a (get-internal-run-time)) (b (get-internal-run-time)))
  (p (and (integerp a) (<= a b))))
;; sleep: a fraction of a second, measured on the real-time clock
(let ((a (get-internal-real-time)))
  (p (sleep 0.25))
  (let ((d (- (get-internal-real-time) a)))
    (p (list (>= d 240000) (< d 5000000)))))
(let ((a (get-internal-real-time)) (r (get-internal-run-time)))
  (sleep 0.25)
  (p (< (- (get-internal-run-time) r) (- (get-internal-real-time) a))))
(p (sleep 0))
(try (sleep -1))
(try (sleep "1"))
;; eval: in the global environment
(defglobal g 7)
(p (let ((g 1)) (eval 'g)))
(p (eval '(+ 1 2)))
(try (let ((local 5)) (eval 'local)))
(p (gc))
;; no shell on SLOW-32
(p (system "true"))
(try (system 5))
