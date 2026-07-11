(load (merge-pathnames "common.lisp" *load-truename*))

;; Heun's method (improved Euler / predictor-corrector):
;;   k1 = f(y_n)
;;   y* = y_n + dt * k1
;;   k2 = f(y*)
;;   y_{n+1} = y_n + (dt/2) * (k1 + k2)

