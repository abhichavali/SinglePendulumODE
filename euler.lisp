(load (merge-pathnames "common.lisp" *load-truename*))

(defun euler-step (timestep ivpair)
  (let* ((state (ivp-initial-state ivpair))
         (derivs (funcall (ivp-ode ivpair) state))
         (new-ivp (copy-ivp ivpair))
         (inc (vec-scale timestep derivs)))
    (setf (ivp-initial-state new-ivp) (vec-add state inc))
    new-ivp))

(defun euler-solve (timestep ivpair time)
  (let ((num-timesteps (floor (/ time timestep))))
    (loop for i from 0 to num-timesteps
          for current = ivpair then (euler-step timestep current)
          collect (ivp-initial-state current))))

;; Example:
;; (euler-solve 0.01 (make-pendulum-ivp) 10.0)

(plot-trajectory (euler-solve 0.0005 (make-pendulum-ivp :theta0 15) 10.0)
                 :timestep 0.0005
                 :output-file "images/euler-pendulum.png"
                 :open-file t)
