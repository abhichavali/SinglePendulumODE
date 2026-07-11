;; Shared vector operations, IVP helpers, and gnuplot graphing.

;; Vector Operations
(defun map-functions (functions scalars)
  "Apply each function in FUNCTIONS to the corresponding scalar in SCALARS."
  (mapcar #'funcall functions scalars))

(defun vec-add (a b)
  "Element-wise addition of two lists."
  (mapcar #'+ a b))

(defun vec-scale (scalar scalars)
  "Multiply each element of SCALARS by SCALAR."
  (mapcar (lambda (x) (* scalar x)) scalars))

(defstruct ivp
  ode
  initial-state)

;; Pendulum IVP
;;
;; First-order form with state (theta omega):
;;   theta' = omega
;;   omega' = -(g / L) * sin(theta)

(defstruct pendulum-params
  (length 1.0)
  (g 9.81))

(defun make-pendulum-ode (params)
  (lambda (state)
    (let ((theta (first state))
          (omega (second state))
          (l (pendulum-params-length params))
          (g (pendulum-params-g params)))
      (list omega (- (* (/ g l) (sin theta)))))))

(defun make-pendulum-ivp (&key (theta0 0.5) (omega0 0.0) (length 1.0) (g 9.81))
  (make-ivp
   :ode (make-pendulum-ode (make-pendulum-params :length length :g g))
   :initial-state (list theta0 omega0)))

;; Trajectory helpers and gnuplot graphing

(defun trajectory-component (trajectory index)
  (mapcar (lambda (state) (nth index state)) trajectory))

(defun trajectory-times (trajectory timestep)
  (loop for i from 0 below (length trajectory)
        collect (* i timestep)))

(defun write-trajectory-data (trajectory timestep data-file)
  (with-open-file (out data-file :direction :output :if-exists :supersede)
    (format out "# time theta omega~%")
    (loop for time in (trajectory-times trajectory timestep)
          for state in trajectory
          do (format out "~,F ~,F ~,F~%" time (first state) (second state)))))

(defun %ensure-directory (pathname)
  (let ((dir (make-pathname :directory (pathname-directory pathname)
                            :name nil :type nil)))
    (when (pathname-directory dir)
      (ensure-directories-exist dir))
    dir))

(defun %gnuplot-script (data-file output-file theta-label omega-label time-label)
  (format nil
          "set terminal pngcairo size 900,900~%
set output '~a'~%
set multiplot layout 3,1 title 'Pendulum trajectory'~%
set grid~%
set xlabel '~a'~%
set ylabel '~a'~%
plot '~a' using 1:2 with lines lw 2 title '~a'~%
set xlabel '~a'~%
set ylabel '~a'~%
plot '~a' using 1:3 with lines lw 2 title '~a'~%
set xlabel '~a'~%
set ylabel '~a'~%
plot '~a' using 2:3 with lines lw 2 title 'phase'~%
unset multiplot~%"
          output-file
          time-label theta-label
          data-file theta-label
          time-label omega-label
          data-file omega-label
          theta-label omega-label
          data-file))

(defun %run-gnuplot (script output-file)
  #+sbcl
  (let* ((script-file (make-pathname
                       :directory (pathname-directory output-file)
                       :name (format nil "~a-plot" (pathname-name output-file))
                       :type "gp"))
         (process (progn
                    (with-open-file (out script-file :direction :output :if-exists :supersede)
                      (write-string script out))
                    (sb-ext:run-program "gnuplot" (list (namestring script-file))
                                        :wait t :search t :output t :error t))))
    (unless (and process (zerop (sb-ext:process-exit-code process)))
      (error "gnuplot failed (exit ~a)"
             (if process (sb-ext:process-exit-code process) "program not found"))))
  #-sbcl
  (progn
    (declare (ignore script output-file))
    (error "plot-trajectory requires SBCL to invoke gnuplot.")))

(defun plot-trajectory (trajectory &key (timestep 1.0)
                                     (output-file "images/trajectory.png")
                                     (theta-label "theta")
                                     (omega-label "omega")
                                     (time-label "time")
                                     (open-file nil))
  "Plot pendulum-style trajectories (theta, omega) with gnuplot.

TRAJECTORY is a list of states from a solver. Returns OUTPUT-FILE.
Images default to the images/ directory."
  (let* ((output-path (namestring (pathname output-file)))
         (output-file (pathname output-path)))
    (%ensure-directory output-file)
    (let* ((data-file (make-pathname
                       :directory (pathname-directory output-file)
                       :name (format nil "~a-data" (pathname-name output-file))
                       :type "dat"))
           (data-path (namestring data-file)))
      (write-trajectory-data trajectory timestep data-file)
      (%run-gnuplot (%gnuplot-script data-path output-path
                                     theta-label omega-label time-label)
                    output-file)
      (when open-file
        #+sbcl (sb-ext:run-program "open" (list output-path) :wait nil :search t)
        #-sbcl (warn "Set OPEN-FILE to NIL on this Lisp, or open ~a manually." output-file))
      output-file)))
