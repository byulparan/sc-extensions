(in-package :sc-extensions)
(named-readtables:in-readtable :sc)

(defvar *bpm-functions* nil)

(defun bpm (&optional bpm &key (relaunch nil) (lag 0))
  (unless (is-playing-p :metro)
    (metro 60))
  (let* ((tempo-bus (- (sc::server-options-num-control-bus (server-options *s*)) 2)))
    (if (not bpm) (clock-bpm)
      (progn
	(if (zerop lag) (clock-bpm bpm)
	  (proxy-handle :bpm-changed
	      (let* ((tempo (in.kr tempo-bus)))
		(line.kr 0 0 (+ lag 1) :act :free)
		[(impulse.kr 30) tempo])
	    (lambda (tempo)
	      (clock-bpm (* 1.0d0 (/ 60 tempo))))
	    :to :metro
	    :pos :after))
	(metro bpm :relaunch relaunch :lag lag)
	(dolist (f *bpm-functions*)
	  (funcall f bpm :relaunch relaunch :lag lag))))))



(defun pp-synth (beat name dur &rest param &key &allow-other-keys)
  (clock-add beat
	     (lambda ()
	       (let* ((synth-p (not (or (keywordp name) (typep name 'sc::node))))
		      (has-gate-p (find "GATE" (sc:synthdef-metadata name :controls)
					:test #'string= :key (lambda (key) (symbol-name (car key)))))
		      (result-node nil))
		 (setf result-node
		   (at-beat beat
		     (apply (if synth-p #'synth  #'ctrl) name :dur dur param)))
		 (when (and synth-p has-gate-p)
		   (at-beat (+ beat dur)
		     (ctrl result-node :gate 0)))))))


(defmacro pp (&body body)
  (let* ((sym-beat (alexandria:symbolicate "BEAT"))
	 (sym-dur (alexandria:symbolicate "DUR"))
	 (has-beat-offset (evenp (length body)))
	 (params (if has-beat-offset (cddr body) (cdr body)))
	 (has-dur-p (getf params :dur)))
    (when has-dur-p (setf params (alexandria:remove-from-plist params :dur)))
    (if has-beat-offset 
	`(let ((,sym-beat (+ ,sym-beat ,(car body))))
	   (pp-synth ,sym-beat ,(second body) (beat-dur ,(if has-dur-p has-dur-p sym-dur)) ,@params))
      `(pp-synth ,sym-beat ,(car body) (beat-dur ,(if has-dur-p has-dur-p sym-dur)) ,@params))))

(defun rrand (n &optional p trunc)
  (cond (trunc (trunc (rrand n p) trunc))
	(p (let* ((min (min n p))
		  (max (max n p)))
	     (+ min (random (- max (- min (if (every #'integerp (list n p)) 1 0)))))))
	((numberp n) (rrand 0 n))
	((listp n) (alexandria:random-elt n))))



(defun exp-rand (lo hi &optional (alpha 1.0))
  "Exponential random between lo and hi.
   alpha=1 → normal ExpRand
   alpha<1 → bias towards lo
   alpha>1 → bias towards hi"
  (unless (> hi lo)
    (error "hi must be greater than lo"))
  (when (<= lo 0)
    (error "lo must be greater than 0 for ExpRand"))
  (when (<= alpha 0)
    (error "alpha must be greater than 0 for ExpRand"))
  (let* ((u (random 1.0))
         (biased-u (expt u (/ 1.0 alpha))))
    (* lo (expt (/ hi lo) biased-u))))


(defmacro sinr (lo hi rate &optional (offset 0.0))
  `(lin-lin (sin (* pi 2 (+ ,offset ,(alexandria:symbolicate "BEAT")) ,rate)) -1.0 1.0 ,lo ,hi))

(defmacro cosr (lo hi rate &optional (offset 0.0))
  `(lin-lin (cos (* pi 2 (+ ,offset ,(alexandria:symbolicate "BEAT")) ,rate)) -1.0 1.0 ,lo ,hi))


(defmacro once (form)
  (let* ((result (eval form)))
    `(quote ,result)))

(defmacro nth-beat (dur list)
  (let ((sym-beat (alexandria:symbolicate "BEAT")))
    (alexandria:once-only (list)
      `(nth (mod (floor ,sym-beat ,dur) (length ,list)) ,list))))

(defmacro beat-count (&optional (len most-positive-fixnum) dur)
  (let* ((sym-beat (alexandria:symbolicate "BEAT"))
	 (sym-dur (alexandria:symbolicate "DUR")))
    `(mod (round ,sym-beat ,(if dur dur sym-dur)) ,len)))

(defstruct box result)

(defmacro latch (b form &optional (default form))
  (let* ((beat (alexandria:symbolicate "BEAT"))
	 (l (gensym)))
    `(let* ((,l (load-time-value (make-box :result ,default))))
       (when (zerop (mod ,beat ,b))
	 (setf (box-result ,l) ,form))
       (box-result ,l))))


(defmacro coin (n &optional (if-true-val t) (if-false-val nil) (state *random-state*))
  `(if (< (random 1.0 ,state) ,n) ,if-true-val ,if-false-val))




(setf (symbol-function 'nth-wrap) #'sc::nth-wrap)


(defvar *schedule-object* (make-hash-table))

(flet ((reset-sched-object ()
	 (setf *schedule-object* (make-hash-table))))
  (pushnew
   #'reset-sched-object
   *stop-hooks*))

(defstruct schedule-object
  time running-p)


(defmacro schedule (name (quant &key at (ahead 0) (count +inf+)) &optional function)
  (alexandria:with-gensyms (func execute next-time sched-time obj sched-obj q-time sym-beat sym-dur sym-count halt sched-block function-obj)
    `(let* ((,halt t))
       (declare (ignorable ,halt)
		#+sbcl(sb-ext:muffle-conditions style-warning))
       (let* ((,obj (make-schedule-object))
	      (,function-obj ,function)
	      (,func ,(when function
			`(lambda (,sym-beat)
			   (labels ((,execute (,sym-beat ,sym-count)
				      (let* ((,sched-obj (gethash ',name *schedule-object*))
					     (,sched-time (schedule-object-time ,sched-obj)))
					(if (< ,sym-count ,count)
					    (when (or (eql ,sched-obj ,obj)
						      (< ,sym-beat ,sched-time))
					      (let* ((,sym-dur (rationalize
								(block ,sched-block
								  (flet ((,(alexandria:symbolicate "SCHED-STOP") ()
									   (setf ,halt nil)
									   (setf (schedule-object-running-p (gethash ',name *schedule-object*)) nil)
									   (return-from ,sched-block 0)))
								    (funcall ,function-obj ,sym-beat ,sym-count))))))
						(let* ((,next-time (+ ,sym-beat ,sym-dur)))
						  (when (and ,halt
							     (or (eql ,sched-obj ,obj)
								 (< ,next-time ,sched-time)))
						    (clock-add (- ,next-time ,ahead) #',execute ,next-time (+ ,sym-count 1))))))
					  (setf (schedule-object-running-p ,sched-obj) nil)))))
			     (,execute ,sym-beat 0))))))
	 (if (and ,at (<= ,at (clock-beats))) (warn "too late At in schedule")
	   (let* ((,q-time (if (typep sc::*s* 'sc::rt-server)
			       (if ,at ,at (clock-quant ,quant))
			     ,quant)))
	     (setf (schedule-object-time ,obj) ,q-time)
	     (setf (gethash ',name *schedule-object*) ,obj)
	     ,@(when function
		 `((setf (schedule-object-running-p ,obj) t)
		   (clock-add (- ,q-time ,ahead) ,func (rationalize ,q-time))))
	     ',name))))))


(defmacro seq (pattern)
  `(let* ((next-beat (load-time-value (cons nil nil)))
	  (get-value
	   (lambda ()
	     (unless (car next-beat)
	       (setf (car next-beat) (alexandria:ensure-cons ,pattern)))
	     (let* ((tmp (caar next-beat)))
	       (setf (car next-beat) (cdar next-beat))
	       tmp))))
     (funcall get-value)))



(defun convert-code (form &optional head)
  (cond ((null form) nil)
	((atom form) (if head
			 (sc::synthdef-equivalent-function form)
		       form))
	(t (cons (convert-code (car form) t)
		 (mapcar #'convert-code (cdr form))))))


(defmacro with-lambda ((dur) &body body)
  (let* ((sym-beat (alexandria:symbolicate "BEAT"))
	 (sym-dur (alexandria:symbolicate "DUR"))
	 (sym-count (alexandria:symbolicate "TICK")))
    `(lambda (,sym-beat ,sym-count)
       (let* ((,sym-dur (seq ,dur)))
	 (when (or (symbolp ,sym-dur) (plusp ,sym-dur))
	   ,@(let ((sc::*synthdef-function-table* '((+ sc::+~)
						    (- sc::-~)
						    (* sc::*~)
						    (/ sc::/~))))
	       (convert-code body)))
	 (if (symbolp ,sym-dur) 1 (abs ,sym-dur))))))

(defun schedule-status ()
  (loop for key being the hash-key of *schedule-object*
	  using (hash-value obj)
	when (schedule-object-running-p obj)
	  collect key))


