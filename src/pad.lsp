;; * pads

(in-package :liminale)

(setf *liminale-grid-mseconds* 100)

(defparameter *pad-ratios*
  (append
   ;; start with ratios > 1
   '(2 3 4 5 6 7 8 9 10)
   '(3/2 4/3 5/4 6/5); 7/6 8/7)
   '(5/3 6/4) ; maybe 9/7?
   '(5/2); 7/4 8/5)
   ;'(7/3 9/5)
   '(7/2 8/3 9/4)
   ;; now < 1
   '(1/2 1/3 1/4 1/5 1/6 1/7 1/8); 1/9 1/10)
   '(2/3 3/4 4/5); 5/6)
   '(3/5)
   '(2/5 5/8)
   ;'(3/7 5/9)
   ;;'(2/7 3/8 4/9)
   ))

(define-note-type :pad
  :min-freq 55
  :max-freq 1234
  :min-duration 10000
  :max-duration 65000
  :min-no-repetitions 5
  :freq-ratios *pad-ratios*
  :vel-mod (get-sine-modulator 300 (* pi 1/2))
  :density-mod (get-cut-off-sine-modulator 500 0.4 0.3 -0.4)
  :rest-param 0 ; User-set, from 0 to 1
  :since-rest 0
  :resume-at 0)

(dont-reset-these :pad :rest-param)

;; *** is-older-pad
(defun is-older-pad (note &optional (min-time 3500))
  (and (is-pad note)
       (<= min-time (- (note-duration note) (note-time-left note)))))

;; *** get-new-frequency
(defun pad-priority-comp (x y &optional (optimal-freq 285))
  (< (abs (- optimal-freq x)) (abs (- optimal-freq y))))

(defun remove-close-freqs-to-last (freqs)
  (loop for freq in freqs
	when (not (similar-freqp freq (car (get-last-freqs :pad)) 25))
	  collect freq))

(defmethod get-new-frequency ((type (eql :pad)) &rest freqs)
  ;; Sorting them by #'< means that lower freqs are more important in
  ;; #'filter-similar-options
  (setf freqs (sort freqs #'<))
  (get-new-frequency-aux
   type
   freqs
   #'(lambda (ls) (prefer-first-options
		   (sort (or (remove-close-freqs-to-last ls) ls)
			 #'pad-priority-comp)))))

;; *** get-new-note
(defmethod get-new-note ((type (eql :pad)) time
			 &key freqs &allow-other-keys)
  (make-note :start time
	     :type type
	     :duration (get-new-duration type)
	     :velocity (max (get-mod-value (vel-mod type) time) 0.01)
	     :freq (apply #'get-new-frequency type freqs)))

;; *** generate-new-notes
;;; Given a list of currently playing pad notes, which notes should additionally
;;; start to play? Return additional notes as a list.
(defmethod generate-new-notes ((type (eql :pad)) time
			       &rest keys
			       &key active-notes
			       &allow-other-keys)
  (let* ((active-pad-notes (remove-if-not #'is-pad active-notes))
	 (density-mod-val (get-mod-value (density-mod :pad) time t))
	 (density-mult-from-mod (1+ (* -1 5 density-mod-val)))
	 (chance-per-minute-1 (* 3 density-mult-from-mod))
	 (chance-per-minute-2 (* 0.6 density-mult-from-mod))
	 (checks-per-minute (/ 1 (/ *liminale-grid-mseconds* 1000 60)))
	 (chance-per-check-1 (/ chance-per-minute-1 checks-per-minute))
	 (chance-per-check-2 (/ chance-per-minute-2 checks-per-minute)))
    (flet ((new-note ()
	     (incf (since-rest type))
	     (apply #'get-new-note type time
		    :freqs (mapcar #'note-freq active-pad-notes)
		    keys)))
      (when (and (> (rest-param type) 0)
		 (> (since-rest type)
		    ;; how many notes between rests:
		    (+ (* (expt (- 1 (rest-param type)) 1.5) 60) 10)))
	(setf (since-rest type) 0)
	;; time of rest
	(setf (resume-at type)
	      (+ time
		 (apply #'max (mapcar #'note-time-left active-pad-notes))
		 (get-random-original-dur-aux
		  '()
		  10
		  (* 1000 (+ (* (expt (rest-param type) 1.5) 20) 1))
		  (* 1000 (+ (* (expt (rest-param type) 1.5) 50) 15))))))
      (when (>= time (resume-at type))
	(case (length active-pad-notes)
	  (0
	   (let ((new (new-note)))
	     (cons new
		   (apply #'generate-new-notes type time
			  :active-notes (cons new active-pad-notes)
			  keys))))
	  ((1 2)
	   (let ((new (new-note)))
	     (cons new
		   (apply #'generate-new-notes type time
			  :active-notes (cons new active-pad-notes)
			  keys))))
	  ((3 4 5)
	   (when (<= (random-liminale) chance-per-check-1)
	     (list (new-note))))
	  ((6 7)
	   (when (and (< (get-mod-value (vel-mod type) time) 0.2)
		      (<= (random-liminale) chance-per-check-2))
	     (list (new-note)))))))))

;; EOF pad.lsp
