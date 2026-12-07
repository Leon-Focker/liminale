;; * notes

(in-package :liminale)

(defstruct (note
            (:constructor make-note
                (&key start duration freq velocity type
                 &aux (time-left duration))))
  (start 0 :type integer)		; in miliseconds
  (duration 0 :type integer)		; in miliseconds
  (freq 440 :type number)		; in Hz
  (velocity 0.7 :type number)		; 0-1
  (time-left 0 :type integer)           ; in miliseconds
  (type :pad)                           ; which role this note plays
  (channel 0 :type integer)
  (debug '()))


;; ** generation

(defparameter *liminale-grid-mseconds* 100)

;; *** generate-notes
;;; Generate a sequence of notes for at least the given duration. Notes are
;;; generated according to their note-type. This uses *liminale-grid-mseconds*
;;; as isochronal grid-size.
;;; - duration-secs: Duration in seconds.
;;; - note-types: A list of note-types (which can be defined with #'define-note-type)
;;;   Unknown types will just use the generic methods for generation.
;;; - reset-liminale: bool, whether to reset the random-number generator at the start.
;;; - verbose: when t, print a lot of stuff.
(defun generate-notes (duration-secs note-types
                       &rest keys
                       &key (reset-liminale t) verbose &allow-other-keys)
  (when reset-liminale
    (reset-random-liminale)
    (loop for type in note-types do (reset-note-type type)))
  (let ((duration (round (* 1000 duration-secs))))
    (nth-value 0 (apply #'run-generation-loop 0 duration note-types keys))))

(defun run-generation-loop (start-ms end-ms note-types
			    &rest keys
                            &key note-list active-notes verbose &allow-other-keys)
  (loop for note-type in note-types
	unless (known-note-type note-type)
	  do (warn "run-generation-loop: unknown note-type: ~a" note-type))
  (loop for time from start-ms below end-ms by *liminale-grid-mseconds* do
    (when verbose
      (format t "~&Generating Notes at ~ams." time))
    ;; update list of active-notes
    (setf active-notes
          (loop for note in active-notes
                do (decf (note-time-left note) *liminale-grid-mseconds*)
                when (> (note-time-left note) 0)
                  collect note))
    ;; Call generation-methods for each note-type
    ;; and push new notes to note-list and active-notes.
    (loop for note-type in note-types
          do (dolist (note (apply #'generate-new-notes
                                  note-type
                                  time
                                  :active-notes active-notes
                                  :note-list note-list
                                  :verbose verbose
                                  keys))
	       (push note active-notes)
               (push note note-list)))
    finally (return (values note-list active-notes time))))

;; *** get-new-duration-aux
;;; Aux-function for getting a random but original duration between min-dur
;;; and max-dur.
(defun get-new-duration-aux (type
			     &optional
			       durs
			       (picking-fn #'first)
			       skip-filter-similar-options
			       (similar-dur-percent 10))
  (let ((last-durs (first-n (get-last-durs type) (min-no-repetitions type)))
	(options '())
	(similar-options '())
	result)
    (unless durs (push (or (car last-durs) (car (get-last-durs type))) durs))
    (when (dur-ratios type)
      ;; calculate durs from ratios for each input-dur
      (loop for dur in durs
	    for derivatives
	      = (loop for ratio in (dur-ratios type)
		      for new-dur = (* dur ratio)
		      when (<= (min-duration type) new-dur (max-duration type))
			collect new-dur)
	    when derivatives do (push derivatives options))
      ;; filter options
      (setf similar-options
	    (if skip-filter-similar-options
		(apply #'append options)
		(filter-similar-options options similar-dur-percent)))
      ;; debugging
      ;; (liminale-log (list 'similar-dur-options similar-options))
      ;; try and pick the most original frequency
      (setf
       similar-options
       (pick-original-options
	similar-options
	last-durs
	#'(lambda (x y) (similarp x y similar-dur-percent))))
      ;; (liminale-log (list 'unique-dur-options similar-options))
      ;; pick one
      (setf result (funcall picking-fn similar-options)))
    ;; when no ratios are supplied or no matches are found, find a random dur
    (unless options
      (setf result (get-random-original-dur type last-durs similar-dur-percent)))
    (add-last-dur type result)
    (round result)))

(defun get-random-original-dur (type last-durs similar-dur-percent)
  (get-random-original-dur-aux
   last-durs
   similar-dur-percent
   (min-duration type)
   (max-duration type)))

(defun get-random-original-dur-aux (last-durs similar-dur-percent min-secs max-secs)
  (let ((min-mult (ceiling min-secs *liminale-grid-mseconds*))
	(max-mult (floor max-secs *liminale-grid-mseconds*)))
    (labels ((helper (last-durs i)
	       (let* ((random-nr (random-nldd 0.8 (random-liminale)))
		      (mult (round (scale-to-log random-nr min-mult max-mult)))
		      (new-dur (* mult *liminale-grid-mseconds*)))
		 (if (remove-if-not
		      #'(lambda (dur) (similarp dur new-dur similar-dur-percent))
		      last-durs)
		     (if (> i 100)
			 (helper (first-n last-durs (floor (length last-durs) 2)) 0)
			 (helper last-durs (1+ i)))
		     new-dur))))
      (helper last-durs 0))))

;; *** get-new-frequency-aux
;;; Aux-function for getting a frequency that fits a list of other frequencies.
;;; - freqs: A list of frequencies, for which a match is calculated
;;; - picking-fn: a list of options will be generated. This function will be
;;;   called to select one of these frequencies.
;;; - skip-filter-similar-options: boolean.
(defun get-new-frequency-aux (type
			      &optional
				freqs
				(picking-fn #'first)
				skip-filter-similar-options
				(similar-freq-percent (* 100 (1- (expt 2 1/24)))))
  (let ((last-freqs (first-n (get-last-freqs type) (min-no-repetitions type)))
	(options '())
	(similar-options '())
	result)
    (unless freqs (push (or (car last-freqs) (car (get-last-freqs type))) freqs))
    ;; calculate freqs from ratios for each input-freq
    (loop for freq in freqs
	  for derivatives
	    = (loop for ratio in (freq-ratios type)
		    for new-freq = (* freq ratio)
		    when (<= (min-freq type) new-freq (max-freq type))
		      collect new-freq)
	  when derivatives do (push derivatives options))
    ;; filter for options that fit most ratios
    (setf similar-options
	  (if skip-filter-similar-options
	      (apply #'append options)
	      (filter-similar-options options similar-freq-percent)))
    ;; debugging
    ;; (liminale-log (list 'similar-freq-options similar-options))
    ;; try and pick the most original frequency
    (setf
     similar-options
     (pick-original-options
      similar-options
      last-freqs
      #'(lambda (x y) (similarp x y similar-freq-percent))))
    ;; (liminale-log (list 'unique-freq-options similar-options))
    ;; pick one
    (setf result (funcall picking-fn similar-options))
    (add-last-freq type result)
    (round result)))

;; *** playing-at-time
;;; time in ms
(defun playing-at-time (list-of-notes time-ms &optional (duration 0))
  (loop for note in list-of-notes
	for start = (note-start note)
	for end = (+ start (note-duration note))
	for range-end = (+ time-ms duration)
	when (and (<= start range-end) (<= time-ms end)) collect note))


;; ** tests

;; *** test-note-list
(defun test-note-list (note-list &optional (fn-name "test-note-list"))
  (unless (listp note-list)
    (error "~a: note-list not a list!" fn-name))
  (unless (loop for note in note-list always (equal 'note (type-of note)))
    (error "~a: not all elements are notes!" fn-name)))


;; ** midi

;; *** notes-to-midi
(defun notes-to-midi (note-list file &optional (tempo 60))
  (test-note-list note-list "notes-to-midi")
  (if (find-package :layers-utils)
      (let ((pitches '())
	    (durs '())
	    (starts '())
	    (velos '())
	    (channels '()))
	(loop for note in note-list
	      for freq = (note-freq note)
	      do (push (freq-to-midi (if (<= freq 0) 1 freq)) pitches)
	      do (push (/ (note-duration note) 1000) durs)
	      do (push (/ (note-start note) 1000) starts)
	      do (push (note-velocity note) velos)
	      do (push (note-channel note) channels))
	(funcall (find-symbol "LISTS-TO-MIDI" :layers-utils)
		 pitches durs starts
		 :velocity-list velos
		 :channel-list channels
		 :file file
		 :tempo tempo))
      (error "notes-to-midi: package layers-utils not found!")))


;; EOF notes.lsp
