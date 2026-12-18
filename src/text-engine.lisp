(in-package #:diff-protocol)

;;; R1 text engine (brief: "R1 — locked", "Text engine", "diff3").
;;; One line core shared by hunks, context, diff3, rename similarity and the
;;; unified body: Myers / histogram → ascending matched pairs → changed runs.

(defclass text-diff-engine (diff-engine)
  ((algorithm :initarg :algorithm :initform :myers :reader text-engine-algorithm))
  (:documentation "Line-based engine for strings. ENGINE-NAME → :TEXT.
ALGORITHM is :MYERS (minimal, default) or :HISTOGRAM; anything else → TYPE-ERROR
from MAKE-INSTANCE."))

(defmethod initialize-instance :after ((e text-diff-engine) &key)
  (let ((algorithm (text-engine-algorithm e)))
    (unless (member algorithm '(:myers :histogram))
      (error 'type-error :datum algorithm :expected-type '(member :myers :histogram)))))

(defmethod engine-name ((e text-diff-engine))
  :text)

(register-diff-engine :text (make-instance 'text-diff-engine))

;;; Lines

(defun split-lines (string)
  "→ fresh list of the lines of STRING, each with its #\\Newline terminator; a last line
without one is kept as is. \"\" → NIL. #\\Return stays part of the line (CRLF lines are
\"...\\r\\n\"). (apply #'concatenate 'string (split-lines s)) is STRING= to S."
  (check-type string string)
  (let ((out '())
        (n (length string))
        (start 0))
    (loop while (< start n)
          do (let* ((p (position #\Newline string :start start))
                    (end (if p (1+ p) n)))
               (push (subseq string start end) out)
               (setf start end)))
    (nreverse out)))

(defun %line-vector (string)
  (coerce (split-lines string) 'simple-vector))

(defun %join-lines (lines)
  "LINES (a list of strings) concatenated, through a string stream (no APPLY, so no
CALL-ARGUMENTS-LIMIT)."
  (with-output-to-string (s)
    (dolist (l lines) (write-string l s))))

(defun %has-newline-p (line)
  (and (plusp (length line)) (char= #\Newline (char line (1- (length line))))))

;;; Myers (minimal, O(ND)) and histogram, over index ranges of line vectors.
;;; Both return ascending matched pairs ((i . j) ...).

(defparameter *myers-max-d* 2000
  "Edit steps one middle-snake search may take. A range that needs more is taken as
replaced as a whole (no matched lines), so time stays O((N+M) x this) (diff-protocol#13).")

(defun %myers (av bv as ae bs be)
  "Matched index pairs ((i . j) ...), ascending, of a minimal edit script between
AV[AS,AE) and BV[BS,BE): Myers' linear-space divide and conquer (common prefix and
suffix trimmed, then the middle snake splits the rest). O(N+M) space. A range whose
middle snake lies past *MYERS-MAX-D* steps is left unmatched (not minimal then)."
  (let* ((top (min *myers-max-d* (1+ (floor (+ (- ae as) (- be bs) 1) 2))))
         (off (1+ top))
         (vf (make-array (+ 3 (* 2 off)) :element-type 'fixnum :initial-element -1))
         (vb (make-array (+ 3 (* 2 off)) :element-type 'fixnum :initial-element -1))
         (out '()))
    (labels ((same (x y) (string= (svref av x) (svref bv y)))
             (split-point (x0 x1 y0 y1)
               ;; -> (values x y), the start of a snake on an optimal path, or NIL past TOP steps.
               (let* ((n (- x1 x0))
                      (m (- y1 y0))
                      (dmax (min top (1+ (floor (+ n m 1) 2))))
                      (delta (- n m))
                      (odd (oddp delta)))
                 (setf (aref vf (+ off 1)) 0
                       (aref vb (+ off 1)) 0)
                 (dotimes (d dmax)
                   (loop for k from d downto (- d) by 2
                         do (let* ((i (+ off k))
                                   (x (if (or (= k (- d))
                                              (and (/= k d) (< (aref vf (1- i)) (aref vf (1+ i)))))
                                          (aref vf (1+ i))
                                          (1+ (aref vf (1- i)))))
                                   (y (- x k))
                                   (sx x)
                                   (sy y))
                              (loop while (and (< x n) (< -1 y m) (same (+ x0 x) (+ y0 y)))
                                    do (incf x) (incf y))
                              (setf (aref vf i) x)
                              (when (and odd (<= (abs (- k delta)) (1- d))
                                         (>= (+ x (aref vb (+ off (- delta k)))) n))
                                (return-from split-point (values (+ x0 sx) (+ y0 sy))))))
                   (loop for k from d downto (- d) by 2
                         do (let* ((i (+ off k))
                                   (x (if (or (= k (- d))
                                              (and (/= k d) (< (aref vb (1- i)) (aref vb (1+ i)))))
                                          (aref vb (1+ i))
                                          (1+ (aref vb (1- i)))))
                                   (y (- x k)))
                              (loop while (and (< x n) (< -1 y m)
                                               (same (+ x0 (- n x 1)) (+ y0 (- m y 1))))
                                    do (incf x) (incf y))
                              (setf (aref vb i) x)
                              (when (and (not odd) (<= (abs (- k delta)) d)
                                         (>= (+ x (aref vf (+ off (- delta k)))) n))
                                (return-from split-point (values (+ x0 (- n x)) (+ y0 (- m y))))))))
                 nil))
             (solve (x0 x1 y0 y1)
               (loop while (and (< x0 x1) (< y0 y1) (same x0 y0))
                     do (push (cons x0 y0) out) (incf x0) (incf y0))
               (let ((suffix '()))
                 (loop while (and (< x0 x1) (< y0 y1) (same (1- x1) (1- y1)))
                       do (decf x1) (decf y1) (push (cons x1 y1) suffix))
                 (when (and (< x0 x1) (< y0 y1))
                   (multiple-value-bind (sx sy) (split-point x0 x1 y0 y1)
                     ;; No split, or one that does not shrink the problem: replaced.
                     (when (and sx
                                (<= x0 sx x1) (<= y0 sy y1)
                                (not (and (= sx x0) (= sy y0)))
                                (not (and (= sx x1) (= sy y1))))
                       (solve x0 sx y0 sy)
                       (solve sx x1 sy y1))))
                 (dolist (p suffix) (push p out)))))
      (solve as ae bs be)
      (nreverse out))))

(defun %matching-run (av bv i j as ae bs be)
  "Extend the matching pair (I,J) in both directions within the two ranges."
  (let ((x i) (y j))
    (loop while (and (> x as) (> y bs)
                     (string= (svref av (1- x)) (svref bv (1- y))))
          do (decf x) (decf y))
    (loop while (and (< i ae) (< j be) (string= (svref av i) (svref bv j)))
          do (incf i) (incf j))
    (values x y (- i x))))

(defun %histogram-anchor (av bv as ae bs be)
  "Find the longest run containing a rarest common line. Prefer earlier
starts in B, then A. Return the two starts and the length."
  (let ((index (make-hash-table :test #'equal :size (- ae as))))
    ;; Entries hold (count . positions). A line seen more than 64 times
    ;; may extend a match, but cannot start one.
    (loop for i downfrom (1- ae) to as
          for line = (svref av i)
          for entry = (or (gethash line index) (setf (gethash line index) (list 0)))
          when (<= (incf (car entry)) 64) do (push i (cdr entry)))
    (let ((rare (loop for j from bs below be
                      for entry = (gethash (svref bv j) index)
                      when entry minimize (car entry))))
      (unless (and rare (<= rare 64))
        (return-from %histogram-anchor nil))
      (let ((ends (make-array (+ (- ae as) (- be bs)) :initial-element bs))
            (best-i as) (best-j bs) (best-length 0))
        (flet ((consider (i j)
                 ;; One slot per diagonal I-J. Skip pairs in a run we already extended.
                 (let ((diagonal (+ (- i j) (- be as 1))))
                   (when (>= j (svref ends diagonal))
                     (multiple-value-bind (x y len) (%matching-run av bv i j as ae bs be)
                       (setf (svref ends diagonal) (+ y len))
                       (when (or (> len best-length)
                                 (and (= len best-length)
                                      (or (< y best-j) (and (= y best-j) (< x best-i)))))
                         (setf best-i x best-j y best-length len)))))))
          (loop for j from bs below be
                for entry = (gethash (svref bv j) index)
                when (eql rare (car entry))
                  do (dolist (i (cdr entry)) (consider i j))))
        (values best-i best-j best-length)))))

(defun %histogram (av bv as ae bs be &optional (depth 32))
  "Split around rare common runs. Bound both recursive depth and the
number of times a skewed split can make us index the same lines."
  (unless (or (= as ae) (= bs be))
    (multiple-value-bind (i j len)
        (when (plusp depth) (%histogram-anchor av bv as ae bs be))
      (if i
          (nconc (%histogram av bv as i bs j (1- depth))
                 (loop for k below len collect (cons (+ i k) (+ j k)))
                 (%histogram av bv (+ i len) ae (+ j len) be (1- depth)))
          (%myers av bv as ae bs be)))))

(defun %matches (algorithm av bv)
  (ecase algorithm
    (:myers (%myers av bv 0 (length av) 0 (length bv)))
    (:histogram (%histogram av bv 0 (length av) 0 (length bv)))))

(defun %runs (pairs la lb)
  "Changed runs (i0 i1 j0 j1), ascending: the maximal gaps between matched pairs."
  (let ((i 0) (j 0) (out '()))
    (dolist (p (append pairs (list (cons la lb))) (nreverse out))
      (when (or (< i (car p)) (< j (cdr p)))
        (push (list i (car p) j (cdr p)) out))
      (setf i (1+ (car p)) j (1+ (cdr p))))))

(defun %line-runs (algorithm av bv)
  (%runs (%matches algorithm av bv) (length av) (length bv)))

(defun %lcs-length (av bv)
  "Longest common subsequence length of two line vectors (Myers is minimal)."
  (length (%myers av bv 0 (length av) 0 (length bv))))

(defun %context-runs (runs n la)
  "Runs widened by N unchanged lines each way (clipped), merged when the unchanged gap
between two runs is <= 2N (git). Lines outside the runs match one to one, so the
widening is the same on both sides."
  (let ((groups '()))
    (dolist (r runs)
      (if (and groups (<= (- (first r) (second (first groups))) (* 2 n)))
          (let ((g (first groups)))
            (setf (second g) (second r) (fourth g) (fourth r)))
          (push (copy-list r) groups)))
    (mapcar (lambda (g)
              (destructuring-bind (i0 i1 j0 j1) g
                (let ((lead (min n i0))
                      (trail (min n (- la i1))))
                  (list (- i0 lead) (+ i1 trail) (- j0 lead) (+ j1 trail)))))
            (nreverse groups))))

;;; Hunks

(defun %text-fp (start end)
  (format nil "text:/~D-~D" start end))

(defun %make-hunk (p before after)
  "A hunk change at (P) replacing line list BEFORE by AFTER."
  (apply #'make-change (cond ((null before) :add) ((null after) :remove) (t :modify))
         :path (list p)
         :footprint (list (%text-fp p (+ p (length before))))
         (append (when before (list :before before))
                 (when after (list :after after)))))

(defun %vector-lines (v start end)
  (coerce (subseq v start end) 'list))

(defun %text-hunks (e a b context)
  "Hunks of A → B, descending."
  (let* ((av (%line-vector a))
         (bv (%line-vector b))
         (runs (%line-runs (text-engine-algorithm e) av bv))
         (runs (if (plusp context) (%context-runs runs context (length av)) runs)))
    (reverse (mapcar (lambda (r)
                       (destructuring-bind (i0 i1 j0 j1) r
                         (%make-hunk i0 (%vector-lines av i0 i1) (%vector-lines bv j0 j1))))
                     runs))))

(defun %check-text (e x)
  (unless (stringp x)
    (error 'unsupported-content :engine e :content x)))

(defmethod state-equal ((e text-diff-engine) a b)
  (and (stringp a) (stringp b) (string= a b)))

(defmethod compute-diff ((e text-diff-engine) a b &key (level :changes) (context 0))
  (check-type level diff-level)
  (check-type context (integer 0))
  (%check-text e a)
  (%check-text e b)
  (make-diff
   (cond ((string= a b) '())
         ((eq level :summary)
          (list (make-change :modify :footprint (list "text:/")
                                     :before-fn (lambda () a) :after-fn (lambda () b))))
         ((eq level :content)
          (list (make-change :modify :footprint (list "text:/") :before a :after b
                                     :children (%text-hunks e a b context))))
         (t (%text-hunks e a b context)))
   :engine e :level level))

;;; Apply

(defmethod apply-change ((e text-diff-engine) state (c opaque-change) d)
  (declare (ignore state))
  (error 'unsupported-content :engine e :content c :change c :diff d))

(defstruct (%text-work (:constructor %make-text-work (lines limit tail)))
  "APPLY-DIFF's working state for a text (diff-protocol#14): LINES[0,LIMIT) as in the
text, then TAIL, the lines already placed. A change below LIMIT costs O(its size), so a
diff in descending order (as COMPUTE-DIFF makes them) applies in linear time."
  (lines #() :type simple-vector)
  (limit 0 :type fixnum)
  (tail '() :type list))

(defun %text-work (string)
  (let ((lines (coerce (split-lines string) 'simple-vector)))
    (%make-text-work lines (length lines) '())))

(defun %work-lines (w)
  "All lines of W, a fresh list."
  (let ((lines (%text-work-lines w)))
    (append (loop for i below (%text-work-limit w) collect (svref lines i))
            (%text-work-tail w))))

(defun %work-string (w)
  (let ((lines (%text-work-lines w)))
    (with-output-to-string (s)
      (dotimes (i (%text-work-limit w)) (write-string (svref lines i) s))
      (dolist (l (%text-work-tail w)) (write-string l s)))))

(defun %work-from-lines (lines)
  (let ((v (coerce lines 'simple-vector)))
    (%make-text-work v (length v) '())))

(defun %work-apply (e w c d)
  "W after leaf change C: a new %TEXT-WORK (W is not changed)."
  (declare (ignore e))
  (if (null (change-path c))
      (let ((s (%work-string w)))
        (if (string= s (change-before c))
            (%text-work (change-after c))
            (error 'apply-conflict :reason :before-mismatch :actual s :change c :diff d)))
      (let* ((p (first (change-path c)))
             (before (change-before c))
             (end (and (integerp p) (+ p (length before)))))
        (unless (and (integerp p) (<= 0 p))
          (error 'apply-conflict :reason :missing :actual nil :change c :diff d))
        (when (> end (%text-work-limit w))
          ;; Reaches lines already placed (a change out of descending order): start over
          ;; from the whole text.
          (setf w (%work-from-lines (%work-lines w))))
        (let ((lines (%text-work-lines w))
              (limit (%text-work-limit w)))
          (unless (<= end limit)
            (error 'apply-conflict :reason :missing :actual nil :change c :diff d))
          (unless (loop for i from p for b in before always (string= (svref lines i) b))
            (error 'apply-conflict :reason :before-mismatch
                                   :actual (loop for i from p below end collect (svref lines i))
                                   :change c :diff d))
          (let ((tail (%text-work-tail w)))
            (loop for i from (1- limit) downto end do (push (svref lines i) tail))
            (%make-text-work lines p (append (change-after c) tail)))))))

(defmethod apply-change ((e text-diff-engine) state (c change) d)
  (typecase state
    (%text-work (%work-apply e state c d))
    (string (%work-string (%work-apply e (%text-work state) c d)))
    (t (error 'unsupported-content :engine e :content state :change c :diff d))))

(defmethod put-value ((e text-diff-engine) state (c change) value d)
  (unless (or (stringp state) (%text-work-p state))
    (error 'unsupported-content :engine e :content state :change c :diff d))
  (let* ((value-string (if (stringp value) value (%join-lines value)))
         (new (if (null (change-path c))
                  (split-lines value-string)
                  (let* ((lines (if (stringp state) (split-lines state) (%work-lines state)))
                         (n (length lines))
                         (p (min n (max 0 (first (change-path c)))))
                         (end (min n (+ p (length (change-before c))))))
                    (append (subseq lines 0 p) (split-lines value-string)
                            (nthcdr end lines))))))
    (if (stringp state)
        (%join-lines new)
        (%work-from-lines new))))

(defmethod %apply-end ((e text-diff-engine) state)
  (if (%text-work-p state) (%work-string state) state))

(defmethod %apply-begin ((e text-diff-engine) state)
  ;; Only for this class: a subclass with its own APPLY-CHANGE keeps plain strings.
  (if (and (stringp state) (eq (class-of e) (find-class 'text-diff-engine)))
      (%text-work state)
      state))

;;; diff3

(defun %diff3-regions (e base ours theirs)
  "→ ascending regions (start end status ours-lines theirs-lines) over BASE's lines;
STATUS :OURS, :THEIRS, :BOTH (same lines) or :CONFLICT. Two hunks [s1,e1) [s2,e2)
interact when s1 <= e2 and s2 <= e1; regions close that relation transitively."
  (%check-text e base)
  (%check-text e ours)
  (%check-text e theirs)
  (let* ((algorithm (text-engine-algorithm e))
         (bv (%line-vector base))
         (ov (%line-vector ours))
         (tv (%line-vector theirs))
         (hunks (stable-sort
                 (append (mapcar (lambda (r) (cons :ours r)) (%line-runs algorithm bv ov))
                         (mapcar (lambda (r) (cons :theirs r)) (%line-runs algorithm bv tv)))
                 #'< :key #'second))
         (groups '()))
    ;; Sorted by start: a hunk joins the open region iff its start <= the region's end.
    (dolist (h hunks)
      (if (and groups (<= (second h) (second (first groups))))
          (let ((g (first groups)))
            (setf (second g) (max (second g) (third h)))
            (push h (third g)))
          (push (list (second h) (third h) (list h)) groups)))
    (flet ((side-lines (side start end members vec)
             (let ((pos start) (out '()))
               (dolist (h (reverse members))
                 (when (eq (first h) side)
                   (destructuring-bind (i0 i1 j0 j1) (rest h)
                     (setf out (append out (%vector-lines bv pos i0) (%vector-lines vec j0 j1))
                           pos i1))))
               (append out (%vector-lines bv pos end)))))
      (mapcar (lambda (g)
                (destructuring-bind (start end members) g
                  (let* ((has-ours (find :ours members :key #'first))
                         (has-theirs (find :theirs members :key #'first))
                         (o (side-lines :ours start end members ov))
                         (x (side-lines :theirs start end members tv)))
                    (list start end
                          (cond ((not has-theirs) :ours)
                                ((not has-ours) :theirs)
                                ((equal o x) :both)
                                (t :conflict))
                          o x))))
              (nreverse groups)))))

(defmethod merge-states ((e text-diff-engine) base ours theirs resolve)
  (let* ((bv (%line-vector base))
         (merged '())
         (conflicts '()))
    (dolist (r (%diff3-regions e base ours theirs))
      (destructuring-bind (start end status o x) r
        (let ((before (%vector-lines bv start end)))
          (ecase status
            ((:ours :both) (push (%make-hunk start before o) merged))
            (:theirs (push (%make-hunk start before x) merged))
            (:conflict
             (push (%conflict (%make-hunk start before o) (%make-hunk start before x))
                   conflicts)
             (when (eq resolve :theirs)
               (push (%make-hunk start before x) merged)))))))
    ;; MERGED is descending (pushed in ascending order).
    (values (make-diff merged :engine e :level :changes)
            (nreverse conflicts))))

(defmethod rebase-states ((e text-diff-engine) d onto base)
  (rebase-by-merge e d onto base))

(defun merge-texts (base ours theirs &key engine (style :merge)
                                          (ours-label "ours") (base-label "base")
                                          (theirs-label "theirs"))
  "Three-way merge of strings → (values merged-string conflicts). CONFLICTS is the
second value of THREE-WAY-DIFF. Each conflict region is written with markers
(\"<<<<<<< ours\", STYLE :DIFF3 adds \"||||||| base\", \"=======\", \">>>>>>> theirs\").
ENGINE defaults to (find-diff-engine :text)."
  (check-type style (member :merge :diff3))
  (let* ((e (or engine (find-diff-engine :text)))
         (bv (%line-vector base))
         (regions (%diff3-regions e base ours theirs))
         (conflicts (nth-value 1 (three-way-diff e base ours theirs))))
    (values
     (with-output-to-string (s)
       (flet ((lines (ls)
                (dolist (l ls) (write-string l s))
                (let ((last (car (last ls))))
                  (when (and last (not (%has-newline-p last)))
                    (terpri s)))))
         (let ((pos 0))
           (dolist (r regions)
             (destructuring-bind (start end status o x) r
               (dolist (l (%vector-lines bv pos start)) (write-string l s))
               (ecase status
                 ((:ours :both) (dolist (l o) (write-string l s)))
                 (:theirs (dolist (l x) (write-string l s)))
                 (:conflict
                  (format s "<<<<<<< ~A~%" ours-label)
                  (lines o)
                  (when (eq style :diff3)
                    (format s "||||||| ~A~%" base-label)
                    (lines (%vector-lines bv start end)))
                  (format s "=======~%")
                  (lines x)
                  (format s ">>>>>>> ~A~%" theirs-label)))
               (setf pos end)))
           (dolist (l (%vector-lines bv pos (length bv))) (write-string l s)))))
     conflicts)))
