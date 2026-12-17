(in-package #:diff-protocol)

;;; render-diff :summary / :sexp and parse-diff :sexp (brief: "Render / parse").

(defun %call-with-output (stream fn)
  "STREAM NIL → string; T → *STANDARD-OUTPUT* (dynamic); otherwise STREAM. FN takes a stream."
  (cond ((null stream) (with-output-to-string (s) (funcall fn s)))
        ((eq stream t) (funcall fn *standard-output*) nil)
        (t (funcall fn stream) nil)))

(defun %kind-letter (kind)
  (ecase kind (:add "A") (:remove "D") (:modify "M") (:move "R")))

(defmethod render-diff ((d diff) (format (eql :summary)) stream)
  (%call-with-output stream
                     (lambda (s)
                       (dolist (c (diff-changes d))
                         (cl:format s "~A~{ ~A~}~%"
                                    (%kind-letter (change-kind c)) (change-footprint c))))))

(defgeneric %change-form (change)
  (:documentation "Plain-data :SEXP form of one change (forces lazy content)."))

(defmethod %change-form ((c change))
  (let ((k (change-kind c)))
    `(:change :kind ,k :path ,(change-path c)
              ,@(when (eq k :move) `(:from ,(change-from c)))
              :footprint ,(change-footprint c)
              ,@(unless (eq k :add) `(:before ,(change-before c)))
              ,@(unless (eq k :remove) `(:after ,(change-after c)))
              ,@(when (change-children c)
                  `(:children ,(mapcar #'%change-form (change-children c)))))))

(defmethod %change-form ((c opaque-change))
  `(:opaque :kind ,(change-kind c) :footprint ,(change-footprint c)
            :description ,(opaque-change-description c)))

(defmethod render-diff ((d diff) (format (eql :sexp)) stream)
  (let ((form `(:diff :version 1
                      :engine ,(and (diff-engine d) (engine-name (diff-engine d)))
                      :level ,(diff-level d)
                      :changes ,(mapcar #'%change-form (diff-changes d)))))
    (%call-with-output stream
                       (lambda (s)
                         (with-standard-io-syntax
                           (let ((*package* (find-package '#:keyword))
                                 (*print-pretty* nil)
                                 ;; SBCL prints base-strings readably as #A(...); plain "..." is the
                                 ;; canonical form, and the content is plain data (validated by the engine).
                                 (*print-readably* nil))
                             (prin1 form s)))))))

;;; The :SEXP reader (diff-protocol#11). Not CL:READ: it reads only what RENDER-DIFF
;;; :SEXP writes. Proper lists, strings, characters (#\x, #\Name), integers, ratios,
;;; floats, keywords (interned in KEYWORD), symbols that already exist (pkg::name,
;;; pkg:name, or a bare name in CL-USER; never interned) and uninterned #:name. No
;;; other # syntax, no quote / backquote / comma / comment / dotted pair. Any failure
;;; is a DIFF-PARSE-ERROR naming the line.

(defparameter *sexp-max-depth* 1000
  "Deepest list nesting PARSE-DIFF :SEXP reads.")

(defparameter *sexp-max-number-length* 1000
  "Longest number token PARSE-DIFF :SEXP reads (bounds bignum and float parsing).")

(defstruct (%sexp-in (:constructor %make-sexp-in (stream)))
  (stream nil :type stream)
  (line 1 :type fixnum))

(defun %sexp-fail (in control &rest args)
  (error 'diff-parse-error :line (%sexp-in-line in) :text (apply #'format nil control args)))

(defun %sexp-peek (in)
  (peek-char nil (%sexp-in-stream in) nil nil))

(defun %sexp-next (in)
  (let ((c (read-char (%sexp-in-stream in) nil nil)))
    (when (eql c #\Newline) (incf (%sexp-in-line in)))
    c))

(defun %sexp-space-p (c)
  (and c (member c '(#\Space #\Tab #\Newline #\Return #\Page))))

(defun %sexp-delimiter-p (c)
  (or (null c) (%sexp-space-p c) (find c "()\";'`,")))

(defun %sexp-skip-space (in)
  (loop while (%sexp-space-p (%sexp-peek in)) do (%sexp-next in)))

(defun %sexp-escaped-char (in what)
  (or (%sexp-next in) (%sexp-fail in "end of input inside ~A" what)))

(defun %sexp-read-string (in)
  (with-output-to-string (s)
    (loop for c = (%sexp-next in)
          do (case c
               ((nil) (%sexp-fail in "end of input inside a string"))
               (#\" (return))
               (#\\ (write-char (%sexp-escaped-char in "a string") s))
               (t (write-char c s))))))

(defun %sexp-read-token (in)
  "The token at IN → (values name plain-p colons): NAME with unescaped letters upcased,
PLAIN-P when no \\ or | escape was used, COLONS the positions of unescaped colons."
  (let ((out (make-string-output-stream))
        (plain t)
        (colons '())
        (len 0))
    (loop for c = (%sexp-peek in)
          until (%sexp-delimiter-p c)
          do (%sexp-next in)
             (case c
               (#\\ (setf plain nil)
                (write-char (%sexp-escaped-char in "a symbol") out)
                (incf len))
               (#\| (setf plain nil)
                (loop for e = (%sexp-escaped-char in "|...|")
                      until (char= e #\|)
                      do (write-char (if (char= e #\\) (%sexp-escaped-char in "|...|") e) out)
                         (incf len)))
               (#\: (push len colons) (write-char c out) (incf len))
               (t (write-char (char-upcase c) out) (incf len))))
    (values (get-output-stream-string out) plain (nreverse colons))))

(defun %sexp-number-syntax (s)
  "S as CL number syntax (radix 10) → :INTEGER, :RATIO, :FLOAT, or NIL."
  (let ((n (length s))
        (i 0))
    (flet ((digits ()
             (let ((start i))
               (loop while (and (< i n) (char<= #\0 (char s i) #\9)) do (incf i))
               (- i start))))
      (when (and (< i n) (find (char s i) "+-")) (incf i))
      (let ((int (digits)))
        (cond
          ((= i n) (and (plusp int) :integer))
          ((char= (char s i) #\/)
           (incf i)
           (and (plusp int) (plusp (digits)) (= i n) :ratio))
          (t
           (let ((frac 0) (dot nil))
             (when (char= (char s i) #\.)
               (setf dot t)
               (incf i)
               (setf frac (digits)))
             (cond
               ((= i n)
                (cond ((and dot (plusp frac)) :float)
                      ((and dot (plusp int)) :integer)))
               ((and (or (plusp int) (plusp frac))
                     (find (char s i) "esfdlESFDL"))
                (incf i)
                (when (and (< i n) (find (char s i) "+-")) (incf i))
                (let ((e (digits)))
                  (and (<= 1 e 4) (= i n) :float)))))))))))

(defun %sexp-number (in s kind)
  (when (> (length s) *sexp-max-number-length*)
    (%sexp-fail in "number longer than ~D characters" *sexp-max-number-length*))
  (ecase kind
    (:integer (parse-integer s :end (if (char= #\. (char s (1- (length s)))) (1- (length s)) (length s))))
    (:ratio (let* ((slash (position #\/ s))
                   (den (parse-integer s :start (1+ slash))))
              (when (zerop den) (%sexp-fail in "zero denominator in ~A" s))
              (/ (parse-integer s :end slash) den)))
    ;; Only sign, digits, a dot and an exponent marker reach here: READ interns nothing.
    (:float (handler-case (with-standard-io-syntax
                              (let ((*read-eval* nil)) (read-from-string s)))
              (error () (%sexp-fail in "bad float ~A" s))))))

(defun %sexp-find-symbol (in name package-name)
  (let ((package (find-package package-name)))
    (unless package
      (%sexp-fail in "no package ~S" package-name))
    (multiple-value-bind (symbol status) (find-symbol name package)
      (unless status
        (%sexp-fail in "no symbol ~A::~A (the :SEXP reader interns nothing)"
                    (package-name package) name))
      symbol)))

(defun %sexp-token-object (in name plain colons)
  (let ((kind (and plain (null colons) (%sexp-number-syntax name))))
    (cond
      (kind (%sexp-number in name kind))
      ((and plain (every (lambda (c) (char= c #\.)) name))
       (%sexp-fail in "dot syntax is not allowed"))
      ((null colons)
       (%sexp-find-symbol in name "COMMON-LISP-USER"))
      (t
       (let ((p (first colons)))
         (cond
           ((and (= p 0) (null (rest colons)) (> (length name) 1))
            (intern (subseq name 1) :keyword))
           ((and (plusp p)
                 (or (null (rest colons))
                     (and (= (second colons) (1+ p)) (null (cddr colons))))
                 (< (+ p (length colons)) (length name)))
            (%sexp-find-symbol in (subseq name (+ p (length colons))) (subseq name 0 p)))
           (t (%sexp-fail in "bad package marker in ~S" name))))))))

(defun %sexp-read-dispatch (in)
  "After #: a character (#\\x, #\\Name) or an uninterned symbol (#:name)."
  (let ((c (%sexp-next in)))
    (case c
      (#\\
       (let* ((first (%sexp-escaped-char in "a character"))
              (name (with-output-to-string (s)
                      (write-char first s)
                      (loop until (%sexp-delimiter-p (%sexp-peek in))
                            do (write-char (%sexp-next in) s)))))
         (cond ((= (length name) 1) first)
               ((and (<= (length name) 100) (name-char name)))
               (t (%sexp-fail in "unknown character name ~S" name)))))
      (#\:
       (multiple-value-bind (name plain colons) (%sexp-read-token in)
         (declare (ignore plain))
         (when (or colons (zerop (length name)))
           (%sexp-fail in "bad uninterned symbol #:~A" name))
         (make-symbol name)))
      ((nil) (%sexp-fail in "end of input after #"))
      (t (%sexp-fail in "#~A syntax is not allowed" c)))))

(defun %sexp-read (in depth)
  (%sexp-skip-space in)
  (let ((c (%sexp-peek in)))
    (case c
      ((nil) (%sexp-fail in "end of input"))
      (#\(
       (%sexp-next in)
       (when (>= depth *sexp-max-depth*)
         (%sexp-fail in "lists nested deeper than ~D" *sexp-max-depth*))
       (let ((items '()))
         (loop
           (%sexp-skip-space in)
           (case (%sexp-peek in)
             ((nil) (%sexp-fail in "end of input inside a list"))
             (#\) (%sexp-next in) (return (nreverse items)))
             (t (push (%sexp-read in (1+ depth)) items))))))
      (#\) (%sexp-fail in "unexpected )"))
      (#\" (%sexp-next in) (%sexp-read-string in))
      (#\# (%sexp-next in) (%sexp-read-dispatch in))
      ((#\; #\' #\` #\,) (%sexp-fail in "~A syntax is not allowed" c))
      (t (multiple-value-call #'%sexp-token-object in (%sexp-read-token in))))))

(defun %change-from-form (form)
  (unless (and (consp form) (member (first form) '(:change :opaque)))
    (error 'type-error :datum form :expected-type '(cons (member :change :opaque))))
  (ecase (first form)
    (:change
     (destructuring-bind (&key kind path from footprint (before nil before-p)
                            (after nil after-p) children)
         (rest form)
       (apply #'make-change kind :path path :from from :footprint footprint
              :children (mapcar #'%change-from-form children)
              (append (when before-p (list :before before))
                      (when after-p (list :after after))))))
    (:opaque
     (destructuring-bind (&key kind footprint description) (rest form)
       (make-opaque-change kind :footprint footprint :description description)))))

(defmethod parse-diff ((format (eql :sexp)) input)
  (check-type input (or string stream))
  (handler-bind ((error (lambda (c)
                          ;; Every failure is a DIFF-PARSE-ERROR (diff-protocol#11).
                          (unless (typep c 'diff-parse-error)
                            (error 'diff-parse-error
                                   :text (let ((*print-length* 8) (*print-level* 3))
                                           (princ-to-string c)))))))
    (let* ((in (%make-sexp-in (if (stringp input) (make-string-input-stream input) input)))
           (form (%sexp-read in 0)))
      (when (stringp input)
        (%sexp-skip-space in)
        (when (%sexp-peek in)
          (%sexp-fail in "text after the diff")))
      (unless (and (consp form) (eq (first form) :diff))
        (error 'diff-parse-error :text "not a (:DIFF ...) form"))
      (destructuring-bind (&key version engine (level :changes) changes) (rest form)
        (unless (eql version 1)
          (error 'diff-parse-error :text (format nil "unsupported :VERSION ~S" version)))
        (make-diff (mapcar #'%change-from-form changes)
                   :engine (and engine
                                (or (and (keywordp engine) (find-diff-engine engine))
                                    (error 'diff-parse-error
                                           :text (format nil "unknown engine ~S" engine))))
                   :level level)))))
