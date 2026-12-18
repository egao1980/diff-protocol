(in-package #:diff-protocol/tests)

;;; 2026-12-17 review (cl-stack#892): diff-protocol#11 (:SEXP reader), #12 (patch
;;; paths), #13 (Myers memory), #14 (text apply cost, unified parser corners).

(defun parse-error-of (thunk)
  "The error THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (error (c) c)))

(defmacro consed (&body body)
  "→ bytes consed by BODY (SBCL), or 0 elsewhere."
  #+sbcl `(let ((start (sb-ext:get-bytes-consed)))
            (progn ,@body)
            (- (sb-ext:get-bytes-consed) start))
  #-sbcl `(progn ,@body 0))

(defun numbered (prefix n)
  "N lines PREFIX0 … PREFIX(N-1)."
  (with-output-to-string (s)
    (dotimes (i n) (format s "~A~D~%" prefix i))))

;;; #11: parse-diff :sexp is a restricted reader

(deftest sexp-parse-interns-nothing
  (let ((c (parse-error-of
            (lambda ()
              (d:parse-diff :sexp "(:diff :version 1 :changes ((:change :kind :add :path (cl-user::diff-review-pwned-1 asdf::diff-review-pwned-2) :after 1)))")))))
    (ok (typep c 'd:diff-parse-error) "unknown symbols are a parse error")
    (ok (null (find-symbol "DIFF-REVIEW-PWNED-1" :cl-user)) "no symbol in CL-USER")
    (ok (null (find-symbol "DIFF-REVIEW-PWNED-2" :asdf)) "no symbol in ASDF")))

(deftest-parametrize sexp-parse-refuses
    ((text) :ids ("read-eval" "read-eval-inside" "vector" "big-vector" "unbalanced" "stray-close"
                  "quote" "dotted" "no-package" "unknown-engine" "bad-version" "odd-plist"
                  "unknown-key" "not-a-diff" "bad-change" "trailing" "empty" "deep")
     ("#.(error \"read-eval must be off\")")
     ("(:diff :version 1 :changes (#.(+ 1 2)))")
     ("#3(a)")
     ("#3000000(a)")
     ("(:diff :version 1")
     (")")
     ("(:diff :version 1 :changes '())")
     ("(:diff :version 1 . 2)")
     ("(:diff :version 1 :changes ((:change :kind :add :path (no-such-package-zz::x) :after 1)))")
     ("(:diff :version 1 :engine :nonexistent :changes ())")
     ("(:diff :version 2 :changes ())")
     ("(:diff :version 1 :changes)")
     ("(:diff :version 1 :bogus 3 :changes ())")
     ("(:patch :version 1)")
     ("(:diff :version 1 :changes ((:change :kind :rename :path (:a))))")
     ("(:diff :version 1 :changes ()) (:more)")
     ("")
     ((make-string 100000 :initial-element (code-char 40))))
  (ok (typep (parse-error-of (lambda () (d:parse-diff :sexp text))) 'd:diff-parse-error)))

(deftest sexp-parse-bounded-allocation
  (ok (< (consed (parse-error-of (lambda () (d:parse-diff :sexp "#3000000(a)")))) 1000000)
      "11 characters do not allocate a 24 MB vector"))

(deftest sexp-parse-reports-line
  (let ((c (parse-error-of (lambda () (d:parse-diff :sexp (nl "(:diff :version 1" ":changes" "#.(x))"))))))
    (ok (typep c 'd:diff-parse-error))
    (ok (eql 3 (and c (d:diff-parse-error-line c))) "1-based line of the bad syntax")))

(deftest sexp-round-trip-plain-data
  (let* ((e (d:find-diff-engine :sexp))
         (a (list :a (list 'defun 'car t nil) :b 1.5d0 :c (code-char 32) :n -12))
         (b (list :a (list 'defun 'cdr t nil '|a b| :new-key) :b 1/3 :c (code-char 97)
                  :d "x\"y\\z" :e (code-char 200) :f (code-char 1) :g -2.5e-3 :h 12345678901234567890
                  :n 7))
         (text (d:render-diff (d:compute-diff e a b) :sexp nil))
         (back (d:parse-diff :sexp text)))
    (ok (equal text (d:render-diff back :sexp nil)) "render → parse → render is string=")
    (ok (d:state-equal e b (d:apply-diff a back)))))

(deftest sexp-round-trip-uninterned
  (let* ((e (d:find-diff-engine :sexp))
         (text (d:render-diff (d:compute-diff e '(:a 1) (list :a (make-symbol "G1"))) :sexp nil))
         (after (d:change-after (first (d:diff-changes (d:parse-diff :sexp text))))))
    (ok (and (symbolp after) (null (symbol-package after)) (string= "G1" (symbol-name after))))))

;;; #12: patch paths never leave the root

(deftest-parametrize unified-refuses-escaping-paths
    ((text) :ids ("plus-dotdot" "plus-empty" "minus-dotdot" "dot" "rename-to" "rename-from"
                  "copy-to" "git-header-binary" "quoted-dotdot" "nul")
     ((nl "--- /dev/null" "+++ b/../../etc/cron.d/x" "@@ -0,0 +1 @@" "+evil"))
     ((nl "--- /dev/null" "+++ b//etc/passwd" "@@ -0,0 +1 @@" "+evil"))
     ((nl "--- a/../x" "+++ /dev/null" "@@ -1 +0,0 @@" "-x"))
     ((nl "--- a/./x" "+++ b/./x" "@@ -1 +1 @@" "-x" "+y"))
     ((nl "diff --git a/a b/b" "similarity index 100%" "rename from a" "rename to ../../b"))
     ((nl "diff --git a/a b/b" "similarity index 100%" "rename from ../a" "rename to b"))
     ((nl "diff --git a/a b/b" "similarity index 100%" "copy from a" "copy to x/../../b"))
     ((nl "diff --git a/../x b/../x" "new file mode 100644" "Binary files /dev/null and b/../x differ"))
     ((nl "--- /dev/null" "+++ \"b/../x\"" "@@ -0,0 +1 @@" "+evil"))
     ((nl "--- /dev/null" "+++ \"b/a\\000b\"" "@@ -0,0 +1 @@" "+evil")))
  (ok (typep (parse-error-of (lambda () (d:parse-diff :unified text))) 'd:diff-parse-error)))

(deftest unified-keeps-dotted-names
  (let ((d (d:parse-diff :unified (nl "--- /dev/null" "+++ b/..a/.b/c.." "@@ -0,0 +1 @@" "+x"))))
    (ok (equal '(("..a" ".b" "c..")) (mapcar #'d:change-path (d:diff-changes d))))))

(deftest tree-refuses-escaping-names
  (ok (signals (d:make-tree ".." (d:make-tree-file "x")) 'type-error))
  (ok (signals (d:make-tree "." (d:make-tree-file "x")) 'type-error))
  (let ((d (d:parse-diff :sexp "(:diff :version 1 :engine :tree :changes ((:change :kind :add :path (\"..\" \"x\") :footprint (\"tree:/../x\") :after (:file :type :text :content \"evil\" :mode nil))))")))
    (ok (signals (d:apply-diff (d:make-tree) d) 'error) "apply-diff does not create .."))
  (let ((d (d:parse-diff :sexp "(:diff :version 1 :engine :tree :changes ((:change :kind :add :path (\"a\") :footprint (\"tree:/a\") :after (:dir (\"..\" (:file :type :text :content \"evil\" :mode nil))))))")))
    (ok (signals (d:apply-diff (d:make-tree) d) 'error) "nor a directory value holding ..")))

;;; #13: Myers in linear space

(deftest myers-unrelated-bounded
  (let ((a (numbered "a" 4000))
        (b (numbered "b" 4000))
        (d nil))
    (ok (< (consed (setf d (d:compute-diff *text* a b))) 20000000)
        "two unrelated 4,000-line texts: under 20 MB consed")
    (ok (equal b (d:apply-diff a d)))
    (ok (< (consed (d:compute-diff *histogram* a b)) 20000000) "histogram falls back the same way")))

(deftest myers-big-file-few-edits
  (let* ((n 50000)
         (a (numbered "line " n))
         (b (with-output-to-string (s)
              (dotimes (i n)
                (format s (if (zerop (mod i 1000)) "changed ~D~%" "line ~D~%") i))))
         (d nil))
    (ok (< (consed (setf d (d:compute-diff *text* a b))) 60000000)
        "50,000 lines, 50 edits: linear memory")
    (ok (= 50 (length (d:diff-changes d))))
    (ok (equal b (d:apply-diff a d)))))

(defun dp-lcs (a b)
  "Reference LCS length of two line lists (O(NM) table)."
  (let* ((av (coerce a 'vector)) (bv (coerce b 'vector))
         (m (length bv))
         (row (make-array (1+ m) :initial-element 0)))
    (loop for x across av
          do (let ((diag 0))
               (loop for j from 1 to m
                     do (let ((up (aref row j)))
                          (setf (aref row j)
                                (if (string= x (aref bv (1- j)))
                                    (1+ diag)
                                    (max up (aref row (1- j)))))
                          (setf diag up)))))
    (aref row m)))

(defun lcg (seed)
  "A small deterministic generator: (funcall g n) → an integer below N."
  (lambda (n)
    (setf seed (mod (+ (* seed 1103515245) 12345) 2147483648))
    (mod (floor seed 65536) n)))

(deftest myers-stays-minimal
  (let ((rnd (lcg 1217))
        (bad nil))
    (dotimes (case 300)
      (let* ((alphabet (1+ (funcall rnd 6)))
             (a (loop repeat (funcall rnd 40) collect (format nil "~D~%" (funcall rnd alphabet))))
             (b (loop repeat (funcall rnd 40) collect (format nil "~D~%" (funcall rnd alphabet))))
             (sa (apply #'cat a))
             (sb (apply #'cat b))
             (d (d:compute-diff *text* sa sb :level :changes))
             (removed (reduce #'+ (mapcar (lambda (c) (length (d:change-before c)))
                                          (d:diff-changes d)))))
        (unless (and (equal sb (d:apply-diff sa d))
                     (= removed (- (length a) (dp-lcs a b))))
          (setf bad (list sa sb))
          (return))))
    (ok (null bad) (format nil "300 random pairs minimal and applying~@[; first bad ~S~]" bad))))

;;; #14: text apply in linear time; unified parser corners

(defun alternating (n)
  "→ (values a b): N lines, every other one changed in B."
  (values (numbered "" n)
          (with-output-to-string (s)
            (dotimes (i n) (format s (if (oddp i) "x~D~%" "~D~%") i)))))

(defun check-linear-apply (n make-case)
  "MAKE-CASE returns the input, diff and expected output. Measure only APPLY-DIFF."
  (flet ((cost (size)
           (multiple-value-bind (input diff expected) (funcall make-case size)
             (let* ((result nil)
                    (bytes (consed (setf result (d:apply-diff input diff)))))
               (ok (d:state-equal (d:diff-engine diff) expected result))
               bytes))))
    #+sbcl
    (let ((small (cost n))
          (big (cost (* 2 n))))
      (ok (< big (* 3 small))
          (format nil "2x input costs ~,1Fx in allocation" (/ big (max small 1)))))
    #-sbcl (cost (* 2 n))))

(deftest text-apply-linear
  (check-linear-apply
   8000 (lambda (lines)
          (multiple-value-bind (a b) (alternating lines)
            (values a (d:compute-diff *text* a b) b)))))

(deftest tree-apply-many-hunks
  (flet ((file (text) (tr (list (list "f" text))))
         (patch (lines)
           (with-output-to-string (out)
             (format out "--- a/f~%+++ b/f~%")
             (loop for i from 1 below lines by 2
                   for line = (1+ i)
                   do (format out "@@ -~D +~D @@~%-~D~%+x~D~%" line line i i)))))
    (check-linear-apply
     20000 (lambda (lines)
             (multiple-value-bind (a b) (alternating lines)
               (let ((diff (d:parse-diff :unified (patch lines))))
                 (ok (= (length (d:diff-changes diff)) (/ lines 2)))
                 (values (file a) diff (file b))))))))

(deftest tree-apply-restarts-between-hunks
  (flet ((files (first middle last)
           (tr (list (list "src/f" (nl first "2" middle "4" last))))))
    (let* ((diff (d:compute-diff *tree* (files "1" "3" "5") (files "a" "b" "c")))
           (other (files "1" "X" "5")))
      (multiple-value-bind (out skipped)
          (handler-bind ((d:apply-conflict #'d:skip-change))
            (d:apply-diff other diff))
        (ok (tr= (files "a" "X" "c") out))
        (ok (equal '(("src" "f" 2)) (mapcar #'d:change-path skipped))))
      (ok (tr= (files "a" "B" "c")
               (handler-bind ((d:apply-conflict (lambda (c) (use-value (nl "B") c))))
                 (d:apply-diff other diff))))
      (multiple-value-bind (out status)
          (handler-bind ((d:apply-conflict (lambda (c) (declare (ignore c)) (abort))))
            (d:apply-diff other diff))
        (ok (eq out other))
        (ok (eq status :aborted))))))

(deftest text-apply-many-lines
  (let* ((a (numbered "" 100000))
         (b (cat "first" (string #\Newline) a))
         (d (d:compute-diff *text* a b)))
    (ok (equal b (d:apply-diff a d)) "100,000 lines join without APPLY")))

(deftest text-apply-out-of-order
  (let* ((a (nl "1" "2" "3" "4" "5"))
         (b (nl "one" "2" "3" "4" "five"))
         (d (d:compute-diff *text* a b))
         (ascending (d:make-diff (reverse (d:diff-changes d)) :engine *text* :level :changes)))
    (ok (equal b (d:apply-diff a d)))
    (ok (equal b (d:apply-diff a ascending)) "hunks in ascending order apply too")))

(deftest text-apply-restarts-still-work
  (let* ((a (nl "1" "2" "3" "4" "5"))
         (b (nl "one" "2" "3" "4" "five"))
         (d (d:compute-diff *text* a b))
         (other (nl "1" "2" "3" "4" "FIVE")))
    (multiple-value-bind (out skipped)
        (handler-bind ((d:apply-conflict #'d:skip-change))
          (d:apply-diff other d))
      (ok (equal (nl "one" "2" "3" "4" "FIVE") out))
      (ok (= 1 (length skipped))))
    (ok (equal (nl "one" "2" "3" "4" "V")
               (handler-bind ((d:apply-conflict (lambda (c) (use-value (nl "V") c))))
                 (d:apply-diff other d))))
    (multiple-value-bind (out status)
        (handler-bind ((d:apply-conflict (lambda (c) (declare (ignore c)) (abort))))
          (d:apply-diff other d))
      (ok (eq other out))
      (ok (eq :aborted status)))))

(deftest unified-git-header-name-with-space-b
  (let* ((a (tr '()))
         (b (tr `(("x b/y" ,(octets 1 2 3)))))
         (text (d:render-diff (d:compute-diff *tree* a b) :unified nil))
         (back (d:parse-diff :unified text)))
    (ok (equal '(("x b" "y")) (mapcar #'d:change-path (d:diff-changes back)))
        "diff --git a/x b/y b/x b/y keeps the path")))

(deftest unified-empty-context-line
  (let ((d (d:parse-diff :unified (nl "--- a/f" "+++ b/f" "@@ -1,3 +1,3 @@" " a" "" "-b" "+c"))))
    (ok (tr= (tr `(("f" ,(nl "a" "" "c"))))
             (d:apply-diff (tr `(("f" ,(nl "a" "" "b")))) d))
        "an empty body line is an empty context line")))

(deftest unified-bare-hunk-with-sections
  (let ((c (parse-error-of
            (lambda ()
              (d:parse-diff :unified (nl "@@ -1 +1 @@" "-a" "+b" "--- a/f" "+++ b/f" "@@ -1 +1 @@" "-a" "+b"))))))
    (ok (typep c 'd:diff-parse-error) "a bare hunk in a patch with file sections")
    (ok (eql 1 (and c (d:diff-parse-error-line c))))))

;;; Reference: tests/fixtures/review/reference.tsv, from `git apply --check` (and the
;;; system patch) by tests/fixtures/make-review-fixtures.sh.

(defun review-reference ()
  "→ ((case git patch) ...) from review/reference.tsv, header skipped."
  (with-open-file (s (fixture-path "review/reference.tsv"))
    (read-line s)
    (loop for line = (read-line s nil)
          while (and line (plusp (length line)))
          collect (lines-of-tsv line))))

(defun lines-of-tsv (line)
  (loop with start = 0
        for pos = (position #\Tab line :start start)
        collect (subseq line start pos)
        while pos
        do (setf start (1+ pos))))

(defun review-verdict (name)
  "accept when the case parses and applies to the base tree, else refuse."
  (let ((base (tr `(("f" ,(nl "a" "" "b")) ("a" ,(nl "1")) ("x" ,(nl "x"))))))
    (handler-case
        (progn (d:apply-diff base (d:parse-diff :unified
                                                (read-file-string
                                                 (fixture-path (format nil "review/~A.diff" name)))))
          "accept")
      (error () "refuse"))))

(deftest review-cases-agree-with-git-apply
  (let* ((rows (review-reference))
         (agree (count-if (lambda (row) (equal (second row) (review-verdict (first row)))) rows)))
    (dolist (row rows)
      (ok (equal (second row) (review-verdict (first row)))
          (format nil "~A: git apply ~A" (first row) (second row))))
    (ok (= agree (length rows)) (format nil "~D of ~D agree with git apply" agree (length rows)))))
