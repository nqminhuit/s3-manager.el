;;; s3-manager-test.el --- Tests for s3-manager -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the transport layer.  Nothing here touches the network or reads
;; ~/.aws.
;;
;; The transport is the unit under test, so stubbing `s3-manager--aws-async'
;; would test nothing.  Instead `s3-manager-aws-program' is pointed at
;; test/fake-aws, a shell script whose stdout, stderr, exit code and delay are
;; driven by environment variables.  That exercises the real `make-process', the
;; real stderr pipe, the real completion barrier, the real coding systems and
;; the real buffer bookkeeping -- deterministically and offline.
;;
;; Tests tagged `cli' shell out to a real `aws' binary for offline argument
;; validation and are skipped when it is absent.  Run without them via:
;;
;;   emacs -Q --batch -L . -L test -l test/s3-manager-test.el \
;;         --eval '(ert-run-tests-batch-and-exit (quote (not (tag cli))))'

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 's3-manager)

(defconst s3-manager-test--dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory containing this test file.")

(defconst s3-manager-test--fake-aws
  (expand-file-name "fake-aws" s3-manager-test--dir)
  "Path to the AWS CLI test double.")

(defun s3-manager-test--fixture (name)
  "Return the contents of fixture NAME as a string."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name (concat "fixtures/" name) s3-manager-test--dir))
    (buffer-string)))

(defun s3-manager-test--json (name)
  "Return fixture NAME parsed exactly as the transport would parse it."
  (with-temp-buffer
    (insert (s3-manager-test--fixture name))
    (s3-manager--parse-json (current-buffer))))

(defun s3-manager-test--render (response &optional append)
  "Render a `list-objects-v2' RESPONSE into the current buffer.
With APPEND, add to what is already shown instead of replacing it."
  (s3-manager--render-pages
   (list (s3-manager--entries-from-listing response s3-manager--prefix))
   (alist-get 'NextContinuationToken response)
   append))

(defun s3-manager-test--flagged-keys ()
  "Return the S3 keys flagged for deletion, in listing order."
  (mapcar #'s3-manager-entry-key
          (s3-manager--entries-marked s3-manager--delete-char)))

(cl-defmacro s3-manager-test--with-scratch-directory ((var prefix) &rest body)
  "Bind VAR to a new temporary directory named from PREFIX; delete it after BODY."
  (declare (indent 1))
  `(let ((,var (file-name-as-directory (make-temp-file ,prefix t))))
     (unwind-protect (progn ,@body)
       (delete-directory ,var t))))

(defmacro s3-manager-test--with-view-root (var &rest body)
  "Run BODY with view directories created below VAR, a scratch directory.
Clean up VAR, never the parent of a path under test: that may be $HOME."
  (declare (indent 1))
  `(s3-manager-test--with-scratch-directory (,var "s3-view-root-")
     (let ((temporary-file-directory ,var)
           (s3-manager--view-pending nil))
       ,@body)))

(defun s3-manager-test--refuse-prompt (orig &rest args)
  "Signal instead of waiting for input, which batch Emacs would block on."
  (if noninteractive
      (error "Unstubbed prompt in a test: %s" (car args))
    (apply orig args)))

(dolist (prompt '(yes-or-no-p y-or-n-p read-from-minibuffer read-string
                  completing-read read-file-name read-directory-name
                  read-multiple-choice))
  (advice-add prompt :around #'s3-manager-test--refuse-prompt))

(defun s3-manager-test--argv-records (file)
  "Return the COMPLETE argument vectors the test double recorded in FILE.
One list per invocation, in order.  Commands that trigger a follow-up
call -- a delete refreshing its listing -- produce more than one.

A record counts only once its terminating blank line has landed.  The
double appends while these tests poll, so without that rule a
half-written record reads as a whole one: `s3-manager-test--wait-for-argv'
reports it as present and an assertion on its contents then fails on an
argv that was still being written.  Observed once, in a full-suite run,
on `--recursive' missing from a record that did have it a moment later."
  (with-temp-buffer
    (insert-file-contents file)
    (goto-char (point-max))
    (let ((complete (if (search-backward "\n\n" nil t)
                        (buffer-substring (point-min) (+ (point) 2))
                      "")))
      (mapcar (lambda (record) (split-string record "\n" t))
              (split-string complete "\n\n" t)))))

(defun s3-manager-test--wait-for-argv (file count)
  "Wait until FILE holds at least COUNT recorded invocations, and return them.
Waiting on `s3-manager--status' does not work for commands that start
from an idle buffer: the status is already nil, so the predicate is
satisfied before the process has run at all."
  (s3-manager-test--wait
   (lambda () (>= (length (s3-manager-test--argv-records file)) count)))
  (s3-manager-test--argv-records file))

(defun s3-manager-test--parameters (argv)
  "Return the parsed `--cli-input-json' parameters in ARGV, or nil if none.
Keys are symbols spelled as the API spells them, e.g. `Bucket'."
  (let ((json (cadr (member "--cli-input-json" argv))))
    (and json (json-parse-string json :object-type 'alist :array-type 'list))))

(defun s3-manager-test--scratch-buffers ()
  "Return the transport's scratch buffers that are currently alive."
  (seq-filter (lambda (b)
                (string-match-p "\\` \\*s3-aws.*-\\(out\\|err\\|stderr\\)\\*"
                                (buffer-name b)))
              (buffer-list)))

(defun s3-manager-test--wait (predicate &optional timeout)
  "Pump the event loop until PREDICATE holds or TIMEOUT seconds elapse."
  (let ((deadline (+ (float-time) (or timeout 10))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.01))
    (funcall predicate)))

(defun s3-manager-test--fake-operation (label)
  "Return a live process standing for a running operation labelled LABEL.
The caller deletes it."
  (let ((proc (make-process :name "s3-test-operation"
                            :command '("sleep" "30") :noquery t)))
    (process-put proc 's3-operation label)
    proc))

(cl-defmacro s3-manager-test--with-fake-aws
    ((&key stdout stderr (exit 0) delay linger argv-file
           head-stdout head-stderr head-exit)
     &rest body)
  "Run BODY with the AWS CLI replaced by the test double.
STDOUT, STDERR, EXIT, DELAY and LINGER drive the double's behaviour;
ARGV-FILE, when given, is a file the double writes its arguments to.
LINGER keeps the process alive after writing, so a test can observe
transient state that completion would otherwise clear.

HEAD-STDOUT, HEAD-STDERR and HEAD-EXIT answer a `head-object'
invocation separately.  An upload probes and then transfers, and the
probe reporting 404 while the transfer succeeds is the ordinary case;
one exit code for both cannot express it."
  (declare (indent 1))
  `(let* ((s3-manager-aws-program s3-manager-test--fake-aws)
          (s3-manager-timeout 10)
          ;; No large-transfer offer unless a test asks for one: it prompts,
          ;; and `read-multiple-choice' in batch blocks on stdin.  A test
          ;; that wants the offer binds this itself.
          (s3-manager-large-transfer-size nil)
          ;; The listing cache is global: without a fresh one per test, a
          ;; listing cached by an earlier test silently satisfies this
          ;; test's fetch and the request under test never happens.
          (s3-manager--cache (make-hash-table :test #'equal))
          (process-environment
           (append (list (concat "FAKE_AWS_STDOUT=" (or ,stdout ""))
                         (concat "FAKE_AWS_STDERR=" (or ,stderr ""))
                         (format "FAKE_AWS_EXIT=%s" ,exit)
                         (concat "FAKE_AWS_DELAY=" (or ,delay ""))
                         (concat "FAKE_AWS_LINGER=" (or ,linger ""))
                         (concat "FAKE_AWS_ARGV_FILE=" (or ,argv-file ""))
                         (concat "FAKE_AWS_HEAD_STDOUT=" (or ,head-stdout ""))
                         (concat "FAKE_AWS_HEAD_STDERR=" (or ,head-stderr ""))
                         (concat "FAKE_AWS_HEAD_EXIT="
                                 (if ,head-exit (format "%s" ,head-exit) "")))
                   process-environment)))
     ,@body))

(defmacro s3-manager-test--collect (result-var &rest body)
  "Run BODY, then wait until RESULT-VAR stops being `pending'."
  (declare (indent 1))
  `(progn ,@body
          (should (s3-manager-test--wait
                   (lambda () (not (eq ,result-var 'pending)))))))


;;;; Creating folders

(ert-deftest s3-manager-test-directory-paths ()
  (should (equal (s3-manager--directory-key "photos" "") "photos/"))
  (should (equal (s3-manager--directory-key "photos/2026/" "archive/")
                 "archive/photos/2026/"))
  (should (equal (s3-manager--directory-key "my photos/ảnh" "")
                 "my photos/ảnh/"))
  (dolist (name '("" " " "/" "/photos" "a//b" "a//" "." ".." "a/../b" "a/./b"))
    (should-error (s3-manager--directory-key name "") :type 'user-error))
  (should (eq (keymap-lookup s3-manager-mode-map "M-+")
              #'s3-manager-create-directory)))

(ert-deftest s3-manager-test-create-directory-needs-a-bucket ()
  (with-temp-buffer
    (s3-manager-mode)
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _) (ert-fail "Must refuse before prompting"))))
      (should-error (s3-manager-create-directory) :type 'user-error))))

(ert-deftest s3-manager-test-create-directory-writes-marker-after-navigation ()
  "Exercise the real transport, preserving the destination across navigation."
  (let ((argv-file (make-temp-file "s3-folder")) refreshed)
    (unwind-protect
        (s3-manager-test--with-fake-aws
            (:stdout "{}" :argv-file argv-file :head-exit 254
             :head-stderr "An error occurred (404) when calling the HeadObject operation")
          (with-temp-buffer
            (s3-manager-mode)
            (setq s3-manager--profile "p" s3-manager--bucket "bk"
                  s3-manager--prefix "archive/")
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "my photos/2026"))
                      ((symbol-function 's3-manager--after-create-directory)
                       (lambda (&rest args) (setq refreshed args))))
              (s3-manager-create-directory)
              (setq s3-manager--bucket "elsewhere" s3-manager--prefix "other/")
              (should (s3-manager-test--wait (lambda () refreshed)))
              (should (equal refreshed '("p" "bk" "archive/my photos/2026/")))
              (let ((records (s3-manager-test--argv-records argv-file)))
                (should (= 2 (length records)))
                (let ((argv (cadr records)))
                  (should (equal (seq-take (member "s3api" argv) 2)
                                 '("s3api" "put-object")))
                  (should (equal (s3-manager-test--parameters argv)
                                 '((Bucket . "bk")
                                   (Key . "archive/my photos/2026/"))))
                  (should (equal (last argv 2) '("--output" "json"))))))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-create-directory-preserves-existing-marker ()
  (let ((argv-file (make-temp-file "s3-folder")) refreshed)
    (unwind-protect
        (s3-manager-test--with-fake-aws
            (:argv-file argv-file :head-exit 0
             :head-stdout "{\"ContentLength\":123}")
          (with-temp-buffer
            (s3-manager-mode)
            (setq s3-manager--profile "p" s3-manager--bucket "bk"
                  s3-manager--prefix "")
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "photos"))
                      ((symbol-function 's3-manager--after-create-directory)
                       (lambda (&rest _) (setq refreshed t))))
              (s3-manager-create-directory)
              (should (s3-manager-test--wait (lambda () refreshed)))
              (should (= 1 (length (s3-manager-test--argv-records argv-file)))))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-create-directory-aborts-on-unknown-existence ()
  (let ((argv-file (make-temp-file "s3-folder")) reported aborted)
    (unwind-protect
        (s3-manager-test--with-fake-aws
            (:argv-file argv-file :head-exit 254 :head-stderr "AccessDenied")
          (with-temp-buffer
            (s3-manager-mode)
            (setq s3-manager--profile "p" s3-manager--bucket "bk"
                  s3-manager--prefix "")
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "photos"))
                      ((symbol-function 's3-manager--report-error)
                       (lambda (&rest args) (setq reported args)))
                      ((symbol-function 'message)
                       (lambda (fmt &rest _)
                         (when (string-match-p "creation aborted" fmt)
                           (setq aborted t)))))
              (s3-manager-create-directory)
              (should (s3-manager-test--wait (lambda () aborted)))
              (should reported)
              (should (= 1 (length (s3-manager-test--argv-records argv-file)))))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-create-directory-refreshes-ancestors ()
  (let ((s3-manager--cache (make-hash-table :test #'equal)) refreshed)
    (dolist (prefix '("" "a/" "a/b/" "unrelated/"))
      (s3-manager--cache-put (s3-manager--cache-key-for "p" "bk" prefix)
                             nil nil nil))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "bk"
            s3-manager--prefix "a/")
      (cl-letf (((symbol-function 's3-manager--reload)
                 (lambda (_append key) (push key refreshed))))
        (s3-manager--after-create-directory "p" "bk" "a/b/c/"))
      (should (equal refreshed '("a/b/"))))
    (dolist (prefix '("" "a/" "a/b/"))
      (should-not (s3-manager--cache-get (s3-manager--cache-key-for "p" "bk" prefix))))
    (should (s3-manager--cache-get (s3-manager--cache-key-for "p" "bk" "unrelated/")))))

(ert-deftest s3-manager-test-create-directory-reports-write-failure ()
  (let (reported)
    (s3-manager-test--with-fake-aws
        (:exit 254 :stderr "AccessDenied on PutObject" :head-exit 254
         :head-stderr "An error occurred (404) when calling the HeadObject operation")
      (with-temp-buffer
        (s3-manager-mode)
        (setq s3-manager--profile "p" s3-manager--bucket "bk"
              s3-manager--prefix "")
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "photos"))
                  ((symbol-function 's3-manager--report-error)
                   (lambda (err &rest _) (setq reported err)))
                  ((symbol-function 's3-manager--after-create-directory)
                   (lambda (&rest _) (ert-fail "Failed creation must not refresh"))))
          (s3-manager-create-directory)
          (should (s3-manager-test--wait (lambda () reported)))
          (should (eq (car reported) 's3-manager-cli-error))
          (should (string-match-p "AccessDenied on PutObject" (nth 3 reported))))))))

;;;; Argument construction

(ert-deftest s3-manager-test-base-args-minimal ()
  "A profile with no endpoint override yields profile plus the two guards."
  (let ((s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (should (equal (s3-manager--base-args "production")
                   '("--profile" "production"
                     "--no-cli-pager" "--no-cli-auto-prompt")))))

(ert-deftest s3-manager-test-base-args-without-profile ()
  "A nil profile omits --profile but keeps the guards."
  (let ((s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (should (equal (s3-manager--base-args nil)
                   '("--no-cli-pager" "--no-cli-auto-prompt")))))

(ert-deftest s3-manager-test-full-argv-is-self-contained ()
  "What is shown to the user must be what runs, flags and program included."
  (let ((s3-manager-endpoint-url "https://minio.example.com")
        (s3-manager-endpoint-alist nil)
        (s3-manager-aws-program "aws"))
    (should (equal (s3-manager--full-argv "minio" '("s3" "cp" "a" "b"))
                   '("aws" "--profile" "minio"
                     "--endpoint-url" "https://minio.example.com"
                     "--no-cli-pager" "--no-cli-auto-prompt"
                     "s3" "cp" "a" "b")))))

(ert-deftest s3-manager-test-full-argv-is-what-aws-async-runs ()
  "The extraction is only worth anything if the transport uses it too."
  (let ((argv-file (make-temp-file "s3-fullargv")))
    (unwind-protect
        (let ((s3-manager-endpoint-url nil)
              (s3-manager-endpoint-alist nil))
          (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
            (s3-manager--aws-async '("s3api" "list-buckets")
                                   :profile "production" :parse nil)
            (s3-manager-test--wait-for-argv argv-file 1))
          ;; The double records argv without its own program name, so compare
          ;; against the tail of what `--full-argv' would have produced.
          (should (equal (car (s3-manager-test--argv-records argv-file))
                         (cdr (s3-manager--full-argv
                               "production" '("s3api" "list-buckets"))))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-command-string-is-pasteable ()
  "A rendered command must parse back to the argv it came from.

The property, not the escaping style: `shell-quote-argument' may use
backslashes or quotes depending on the platform, and either is correct
so long as a shell recovers the arguments."
  (dolist (argv (list (list "aws" "s3" "cp" "s3://b/k" "/tmp/out")
                      (list "aws" "s3" "cp" "s3://b/has space.txt" "/tmp/o (1)")
                      (list "aws" "s3" "cp" "s3://b/it's" "/tmp/out" "--recursive")))
    (should (equal argv
                   (split-string-shell-command
                    (s3-manager--command-string argv)))))
  ;; An argument needing nothing is left bare, so the usual command reads
  ;; the way the user would have typed it.
  (should (equal (s3-manager--command-string (list "aws" "s3" "ls" "s3://b/p/"))
                 "aws s3 ls s3://b/p/")))

(ert-deftest s3-manager-test-command-string-survives-a-real-shell ()
  "The only parser whose opinion counts is the one the user pastes into.

`split-string-shell-command' is not a shell -- it mis-parses an escaped
semicolon, which sh, bash and zsh all handle correctly.  An S3 key may
contain any of these bytes, and a command a shell would re-split is how
the wrong object gets fetched, or a second command gets run."
  (skip-unless (executable-find "sh"))
  (dolist (key (list "s3://b/k"
                     "s3://b/has space.txt"
                     "s3://b/semi;colon&"
                     "s3://b/pipe|and>redirect"
                     "s3://b/dollar$HOME"
                     "s3://b/star*glob?"
                     "s3://b/it's"))
    ;; `printf' echoes the argument back, so the shell's own parse is what
    ;; the assertion sees.
    (let* ((rendered (s3-manager--command-string (list "printf" "[%s]" key)))
           (output (with-output-to-string
                     (with-current-buffer standard-output
                       (call-process "sh" nil t nil "-c" rendered)))))
      (should (equal output (format "[%s]" key))))))

(ert-deftest s3-manager-test-base-args-scalar-endpoint ()
  (let ((s3-manager-endpoint-url "https://minio.example.com")
        (s3-manager-endpoint-alist nil))
    (should (equal (s3-manager--base-args "minio")
                   '("--profile" "minio"
                     "--endpoint-url" "https://minio.example.com"
                     "--no-cli-pager" "--no-cli-auto-prompt")))))

(ert-deftest s3-manager-test-endpoint-alist-beats-scalar ()
  "The per-profile alist wins; other profiles fall back to the scalar."
  (let ((s3-manager-endpoint-url "https://fallback.example.com")
        (s3-manager-endpoint-alist '(("minio" . "https://minio.example.com"))))
    (should (equal (s3-manager--endpoint-for "minio")
                   "https://minio.example.com"))
    (should (equal (s3-manager--endpoint-for "production")
                   "https://fallback.example.com"))))

(ert-deftest s3-manager-test-endpoint-defaults-to-nil ()
  "With nothing configured the CLI resolves the endpoint itself."
  (let ((s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (should (null (s3-manager--endpoint-for "production")))))

(ert-deftest s3-manager-test-argv-reaches-the-subprocess ()
  "Arguments arrive at the process verbatim, including awkward ones."
  (let ((argv-file (make-temp-file "s3-manager-argv"))
        (result 'pending))
    (unwind-protect
        (progn
          (s3-manager-test--with-fake-aws (:stdout "{}" :argv-file argv-file)
            (s3-manager-test--collect result
              (s3-manager--aws-async
               '("s3api" "list-objects-v2" "--bucket" "b"
                 "--prefix" "a dir/with \"quotes\"")
               :profile "production"
               :on-success (lambda (p) (setq result (list :ok p)))
               :on-error (lambda (e) (setq result (list :err e))))))
          (should (eq (car result) :ok))
          (should (equal (with-temp-buffer
                           (insert-file-contents argv-file)
                           (split-string (buffer-string) "\n" t))
                         '("--profile" "production"
                           "--no-cli-pager" "--no-cli-auto-prompt"
                           "s3api" "list-objects-v2" "--bucket" "b"
                           "--prefix" "a dir/with \"quotes\""))))
      (delete-file argv-file))))


;;;; JSON parsing

(ert-deftest s3-manager-test-parse-empty-stdout-is-not-an-error ()
  "A prefix matching nothing produces no output; that is zero results."
  (dolist (text '("" "   " "\n\n" " \t\r\n "))
    (with-temp-buffer
      (insert text)
      (should (null (s3-manager--parse-json (current-buffer)))))))

(ert-deftest s3-manager-test-parse-shapes ()
  "Objects become symbol-keyed alists; arrays become lists."
  (with-temp-buffer
    (insert "{\"Buckets\":[{\"Name\":\"media\"},{\"Name\":\"backups\"}]}")
    (let ((parsed (s3-manager--parse-json (current-buffer))))
      (should (equal (mapcar (lambda (b) (alist-get 'Name b))
                             (alist-get 'Buckets parsed))
                     '("media" "backups"))))))

(ert-deftest s3-manager-test-parse-null-and-false-collapse-to-nil ()
  "Absent, null and false are indistinguishable, which is what callers want."
  (with-temp-buffer
    (insert "{\"IsTruncated\":false,\"Prefix\":null}")
    (let ((parsed (s3-manager--parse-json (current-buffer))))
      (should (null (alist-get 'IsTruncated parsed)))
      (should (null (alist-get 'Prefix parsed)))
      (should (null (alist-get 'Contents parsed))))))

(ert-deftest s3-manager-test-parse-tolerates-trailing-whitespace ()
  (with-temp-buffer
    (insert "{\"a\":1}\n\n")
    (should (equal (alist-get 'a (s3-manager--parse-json (current-buffer))) 1))))

(ert-deftest s3-manager-test-parse-recorded-list-buckets ()
  "Parse a recorded `s3api list-buckets' response.
Guards the shape the next increment will consume: `Buckets' is a list of
alists, `Owner' is present and ignorable, and a JSON null field reads as
nil rather than as a sentinel."
  (with-temp-buffer
    (insert (s3-manager-test--fixture "list-buckets.json"))
    (let ((parsed (s3-manager--parse-json (current-buffer))))
      (should (equal (mapcar (lambda (b) (alist-get 'Name b))
                             (alist-get 'Buckets parsed))
                     '("media" "backups")))
      (should (equal (alist-get 'CreationDate
                                (car (alist-get 'Buckets parsed)))
                     "2026-08-01T10:22:31+00:00"))
      (should (null (alist-get 'Prefix parsed))))))

(ert-deftest s3-manager-test-parse-utf8-keys ()
  "S3 keys may be any UTF-8; the coding system must not mangle them."
  (with-temp-buffer
    (insert "{\"Key\":\"café/日本.txt\"}")
    (should (equal (alist-get 'Key (s3-manager--parse-json (current-buffer)))
                   "café/日本.txt"))))


;;;; Redaction

(ert-deftest s3-manager-test-redact-url-userinfo ()
  (let ((masked (s3-manager--redact
                 "Could not connect to https://key:hunter2@minio.example.com/b")))
    (should-not (string-match-p "hunter2" masked))
    (should (string-match-p "minio\\.example\\.com" masked))))

(ert-deftest s3-manager-test-redact-access-key-ids ()
  (dolist (key '("AKIAIOSFODNN7EXAMPLE" "ASIAIOSFODNN7EXAMPLE"))
    (let ((masked (s3-manager--redact (concat "User " key " denied"))))
      (should-not (string-match-p "IOSFODNN7EXAMPLE" masked))
      (should (string-match-p "\\*\\*\\*" masked)))))

(ert-deftest s3-manager-test-redact-signature-params ()
  (let ((masked (s3-manager--redact
                 "X-Amz-Signature=deadbeef1234 X-Amz-Security-Token=abc.def")))
    (should-not (string-match-p "deadbeef1234" masked))
    (should-not (string-match-p "abc\\.def" masked))))

(ert-deftest s3-manager-test-redact-credential-scope ()
  (let ((masked (s3-manager--redact
                 (concat "GET /b?X-Amz-Credential=ZZKEY%2F20261223%2Fus-east-1"
                         "&X-Amz-Date=20261223T000000Z failed"))))
    (should-not (string-match-p "ZZKEY" masked))
    (should-not (string-match-p "us-east-1" masked))
    (should (string-match-p "GET /b\\?X-Amz-Credential=\\*\\*\\*&X-Amz-Date="
                            masked))
    (should (string-match-p " failed\\'" masked))))

(ert-deftest s3-manager-test-redact-secret-access-key ()
  (dolist (line '("aws_secret_access_key = wJalrXUtnFEMIK7MDENG"
                  "secret_access_key: wJalrXUtnFEMIK7MDENG"))
    (let ((masked (s3-manager--redact (concat line " in use"))))
      (should-not (string-match-p "wJalrXUtnFEMIK7MDENG" masked))
      (should (string-match-p " in use\\'" masked))
      (should (string-match-p "secret_access_key[[:space:]]*[=:][[:space:]]*\\*\\*\\*"
                              masked)))))

(ert-deftest s3-manager-test-redact-session-token-variable ()
  (let ((masked (s3-manager--redact
                 "export AWS_SESSION_TOKEN=FQoGZXIvYXdzEXAMPLE then retry")))
    (should-not (string-match-p "FQoGZXIvYXdzEXAMPLE" masked))
    (should (equal "export AWS_SESSION_TOKEN=*** then retry" masked))))

(ert-deftest s3-manager-test-redact-handles-nil ()
  (should (null (s3-manager--redact nil))))


;;;; Error classification and reporting

(ert-deftest s3-manager-test-exit-code-gloss ()
  (should (string-match-p "service" (s3-manager--exit-code-gloss 254)))
  (should (string-match-p "aws s3" (s3-manager--exit-code-gloss 1)))
  (should (string-match-p "aws s3" (s3-manager--exit-code-gloss 2)))
  (should (string-match-p "s3-manager bug" (s3-manager--exit-code-gloss 252)))
  (should (equal "" (s3-manager--exit-code-gloss 0))))

(ert-deftest s3-manager-test-exit-252-is-not-always-our-bug ()
  "The CLI refusing a self-move exits 252 too.  Measured, verbatim stderr."
  (let ((refusal "\nCannot mv a file onto itself: s3://b/a.png - s3://b/a.png"))
    (should (string-match-p "refused" (s3-manager--exit-code-gloss 252 refusal)))
    (should-not (string-match-p "s3-manager bug"
                                (s3-manager--exit-code-gloss 252 refusal))))
  ;; A 252 we do not recognise still points at this package, which builds the
  ;; argv the CLI rejected.
  (should (string-match-p "s3-manager bug"
                          (s3-manager--exit-code-gloss 252 "Unknown options: --nope"))))

(ert-deftest s3-manager-test-error-report-glosses-the-mv-refusal ()
  "The report buffer must not contradict the stderr printed above it."
  (s3-manager-test--with-fresh-error-buffer
    (s3-manager--record-error
     (list 's3-manager-cli-error "aws s3 mv ..." 252
           "\nCannot mv a file onto itself: s3://b/a.png - s3://b/a.png")
     "s3 mv")
    (let ((text (s3-manager-test--error-text)))
      (should (string-match-p "refused" text))
      (should-not (string-match-p "s3-manager bug" text)))))

(ert-deftest s3-manager-test-redacted-stderr-reaches-the-error-report ()
  "The stderr the transport hands on is masked, and so is the saved report."
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws
        (:stderr "AWS_SESSION_TOKEN=FQoGZXIvYXdzEXAMPLE\\nnope\\n" :exit 255)
      (s3-manager-test--collect result
        (s3-manager--aws-async '("s3api" "list-buckets")
                               :on-success (lambda (p) (setq result (list :ok p)))
                               :on-error (lambda (e) (setq result (list :err e))))))
    (let ((err (cadr result)))
      (should-not (string-match-p "FQoGZXIvYXdzEXAMPLE" (nth 3 err)))
      (s3-manager-test--with-fresh-error-buffer
        (s3-manager--record-error err "list buckets")
        (let ((text (s3-manager-test--error-text)))
          (should-not (string-match-p "FQoGZXIvYXdzEXAMPLE" text))
          (should (string-match-p "AWS_SESSION_TOKEN=\\*\\*\\*" text))
          (should (string-match-p "nope" text)))))))

(ert-deftest s3-manager-test-summarize-s3api-error ()
  "The useful line names the service error code and the operation."
  (should (equal
           (s3-manager--summarize-error
            (list 's3-manager-cli-error "aws s3api list-buckets" 254
                  (concat "\nAn error occurred (AccessDenied) when calling "
                          "the ListBuckets operation: User is not authorized")))
           "AccessDenied on ListBuckets")))

(ert-deftest s3-manager-test-summarize-operation-with-digits ()
  "Operation names contain digits; ListObjectsV2 must still be extracted.
Regression: an earlier pattern matched the operation as [A-Za-z]+ and
silently fell through to the generic first-line fallback for every
listing failure."
  (should (equal
           (s3-manager--summarize-error
            (list 's3-manager-cli-error "aws s3api list-objects-v2" 254
                  (concat "\nAn error occurred (NoSuchBucket) when calling "
                          "the ListObjectsV2 operation: The specified bucket "
                          "does not exist")))
           "NoSuchBucket on ListObjectsV2")))

(ert-deftest s3-manager-test-summarize-transfer-error ()
  (should (equal
           (s3-manager--summarize-error
            (list 's3-manager-cli-error "aws s3 cp" 1
                  "fatal error: An error occurred (404) calling HeadObject"))
           "An error occurred (404) calling HeadObject")))

(ert-deftest s3-manager-test-summarize-falls-back-to-first-line ()
  (should (equal (s3-manager--summarize-error
                  (list 's3-manager-cli-error "aws s3api list-buckets" 255
                        "\nUnable to locate credentials\n"))
                 "Unable to locate credentials")))

(ert-deftest s3-manager-test-error-buffer-is-populated ()
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
  (s3-manager--report-error
   (list 's3-manager-cli-error
         "aws --profile production s3api list-buckets" 254
         "An error occurred (AccessDenied) when calling the ListBuckets operation")
   "list-buckets")
  (with-current-buffer "*S3 Manager Error*"
    (let ((text (buffer-string)))
      (should (string-match-p "exit code : 254" text))
      (should (string-match-p "service returned an error" text))
      (should (string-match-p "AccessDenied" text))
      (should (string-match-p "list-buckets" text))))
  (kill-buffer "*S3 Manager Error*"))


(defmacro s3-manager-test--with-fresh-error-buffer (&rest body)
  "Run BODY with no accumulated error reports, and clean up afterwards."
  (declare (indent 0))
  `(progn
     (when (get-buffer s3-manager--error-buffer)
       (kill-buffer s3-manager--error-buffer))
     (unwind-protect (progn ,@body)
       (when (get-buffer s3-manager--error-buffer)
         (kill-buffer s3-manager--error-buffer)))))

(defun s3-manager-test--error-text ()
  "Return the accumulated error report text, or nil if there is none."
  (when-let* ((buffer (get-buffer s3-manager--error-buffer)))
    (with-current-buffer buffer (buffer-string))))

(ert-deftest s3-manager-test-error-report-keeps-stderr-verbatim ()
  "Every line of the CLI's stderr must survive, not just the summarised one.
Summarising is a guess at which line mattered; the report is where the
service's own words have to be recoverable in full."
  (s3-manager-test--with-fresh-error-buffer
    (s3-manager--report-error
     (list 's3-manager-cli-error "aws s3 cp x s3://b/k" 1
           (concat "upload failed: ./x to s3://b/k\n"
                   "An error occurred (SlowDown) when calling the PutObject"
                   " operation: Please reduce your request rate\n"
                   "completed 3 of 4 parts"))
     "s3 cp")
    (let ((text (s3-manager-test--error-text)))
      (should (string-match-p "upload failed: ./x to s3://b/k" text))
      (should (string-match-p "Please reduce your request rate" text))
      ;; The line the summariser ignored is retained too.
      (should (string-match-p "completed 3 of 4 parts" text))
      (should (string-match-p "one or more transfers failed" text)))))

(ert-deftest s3-manager-test-error-summary-names-the-report-buffer ()
  "The echo line is transient, so it must say where the detail lives."
  (s3-manager-test--with-fresh-error-buffer
    (let ((echoed nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (setq echoed (apply #'format format args))))
                ((symbol-function 'display-buffer) #'ignore))
        (s3-manager--report-error
         (list 's3-manager-cli-error "aws s3api head-object" 254
               "An error occurred (403) when calling the HeadObject operation")
         "head-object"))
      (should (string-match-p "403 on HeadObject" echoed))
      (should (string-match-p (regexp-quote s3-manager--error-buffer) echoed)))))

(ert-deftest s3-manager-test-errors-are-displayed-when-configured ()
  "`s3-manager-display-errors' decides display, never recording.
An error that is recorded but never shown is indistinguishable from one
that never happened, which is why the default is to show it."
  (s3-manager-test--with-fresh-error-buffer
    (let ((shown nil)
          (err (list 's3-manager-cli-error "aws s3api list-buckets" 255
                     "Unable to locate credentials")))
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (push buffer shown)))
                ((symbol-function 'message) #'ignore))
        (let ((s3-manager-display-errors t))
          (s3-manager--report-error err "list-buckets"))
        (should (= 1 (length shown)))
        (let ((s3-manager-display-errors nil))
          (s3-manager--report-error err "list-buckets"))
        ;; Still one: the second call recorded without displaying.
        (should (= 1 (length shown))))
      ;; Both calls are in the report regardless of whether they were shown.
      (let ((text (s3-manager-test--error-text))
            (headers 0)
            (start 0))
        (while (string-match "^=== " text start)
          (setq headers (1+ headers)
                start (match-end 0)))
        (should (= 2 headers))))))

(ert-deftest s3-manager-test-version-probe-failure-is-recorded ()
  "A failed version probe must leave a trace instead of being dropped.
It was `:on-error #'ignore', so there was no way to discover why the
too-old-CLI warning never appeared.  It still must not interrupt: the
user did not ask for this call."
  (s3-manager-test--with-fresh-error-buffer
    (let ((echoed nil))
      (s3-manager-test--with-fake-aws (:stderr "boom" :exit 255)
        (let ((s3-manager--cli-version nil))
          (cl-letf (((symbol-function 'message)
                     (lambda (format &rest args)
                       (push (apply #'format format args) echoed))))
            (s3-manager--check-version)
            (should (s3-manager-test--wait
                     (lambda () (s3-manager-test--error-text)) 5)))))
      (should (string-match-p "boom" (s3-manager-test--error-text)))
      (should (string-match-p "aws --version" (s3-manager-test--error-text)))
      ;; Recorded, not reported: nothing was echoed about it.
      (should-not (seq-find (lambda (m) (string-match-p "boom" m)) echoed)))))

(ert-deftest s3-manager-test-directory-cleanup-failure-is-reported ()
  "A temp directory that cannot be removed must say so.
Silence would leave downloaded object bytes on disk while the package
behaved as though it had cleaned up."
  (s3-manager-test--with-fresh-error-buffer
    (cl-letf (((symbol-function 'delete-directory)
               (lambda (&rest _) (error "Permission denied")))
              ((symbol-function 'message) #'ignore))
      (s3-manager--discard-directory "/tmp/s3-manager-nonexistent-xyz"))
    (let ((text (s3-manager-test--error-text)))
      (should (string-match-p "Permission denied" text))
      (should (string-match-p "s3-manager-nonexistent-xyz" text))
      (should (string-match-p "view cleanup" text)))))

(ert-deftest s3-manager-test-view-discard-forgets-even-when-deletion-fails ()
  "The pending set must not grow when cleanup fails, or `kill-emacs-hook'
retries a directory forever."
  (s3-manager-test--with-fresh-error-buffer
    (let ((s3-manager--view-pending (list "/tmp/s3-manager-nonexistent-xyz")))
      (cl-letf (((symbol-function 'delete-directory)
                 (lambda (&rest _) (error "Permission denied")))
                ((symbol-function 'message) #'ignore))
        (s3-manager--view-discard "/tmp/s3-manager-nonexistent-xyz"))
      (should (null s3-manager--view-pending)))))

(ert-deftest s3-manager-test-interruption-is-announced ()
  "Exit 130 was an empty `cond' branch, so an interruption vanished.
It cannot be our own cancel -- that detaches the sentinels before
killing -- so it is a real interruption from outside and must be said
out loud.  It is still not a failure report: nothing went wrong."
  (s3-manager-test--with-fresh-error-buffer
    (let ((echoed nil)
          (called nil))
      (s3-manager-test--with-fake-aws (:exit 130)
        (cl-letf (((symbol-function 'message)
                   (lambda (format &rest args)
                     (push (apply #'format format args) echoed))))
          (s3-manager--aws-async '("s3api" "list-buckets")
                                 :on-success (lambda (_) (setq called 'success))
                                 :on-error (lambda (_) (setq called 'error)))
          (should (s3-manager-test--wait
                   (lambda () (seq-find (lambda (m)
                                          (string-match-p "interrupted" m))
                                        echoed))
                   5))))
      ;; Announced, and delivered to the failure path so the caller can
      ;; release whatever it set up.  Nothing is written to the report: the
      ;; caller's own handler decides, and this one does not.
      (should (eq called 'error))
      (should (null (s3-manager-test--error-text))))))

(ert-deftest s3-manager-test-callback-failure-survives-in-the-report ()
  "A signalling callback is a bug in this package, and must be recoverable.
It was only `message'd, so it was gone by the next keystroke."
  (s3-manager-test--with-fresh-error-buffer
    (cl-letf (((symbol-function 'message) #'ignore))
      (s3-manager--safe-funcall
       (lambda (_) (error "Deliberate callback bug")) nil "on-success"))
    (let ((text (s3-manager-test--error-text)))
      (should (string-match-p "Deliberate callback bug" text))
      (should (string-match-p "on-success callback" text)))))

(ert-deftest s3-manager-test-show-errors-without-any ()
  "`s3-manager-show-errors' must not create an empty report buffer."
  (s3-manager-test--with-fresh-error-buffer
    (let ((shown nil))
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (buffer &rest _) (push buffer shown)))
                ((symbol-function 'message) #'ignore))
        (s3-manager-show-errors)
        (should (null shown))
        (should (null (get-buffer s3-manager--error-buffer)))))))

(ert-deftest s3-manager-test-show-errors-key-is-bound ()
  (should (eq (keymap-lookup s3-manager-mode-map "!") #'s3-manager-show-errors)))

(ert-deftest s3-manager-test-error-window-follows-the-newest-report ()
  "A window showing the error buffer moves to the newest report, selecting nothing."
  (s3-manager-test--with-fresh-error-buffer
    (save-window-excursion
      (let* ((selected (selected-window))
             (window (split-window selected))
             (err (list 's3-manager-cli-error "aws s3api list-buckets" 255
                        "Unable to locate credentials"))
             (newest nil))
        (cl-letf (((symbol-function 'message) #'ignore))
          (let ((s3-manager-display-errors nil))
            (s3-manager--report-error err "first")
            (set-window-buffer window (get-buffer s3-manager--error-buffer))
            (s3-manager--report-error err "second")))
        (with-current-buffer s3-manager--error-buffer
          (save-excursion
            (goto-char (point-min))
            (re-search-forward "^=== " nil)
            (re-search-forward "^=== " nil)
            (setq newest (match-beginning 0))))
        (should (eq (selected-window) selected))
        (should (= (window-point window) newest))
        (set-window-point window (point-min))
        (cl-letf (((symbol-function 'message) #'ignore))
          (s3-manager-show-errors))
        (should (eq (selected-window) selected))
        (should (= (window-point window) newest))))))


;;;; Transport: success paths

(ert-deftest s3-manager-test-transport-success ()
  (let ((before (length (s3-manager-test--scratch-buffers)))
        (result 'pending))
    (s3-manager-test--with-fake-aws (:stdout "{\"Buckets\":[{\"Name\":\"media\"}]}")
      (s3-manager-test--collect result
        (s3-manager--aws-async
         '("s3api" "list-buckets")
         :on-success (lambda (p) (setq result (list :ok p)))
         :on-error (lambda (e) (setq result (list :err e))))))
    (should (eq (car result) :ok))
    (should (equal (alist-get 'Name (car (alist-get 'Buckets (cadr result))))
                   "media"))
    (should (= before (length (s3-manager-test--scratch-buffers))))))

(ert-deftest s3-manager-test-transport-empty-stdout-succeeds ()
  "Exit 0 with no output is a successful empty result, not a parse error."
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws (:stdout "")
      (s3-manager-test--collect result
        (s3-manager--aws-async
         '("s3api" "list-objects-v2" "--bucket" "b")
         :on-success (lambda (p) (setq result (list :ok p)))
         :on-error (lambda (e) (setq result (list :err e))))))
    (should (equal result '(:ok nil)))))

(ert-deftest s3-manager-test-transport-raw-parse ()
  "PARSE nil hands back the untouched stdout string."
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws (:stdout "default\\nproduction\\n")
      (s3-manager-test--collect result
        (s3-manager--aws-async
         '("configure" "list-profiles")
         :parse nil
         :on-success (lambda (p) (setq result (list :ok p)))
         :on-error (lambda (e) (setq result (list :err e))))))
    (should (equal result '(:ok "default\nproduction\n")))))


;;;; Transport: the stderr traps

(ert-deftest s3-manager-test-transport-stderr-has-no-emacs-noise ()
  "Emacs must not inject its own status line into the captured stderr.
Passing a buffer to :stderr, or a pipe process without an explicit
sentinel, appends \"Process NAME stderr finished\" to the text this
package reports to the user verbatim."
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws
        (:stderr "An error occurred (AccessDenied)\\n" :exit 254)
      (s3-manager-test--collect result
        (s3-manager--aws-async
         '("s3api" "list-buckets")
         :on-success (lambda (p) (setq result (list :ok p)))
         :on-error (lambda (e) (setq result (list :err e))))))
    (should (eq (car result) :err))
    (let ((stderr (nth 3 (cadr result))))
      (should (string-match-p "AccessDenied" stderr))
      (should-not (string-match-p "Process" stderr))
      (should-not (string-match-p "finished" stderr)))))

(ert-deftest s3-manager-test-transport-late-stderr-is-captured ()
  "The completion barrier: stderr written after stdout closes still arrives.
The two sentinels fire in an order that varies between runs, so
dispatching from the main sentinel alone loses stderr intermittently."
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws
        (:stdout "" :stderr "late-diagnostic\\n" :exit 254 :delay "0.2")
      (s3-manager-test--collect result
        (s3-manager--aws-async
         '("s3api" "list-buckets")
         :on-success (lambda (p) (setq result (list :ok p)))
         :on-error (lambda (e) (setq result (list :err e))))))
    (should (eq (car result) :err))
    (should (string-match-p "late-diagnostic" (nth 3 (cadr result))))))

(ert-deftest s3-manager-test-transport-preserves-carriage-returns ()
  "Progress output is CR-delimited; the coding system must not rewrite it.
`utf-8' and `undecided' detect a CR-only stream as Mac line endings and
convert every \\r to \\n, which destroys progress parsing."
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws
        (:stderr "Completed 1 of 2\\rCompleted 2 of 2\\r" :exit 254)
      (s3-manager-test--collect result
        (s3-manager--aws-async
         '("s3" "cp" "s3://b/k" "/tmp/k")
         :on-success (lambda (p) (setq result (list :ok p)))
         :on-error (lambda (e) (setq result (list :err e))))))
    (should (eq (car result) :err))
    (let ((stderr (nth 3 (cadr result))))
      (should (= 2 (cl-count ?\r stderr)))
      (should (= 0 (cl-count ?\n stderr))))))

(ert-deftest s3-manager-test-transport-progress-callback ()
  "Progress segments are delivered individually, latest last."
  (let ((segments nil)
        (result 'pending))
    (s3-manager-test--with-fake-aws
        (:stdout "Completed 1 of 2\\rCompleted 2 of 2\\rdownload: done\\n")
      (s3-manager-test--collect result
        (s3-manager--aws-async
         '("s3" "cp" "s3://b/k" "/tmp/k")
         :parse nil
         :on-progress (lambda (segment) (push segment segments))
         :on-success (lambda (p) (setq result (list :ok p)))
         :on-error (lambda (e) (setq result (list :err e))))))
    (should (eq (car result) :ok))
    ;; One report per chunk, carrying the most recent segment: earlier
    ;; progress lines in the same chunk have already been superseded.
    (should (equal segments '("download: done")))))

(ert-deftest s3-manager-test-transport-progress-final-partial-segment ()
  "A trailing segment with no delimiter must still be reported.
Progress lines overwrite one another, so holding a partial line back
means losing the last one the CLI ever emits."
  (let ((segments nil) (result 'pending))
    (s3-manager-test--with-fake-aws (:stdout "Completed 2 of 2")
      (s3-manager-test--collect result
        (s3-manager--aws-async '("s3" "cp" "s3://b/k" "/tmp/k")
                               :parse nil
                               :on-progress (lambda (x) (push x segments))
                               :on-success (lambda (p) (setq result (list :ok p)))
                               :on-error (lambda (e) (setq result (list :err e))))))
    (should (member "Completed 2 of 2" segments))))

(ert-deftest s3-manager-test-progress-joins-a-line-split-across-chunks ()
  "A progress line cut mid-text is reported whole once its rest arrives."
  (with-temp-buffer
    (let* ((reported nil)
           (filter (s3-manager--make-progress-filter
                    (lambda (segment) (push segment reported))
                    (current-buffer) 0)))
      (funcall filter nil "Completed 1 of 2\rComp")
      (funcall filter nil "leted 2 of 2\r")
      (funcall filter nil "\ndownload: done\n")
      ;; Each chunk reports its last segment, so the cut one shows up twice.
      (should (equal (nreverse reported)
                     '("Comp" "Completed 2 of 2" "download: done"))))))

(ert-deftest s3-manager-test-progress-chunk-may-start-at-a-delimiter ()
  "A carriage return at the start of a chunk ends the line carried into it."
  (with-temp-buffer
    (let* ((reported nil)
           (filter (s3-manager--make-progress-filter
                    (lambda (segment) (push segment reported))
                    (current-buffer) 0)))
      (funcall filter nil "Completed 1 of 2")
      (funcall filter nil "\rCompleted 2 of 2\r")
      (should (equal (nreverse reported)
                     '("Completed 1 of 2" "Completed 2 of 2"))))))

(ert-deftest s3-manager-test-progress-text-is-not-stored ()
  "Progress goes to the callback and nowhere else: ON-SUCCESS sees no output."
  (let ((segments nil) (output 'pending))
    (s3-manager-test--with-fake-aws (:stdout "Completed 2 of 2")
      (s3-manager-test--collect output
        (s3-manager--aws-async '("s3" "cp" "s3://b/k" "/tmp/k")
                               :parse nil
                               :on-progress (lambda (x) (push x segments))
                               :on-success (lambda (p) (setq output p))
                               :on-error (lambda (e) (setq output (list :err e))))))
    (should (member "Completed 2 of 2" segments))
    (should (equal output ""))))


;;;; Transport: exit-code classification

(ert-deftest s3-manager-test-transport-service-error ()
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws (:stderr "AccessDenied\\n" :exit 254)
      (s3-manager-test--collect result
        (s3-manager--aws-async '("s3api" "list-buckets")
                               :on-success (lambda (p) (setq result (list :ok p)))
                               :on-error (lambda (e) (setq result (list :err e))))))
    (should (eq (nth 0 (cadr result)) 's3-manager-cli-error))
    (should (= 254 (nth 2 (cadr result))))))

(ert-deftest s3-manager-test-transport-partial-success ()
  "Exit 1 and 2 from `aws s3' mean partial success, not flat failure."
  (dolist (code '(1 2))
    (let ((result 'pending))
      (s3-manager-test--with-fake-aws (:stderr "one object failed\\n" :exit code)
        (s3-manager-test--collect result
          (s3-manager--aws-async '("s3" "rm" "s3://b/p" "--recursive")
                                 :on-success (lambda (p) (setq result (list :ok p)))
                                 :on-error (lambda (e) (setq result (list :err e))))))
      (should (eq (nth 0 (cadr result)) 's3-manager-partial-error))
      (should (= code (nth 2 (cadr result)))))))

(ert-deftest s3-manager-test-transport-partial-is-s3-only ()
  "Exit 1 and 2 are partial success for `aws s3' only.
For `s3api' they are ordinary failures and must not be softened."
  (dolist (code '(1 2))
    (let ((result 'pending))
      (s3-manager-test--with-fake-aws (:stderr "boom\\n" :exit code)
        (s3-manager-test--collect result
          (s3-manager--aws-async '("s3api" "list-buckets")
                                 :on-success (lambda (p) (setq result (list :ok p)))
                                 :on-error (lambda (e) (setq result (list :err e))))))
      (should (eq (nth 0 (cadr result)) 's3-manager-cli-error)))))

(ert-deftest s3-manager-test-transport-partial-with-realistic-argv ()
  "Partial-success detection must survive the global flags.

Regression: the service name was read as (car ARGS) while callers
prepended `s3-manager--base-args', so it was always \"--profile\" and
exit 1/2 from `aws s3' were never recognised.  The earlier tests missed
this by calling the transport with a bare argument list."
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws (:stderr "one object failed\\n" :exit 1)
      (s3-manager-test--collect result
        (s3-manager--aws-async '("s3" "rm" "s3://b/p/" "--recursive")
                               :profile "production"
                               :on-success (lambda (p) (setq result (list :ok p)))
                               :on-error (lambda (e) (setq result (list :err e))))))
    (should (eq (nth 0 (cadr result)) 's3-manager-partial-error))))

(ert-deftest s3-manager-test-register-tracks-and-releases-the-process ()
  "`:register' is what makes a request cancellable, and it self-clears."
  (with-temp-buffer
    (let ((result 'pending))
      (s3-manager-test--with-fake-aws (:stdout "{}")
        (s3-manager--aws-async '("s3api" "list-buckets")
                               :buffer (current-buffer)
                               :register t
                               :on-success (lambda (p) (setq result (list :ok p))))
        (should (processp s3-manager--process))
        (should (s3-manager-test--wait
                 (lambda () (not (eq result 'pending))))))
      (should (null s3-manager--process))))
  ;; Without :register the slot is left alone, so a transfer survives
  ;; navigation instead of being cancelled by it.
  (with-temp-buffer
    (let ((result 'pending))
      (s3-manager-test--with-fake-aws (:stdout "{}")
        (s3-manager--aws-async '("s3" "cp" "s3://b/k" "/tmp/k")
                               :buffer (current-buffer)
                               :parse nil
                               :on-success (lambda (p) (setq result (list :ok p))))
        (should (null s3-manager--process))
        (should (s3-manager-test--wait
                 (lambda () (not (eq result 'pending)))))))))

(ert-deftest s3-manager-test-cancel-covers-the-post-exit-window ()
  "Cancelling must work after the process exits but before dispatch.

Dispatch waits for the stderr pipe as well as the process, so a request
can be past its main sentinel and still pending.  Guarding cancellation
on `process-live-p' skipped exactly that window.  The double holds its
stderr open past its own exit to reproduce it."
  (with-temp-buffer
    (let ((generation-before s3-manager--generation)
          (fired nil)
          proc)
      (let ((process-environment (cons "FAKE_AWS_HOLD_STDERR=3"
                                       process-environment)))
        (s3-manager-test--with-fake-aws (:stdout "{}")
          (s3-manager--aws-async '("s3api" "list-buckets")
                                 :buffer (current-buffer)
                                 :register t
                                 :generation s3-manager--generation
                                 :on-success (lambda (_) (setq fired 'success))
                                 :on-error (lambda (_) (setq fired 'error)))
          (setq proc s3-manager--process)
          ;; The process exits, but the stderr pipe is still held open.
          (should (s3-manager-test--wait
                   (lambda () (not (process-live-p proc)))))
          (should (null fired))          ; dispatch is genuinely still pending
          (s3-manager--cancel)
          (should (> s3-manager--generation generation-before))
          (s3-manager-test--wait #'ignore 0.5)))
      (should (null fired)))))

(ert-deftest s3-manager-test-cancel-bumps-generation-without-a-process ()
  "The generation guard must advance even when there is nothing to kill."
  (with-temp-buffer
    (let ((before s3-manager--generation))
      (s3-manager--cancel)
      (should (> s3-manager--generation before)))))

(ert-deftest s3-manager-test-timeout-when-stderr-outlives-the-process ()
  "The timeout is the only rescue when the stderr pipe never closes.

If the CLI exits while a grandchild holds its stderr open, the barrier
never completes.  Guarding the timer on process liveness meant it did
nothing precisely then, and the request hung forever."
  (let ((before (length (s3-manager-test--scratch-buffers)))
        (result 'pending))
    (let ((process-environment (cons "FAKE_AWS_HOLD_STDERR=10"
                                     process-environment)))
      (s3-manager-test--with-fake-aws (:stdout "{}")
        (let ((s3-manager-timeout 1))
          (s3-manager-test--collect result
            (s3-manager--aws-async
             '("s3api" "list-buckets")
             :on-success (lambda (p) (setq result (list :ok p)))
             :on-error (lambda (e) (setq result (list :err e))))))))
    (should (eq (nth 0 (cadr result)) 's3-manager-timeout-error))
    (should (= before (length (s3-manager-test--scratch-buffers))))))

(ert-deftest s3-manager-test-transport-signal-is-not-an-exit-code ()
  "A signalled process reports the signal number, not an AWS exit code.
Read as an exit code, SIGHUP and SIGINT would masquerade as the
\"partial success\" codes 1 and 2 and a failed transfer would be
reported as having partly worked."
  (let ((result 'pending) proc)
    (s3-manager-test--with-fake-aws (:delay "5")
      (setq proc (s3-manager--aws-async
                  '("s3" "cp" "s3://b/k" "/tmp/k")
                  :on-success (lambda (p) (setq result (list :ok p)))
                  :on-error (lambda (e) (setq result (list :err e)))))
      ;; SIGINT is signal 2, which is also the "objects skipped" exit code.
      (signal-process proc 2)
      (should (s3-manager-test--wait
               (lambda () (not (eq result 'pending))))))
    (should (eq (car result) :err))
    (should (eq (nth 0 (cadr result)) 's3-manager-cli-error))
    (should (equal (nth 2 (cadr result)) "signal 2"))))

(ert-deftest s3-manager-test-callback-error-is-reported-not-lost ()
  "A signal raised in a callback is discarded by Emacs' sentinel machinery.
It must be surfaced, and it must not prevent resource cleanup."
  (let ((before (length (s3-manager-test--scratch-buffers)))
        (messages nil)
        (done nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (s3-manager-test--with-fake-aws (:stdout "{}")
        (let ((proc (s3-manager--aws-async
                     '("s3api" "list-buckets")
                     :on-success (lambda (_) (error "deliberate callback bug")))))
          (s3-manager-test--wait (lambda () (not (process-live-p proc))))
          (s3-manager-test--wait (lambda () (setq done t) nil) 0.2))))
    (should done)
    (should (seq-find (lambda (m) (string-match-p "deliberate callback bug" m))
                      messages))
    (should (= before (length (s3-manager-test--scratch-buffers))))))

(defun s3-manager-test--listing (profile bucket prefix)
  "Return a new listing buffer showing PREFIX in BUCKET under PROFILE."
  (let ((buffer (generate-new-buffer " *s3 listing test*")))
    (with-current-buffer buffer
      (s3-manager-mode)
      (setq s3-manager--profile profile
            s3-manager--bucket bucket
            s3-manager--prefix prefix))
    buffer))

(defun s3-manager-test--listing-with-mark (profile bucket prefix key)
  "Return a new listing buffer for PREFIX in BUCKET with KEY flagged."
  (let ((buffer (s3-manager-test--listing profile bucket prefix)))
    (with-current-buffer buffer
      (puthash key s3-manager--delete-char s3-manager--marks))
    buffer))

(defun s3-manager-test--marked-p (buffer key)
  "Return non-nil if KEY is marked in the listing BUFFER."
  (and (gethash key (buffer-local-value 's3-manager--marks buffer)) t))

(defun s3-manager-test--start-operation (on-success on-error on-cancel &optional timeout)
  "Start a slow fake copy from the current buffer, as a cancellable operation."
  (s3-manager--aws-async
   '("s3" "cp" "/tmp/x" "s3://media/x")
   :profile "production" :buffer (current-buffer) :parse nil
   :operation "copying" :timeout timeout
   :on-success on-success :on-error on-error :on-cancel on-cancel))

(ert-deftest s3-manager-test-operation-is-listed-while-it-runs ()
  "An operation is listed under its label, and a plain call never is."
  (let ((listed nil) (plain-listed nil) (done nil))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--with-fake-aws (:stdout "" :delay "0.3")
        (s3-manager-test--start-operation
         (lambda (_) (setq done t)) (lambda (_) (setq done t)) #'ignore)
        (setq listed (mapcar (lambda (p) (process-get p 's3-operation))
                             s3-manager--operations))
        (let ((plain (s3-manager--aws-async '("s3" "ls") :profile "production"
                                            :buffer (current-buffer) :parse nil
                                            :on-success #'ignore
                                            :on-error #'ignore)))
          (setq plain-listed (memq plain s3-manager--operations)))
        (should (s3-manager-test--wait (lambda () done)))))
    (should (equal listed '("copying")))
    (should-not plain-listed)))

(ert-deftest s3-manager-test-operation-leaves-the-list-before-its-callbacks ()
  "Gone by the time ON-SUCCESS or ON-ERROR runs."
  (let ((at-success 'unset) (at-error 'unset))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--with-fake-aws (:stdout "" :delay "0.1")
        (let ((done nil))
          (s3-manager-test--start-operation
           (lambda (_) (setq at-success (length s3-manager--operations) done t))
           (lambda (_) (setq done t))
           #'ignore)
          (should (s3-manager-test--wait (lambda () done)))))
      (s3-manager-test--with-fake-aws (:stderr "fatal error: nope\\n" :exit 1)
        (let ((done nil))
          (s3-manager-test--start-operation
           (lambda (_) (setq done t))
           (lambda (_) (setq at-error (length s3-manager--operations) done t))
           #'ignore)
          (should (s3-manager-test--wait (lambda () done))))))
    (should (eql at-success 0))
    (should (eql at-error 0))))

(ert-deftest s3-manager-test-operation-leaves-the-list-on-timeout ()
  "A timed-out operation reports its timeout and is no longer listed."
  (let ((at-error 'unset) (reason nil))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--with-fake-aws (:stdout "" :delay "1")
        (let ((done nil))
          (s3-manager-test--start-operation
           #'ignore
           (lambda (err) (setq at-error (length s3-manager--operations)
                               reason (nth 0 err)
                               done t))
           #'ignore 0.2)
          (should (s3-manager-test--wait (lambda () done) 5)))))
    (should (eq reason 's3-manager-timeout-error))
    (should (eql at-error 0))))

(ert-deftest s3-manager-test-operation-that-cannot-start-is-not-listed ()
  "A program that does not exist signals, and leaves nothing listed."
  (s3-manager-test--in-object-buffer
    (let ((s3-manager-aws-program "/nonexistent/s3-manager-test-aws"))
      (should-error (s3-manager-test--start-operation #'ignore #'ignore #'ignore))
      (should-not s3-manager--operations))))

(ert-deftest s3-manager-test-operation-asks-before-quitting-a-listing-does-not ()
  "Only an operation makes Emacs ask before it quits."
  (s3-manager-test--in-object-buffer
    (s3-manager-test--with-fake-aws (:stdout "" :delay "0.3")
      (let* ((operation (s3-manager-test--start-operation #'ignore #'ignore #'ignore))
             (listing (s3-manager--aws-async '("s3" "ls") :profile "production"
                                             :buffer (current-buffer) :parse nil
                                             :on-success #'ignore
                                             :on-error #'ignore)))
        (should (process-query-on-exit-flag operation))
        (should-not (process-query-on-exit-flag listing))
        (should (equal s3-manager--operations (list operation)))
        (should (s3-manager-test--wait
                 (lambda () (not (or (process-live-p operation)
                                     (process-live-p listing))))))))))

(ert-deftest s3-manager-test-error-from-a-dead-origin-is-recorded-without-generation ()
  "A failure nobody can see is still recorded when the request has no
generation, and not when it has one: a generation means the buffer's
callbacks may be stale, which an unrequested failure is not."
  (dolist (generation '(nil 0))
    (s3-manager-test--with-fresh-error-buffer
      (let ((buffer (s3-manager-test--listing "production" "media" ""))
            (called nil) (proc nil))
        (s3-manager-test--with-fake-aws (:stderr "fatal error: boom\\n" :exit 1
                                         :delay "0.1")
          (with-current-buffer buffer
            (setq proc (s3-manager--aws-async
                        '("s3" "cp" "/tmp/x" "s3://media/x")
                        :profile "production" :buffer buffer
                        :generation generation :parse nil
                        :operation "copying"
                        :on-success (lambda (_) (setq called t))
                        :on-error (lambda (_) (setq called t)))))
          ;; Kill without the question, so nothing is cancelled.
          (with-current-buffer buffer
            (setq-local kill-buffer-query-functions nil))
          (kill-buffer buffer)
          (should (s3-manager-test--wait (lambda () (not (process-live-p proc)))))
          (accept-process-output nil 0.2))
        (should-not called)
        (if generation
            (should-not (s3-manager-test--error-text))
          (should (string-match-p "boom" (s3-manager-test--error-text))))))))

(ert-deftest s3-manager-test-mode-line-names-the-operations ()
  (let ((copying (s3-manager-test--fake-operation "copying"))
        (deleting (s3-manager-test--fake-operation "deleting")))
    (unwind-protect
        (with-temp-buffer
          (s3-manager-mode)
          (setq s3-manager--operations (list copying))
          (should (equal (s3-manager--mode-line-status) " [copying]"))
          (setq s3-manager--operations (list deleting copying))
          (should (equal (s3-manager--mode-line-status) " [2: deleting]"))
          (setq s3-manager--operations (list copying)
                s3-manager--batch-progress (cons 1 3))
          (should (equal (s3-manager--mode-line-status) " [1/3: copying]"))
          (setq s3-manager--batch-progress nil
                s3-manager--transfer-status "half done")
          (should (equal (s3-manager--mode-line-status) " [half done]"))
          ;; The transfer that reported last ends while the other runs.
          (setq s3-manager--operations (list deleting copying)
                s3-manager--transfer-reporter copying)
          (s3-manager--forget-operation copying (current-buffer))
          (should (equal (s3-manager--mode-line-status) " [deleting]")))
      (delete-process copying)
      (delete-process deleting))))

(ert-deftest s3-manager-test-cancel-on-an-idle-listing-says-nothing-runs ()
  (s3-manager-test--in-object-buffer
    (let ((message (condition-case err (progn (s3-manager-cancel) nil)
                     (user-error (error-message-string err)))))
      (should (string-match-p "Nothing is running" message)))))

(ert-deftest s3-manager-test-cancel-declined-interrupts-nothing ()
  (let ((finished nil) (cancelled nil))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--with-fake-aws (:stdout "" :delay "0.3")
        (s3-manager-test--start-operation
         (lambda (_) (setq finished t))
         (lambda (_) (setq finished 'error))
         (lambda () (setq cancelled t)))
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
          (s3-manager-cancel))
        (should s3-manager--operations)
        (should (s3-manager-test--wait (lambda () finished) 5))))
    (should (eq finished t))
    (should-not cancelled)))

(ert-deftest s3-manager-test-cancel-settles-the-profile-and-reloads-its-listings ()
  "A cancel runs ON-CANCEL once and no other callback, purges the profile's
cache, and re-reads every listing of that profile but no other."
  (let* ((same (s3-manager-test--listing "production" "backup" ""))
         (other (s3-manager-test--listing "staging" "media" ""))
         (key (s3-manager--cache-key-for "production" "media" ""))
         (reloaded nil) (cancels 0) (finished nil))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--with-fake-aws (:stdout "" :delay "5")
            (s3-manager--cache-put key nil nil nil)
            (s3-manager-test--start-operation
             (lambda (_) (setq finished 'success))
             (lambda (_) (setq finished 'error))
             (lambda () (setq cancels (1+ cancels))))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                      ((symbol-function 's3-manager--reload)
                       (lambda () (push (current-buffer) reloaded)))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-cancel)
              (should (s3-manager-test--wait (lambda () reloaded) 5)))
            (should-not (s3-manager--cache-get key)))
          (should (= cancels 1))
          (should-not finished)
          (should-not s3-manager--operations)
          (should (memq (current-buffer) reloaded))
          (should (memq same reloaded))
          (should-not (memq other reloaded)))
      (kill-buffer same)
      (kill-buffer other))))

(ert-deftest s3-manager-test-cancelled-batch-starts-no-more-items ()
  (let ((started nil) (finished 'unset))
    (s3-manager-test--in-object-buffer
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 's3-manager--reload) #'ignore)
                ((symbol-function 'message) #'ignore))
        (s3-manager-test--with-fake-aws (:stdout "" :delay "5")
          (s3-manager--run-batch
           '("a" "b" "c")
           (lambda (item done)
             (push item started)
             (s3-manager--transfer (list "s3" "cp" "/tmp/x" (concat "s3://media/" item))
                                   (concat "copying " item)
                                   (lambda () (funcall done t))
                                   (lambda () (funcall done nil))))
           (lambda (failed) (setq finished failed))
           1 t)
          (should (= 1 (length s3-manager--operations)))
          (s3-manager-cancel)
          (should (s3-manager-test--wait (lambda () (null s3-manager--operations)) 5)))))
    (should (equal started '("a")))
    (should (eq finished 'unset))))

(ert-deftest s3-manager-test-operation-that-ignores-sigint-is-killed-after-the-grace ()
  "A CLI that ignores SIGINT is killed once the grace period has passed."
  (let* ((script (make-temp-file "s3-stubborn" nil ".sh"))
         (ready (concat script ".ready"))
         (cancelled nil))
    (unwind-protect
        (progn
          ;; The stub writes READY only after ignoring SIGINT: a cancel before
          ;; that would kill it with the default action and prove nothing.
          (write-region (format "#!/bin/sh\ntrap '' INT\n: > %s\nexec sleep 30\n" ready)
                        nil script nil 'silent)
          (set-file-modes script #o700)
          (with-temp-buffer
            (s3-manager-mode)
            (setq s3-manager--profile "production" s3-manager--bucket "media")
            (let ((s3-manager-aws-program script))
              (cl-letf (((symbol-value 's3-manager--interrupt-grace) 0.2)
                        ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                        ((symbol-function 's3-manager--reload) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (let ((proc (s3-manager-test--start-operation
                             #'ignore #'ignore (lambda () (setq cancelled t)))))
                  (should (s3-manager-test--wait (lambda () (file-exists-p ready)) 5))
                  (s3-manager-cancel)
                  (should (s3-manager-test--wait (lambda () cancelled) 5))
                  (should-not (process-live-p proc)))))))
      (ignore-errors (delete-file ready))
      (delete-file script))))

(ert-deftest s3-manager-test-killing-a-listing-asks-only-with-a-transfer-running ()
  (let ((idle (s3-manager-test--listing "production" "media" ""))
        (busy (s3-manager-test--listing "production" "media" ""))
        (cancels 0))
    (unwind-protect
        (progn
          ;; Nothing running: no question at all.
          (cl-letf (((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (error "Asked"))))
            (should (kill-buffer idle)))
          (should-not (buffer-live-p idle))
          (with-current-buffer busy
            (s3-manager-test--with-fake-aws (:stdout "" :delay "5")
              (let ((proc (s3-manager-test--start-operation
                           #'ignore #'ignore (lambda () (setq cancels (1+ cancels))))))
                ;; "No" keeps the buffer and the transfer.
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
                  (should-not (kill-buffer busy)))
                (should (buffer-live-p busy))
                (should (process-live-p proc))
                (should (= cancels 0))
                ;; "Yes" kills the buffer, cancels once and purges the cache.
                (s3-manager--cache-put (s3-manager--cache-key-for "production" "media" "")
                                       nil nil nil)
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                          ((symbol-function 's3-manager--reload) #'ignore)
                          ((symbol-function 'message) #'ignore))
                  (should (kill-buffer busy)))
                (should (s3-manager-test--wait (lambda () (= cancels 1)) 5))
                (should-not (s3-manager--cache-get
                             (s3-manager--cache-key-for "production" "media" "")))))))
      (when (buffer-live-p busy) (kill-buffer busy))
      (when (buffer-live-p idle) (kill-buffer idle)))))

(ert-deftest s3-manager-test-cancelled-batch-delete-keeps-only-the-untouched-marks ()
  "Cancelling during the second of three chunks leaves the third one flagged."
  (let ((argv-file (make-temp-file "s3-chunk-argv")))
    (unwind-protect
        (s3-manager-test--in-flagged '("k1" "k2" "k3" "k4" "k5" "k6")
          (cl-letf (((symbol-value 's3-manager--delete-batch-size) 2)
                    ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 's3-manager--reload) #'ignore)
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws (:stdout "{}" :delay "0.3"
                                             :argv-file argv-file)
              (s3-manager-execute)
              (should (s3-manager-test--wait
                       (lambda ()
                         (>= (length (s3-manager-test--argv-records argv-file)) 2))
                       5))
              (s3-manager-cancel)
              (should (s3-manager-test--wait
                       (lambda () (null s3-manager--operations)) 5))))
          (should (equal (sort (hash-table-keys s3-manager--marks) #'string<)
                         '("k5" "k6"))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-forget-marks-beneath-clears-the-prefix-and-below-only ()
  (let* ((at-prefix (s3-manager-test--listing-with-mark "production" "media" "a/" "a/x"))
         (beneath (s3-manager-test--listing-with-mark "production" "media" "a/b/" "a/b/y"))
         (sibling (s3-manager-test--listing-with-mark "production" "media" "ab/" "ab/z"))
         (other-bucket (s3-manager-test--listing-with-mark "production" "backup" "a/" "a/w"))
         (other-profile (s3-manager-test--listing-with-mark "staging" "media" "a/" "a/v"))
         (buffers (list at-prefix beneath sibling other-bucket other-profile)))
    (unwind-protect
        (progn
          (s3-manager--forget-marks-beneath "production" "media" "a/")
          (should-not (s3-manager-test--marked-p at-prefix "a/x"))
          (should-not (s3-manager-test--marked-p beneath "a/b/y"))
          (should (s3-manager-test--marked-p sibling "ab/z"))
          (should (s3-manager-test--marked-p other-bucket "a/w"))
          (should (s3-manager-test--marked-p other-profile "a/v")))
      (mapc #'kill-buffer buffers))))

(ert-deftest s3-manager-test-recursive-delete-clears-the-marks-beneath-either-way ()
  "A recursive delete clears the marks beneath its prefix, whether it
succeeds or fails."
  (dolist (exit '(0 1))
    (s3-manager-test--with-fresh-error-buffer
      (let ((beneath (s3-manager-test--listing-with-mark
                      "production" "media" "images/sub/" "images/sub/x.png")))
        (unwind-protect
            (s3-manager-test--in-object-buffer
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                        ((symbol-function 's3-manager--reload) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws (:stdout "" :exit exit
                                                 :stderr "fatal error: x\\n")
                  (s3-manager--delete-prefix "images/")
                  (should (s3-manager-test--wait
                           (lambda () (null s3-manager--operations)) 5)))
                (should-not (s3-manager-test--marked-p beneath "images/sub/x.png"))))
          (kill-buffer beneath))))))

(ert-deftest s3-manager-test-view-keeps-the-window-the-user-moved-to ()
  "When the user has moved on before the download lands, their window keeps
its buffer, and the message names the copy's buffer."
  (let ((said nil) (other (generate-new-buffer " *elsewhere*")))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-object)
          (set-window-buffer (selected-window) (current-buffer))
          (cl-letf* ((original (symbol-function 's3-manager--transfer))
                     ((symbol-function 's3-manager--transfer)
                      (lambda (args description &optional on-done on-failure on-cancel)
                        (write-region "hello from s3\n" nil (nth 3 args) nil 'silent)
                        (funcall original args description on-done on-failure on-cancel)))
                     ((symbol-function 'message)
                      (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
            (s3-manager-test--with-fake-aws (:stdout "" :delay "0.3")
              (s3-manager-view)
              (set-window-buffer (selected-window) other)
              (should (s3-manager-test--wait
                       (lambda ()
                         (seq-find (lambda (m) (string-match-p "is open in buffer" m))
                                   said))
                       5))))
          (should (eq (window-buffer (selected-window)) other))
          (should (seq-find (lambda (m)
                              (string-match-p "a\\.txt is open in buffer a\\.txt\\(<[0-9]+>\\)?$"
                                              m))
                            said)))
      (kill-buffer other)
      (dolist (buffer (buffer-list))
        (when (string-prefix-p "a.txt" (buffer-name buffer))
          (kill-buffer buffer))))))

(ert-deftest s3-manager-test-interrupt-delivers-a-failure ()
  "Exit 130 must run the failure path, not vanish.

[CORRECTED] This test previously asserted that neither callback ran,
which is what the code did -- and the leak that followed: the caller's
bookkeeping is on the failure path, so a transfer stayed counted
forever and a listing stayed on \"loading\".  An interruption is a
failure of the command, even though nothing went wrong."
  (let ((fired nil))
    (s3-manager-test--with-fake-aws (:exit 130)
      (let ((proc (s3-manager--aws-async
                   '("s3api" "list-buckets")
                   :on-success (lambda (_) (setq fired 'success))
                   :on-error (lambda (err) (setq fired err)))))
        (s3-manager-test--wait (lambda () (not (process-live-p proc))))
        (s3-manager-test--wait (lambda () fired))))
    (should (consp fired))
    (should (eq (nth 0 fired) 's3-manager-cli-error))
    (should (eql (nth 2 fired) 130))))

(ert-deftest s3-manager-test-interrupt-releases-a-transfer ()
  "The mode line must not show a transfer that has been interrupted.
Reproduced before the fix: `s3-manager--transfers' stuck at 1 and the
status stuck at \"starting\", for the life of the buffer."
  (let ((failed nil))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "production" s3-manager--bucket "media")
      (cl-letf (((symbol-function 'message) #'ignore)
                ((symbol-function 's3-manager--report-error) #'ignore))
        (s3-manager-test--with-fake-aws (:exit 130)
          (s3-manager--transfer '("s3" "cp" "/tmp/x" "s3://media/x")
                                "interrupted transfer"
                                nil (lambda () (setq failed t)))
          (should (s3-manager-test--wait
                   (lambda () (null s3-manager--operations))))))
      (should failed)
      (should (null s3-manager--transfer-status)))))

(ert-deftest s3-manager-test-transport-invalid-json-is-an-error ()
  (let ((result 'pending))
    (s3-manager-test--with-fake-aws (:stdout "not json at all")
      (s3-manager-test--collect result
        (s3-manager--aws-async '("s3api" "list-buckets")
                               :on-success (lambda (p) (setq result (list :ok p)))
                               :on-error (lambda (e) (setq result (list :err e))))))
    (should (eq (nth 0 (cadr result)) 's3-manager-json-error))))


;;;; Transport: cancellation, staleness and resources

(ert-deftest s3-manager-test-transport-cancel-runs-no-callbacks ()
  "An abandoned request must not report an error the user did not cause."
  (let ((before (length (s3-manager-test--scratch-buffers)))
        (fired nil))
    (with-temp-buffer
      (s3-manager-test--with-fake-aws (:delay "5")
        (s3-manager--aws-async
         '("s3api" "list-buckets")
         :buffer (current-buffer)
         :register t
         :on-success (lambda (_) (setq fired 'success))
         :on-error (lambda (_) (setq fired 'error)))
        (should (process-live-p s3-manager--process))
        (s3-manager--cancel)
        (s3-manager-test--wait #'ignore 0.3)))
    (should (null fired))
    (should (= before (length (s3-manager-test--scratch-buffers))))))

(ert-deftest s3-manager-test-transport-cancel-after-exit-runs-no-callbacks ()
  "Cancelling after the process exited, but before its sentinel ran, runs nothing.
Its stderr ends first, so the only pending event is the process's own
sentinel, which carries the callbacks.  Nothing else checks the generation
here, since none was given: the cancel alone must stop them."
  (let ((before (length (s3-manager-test--scratch-buffers)))
        (fired nil)
        (process-environment (cons "FAKE_AWS_CLOSE_STDERR=1" process-environment)))
    (with-temp-buffer
      (s3-manager-test--with-fake-aws
          (:stdout "{}" :stderr "late\\n" :exit 1 :linger "0.5")
        (s3-manager--aws-async
         (s3-manager--s3api-args "list-objects-v2" '((Bucket . "example")))
         :buffer (current-buffer)
         :register t
         :on-success (lambda (_) (setq fired 'success))
         :on-error (lambda (_) (setq fired 'error)))
        (let* ((proc s3-manager--process)
               (errproc (process-get proc 's3-stderr-process)))
          (should (s3-manager-test--wait (lambda () (not (process-live-p errproc)))))
          (should (process-live-p proc))
          ;; Poll the status without letting Emacs run events, so the exit is
          ;; seen but its sentinel is not yet delivered.
          (let ((end (+ (float-time) 5)))
            (while (and (process-live-p proc) (< (float-time) end))))
          (should-not (process-live-p proc))
          (s3-manager--cancel)
          (s3-manager-test--wait #'ignore 0.5))))
    (should (null fired))
    (should (= before (length (s3-manager-test--scratch-buffers))))))

(ert-deftest s3-manager-test-transport-stale-generation-is-dropped ()
  "A response for a superseded request changes nothing."
  (let ((fired nil))
    (with-temp-buffer
      (s3-manager-test--with-fake-aws (:stdout "{}")
        (let ((proc (s3-manager--aws-async
                     '("s3api" "list-buckets")
                     :buffer (current-buffer)
                     :generation 0
                     :on-success (lambda (_) (setq fired 'success))
                     :on-error (lambda (_) (setq fired 'error)))))
          ;; The user navigated away before the response arrived.
          (setq s3-manager--generation 1)
          (s3-manager-test--wait (lambda () (not (process-live-p proc))))
          (s3-manager-test--wait #'ignore 0.3))))
    (should (null fired))))

(ert-deftest s3-manager-test-transport-dead-buffer-is-survivable ()
  "Killing the origin buffer mid-flight must not error in the sentinel."
  (let ((before (length (s3-manager-test--scratch-buffers)))
        (buffer (generate-new-buffer "s3-test-doomed"))
        proc)
    (s3-manager-test--with-fake-aws (:stdout "{}" :delay "0.2")
      (setq proc (s3-manager--aws-async
                  '("s3api" "list-buckets")
                  :buffer buffer
                  :on-success #'ignore))
      (kill-buffer buffer)
      (should (s3-manager-test--wait (lambda () (not (process-live-p proc)))))
      (s3-manager-test--wait #'ignore 0.3))
    (should (= before (length (s3-manager-test--scratch-buffers))))))

(ert-deftest s3-manager-test-transport-no-leak-on-any-path ()
  "Success, service error and parse failure all release their buffers."
  (let ((before (length (s3-manager-test--scratch-buffers))))
    (dolist (spec '(("{}" "" 0) ("" "boom" 254) ("garbage" "" 0)))
      (let ((result 'pending))
        (s3-manager-test--with-fake-aws
            (:stdout (nth 0 spec) :stderr (nth 1 spec) :exit (nth 2 spec))
          (s3-manager-test--collect result
            (s3-manager--aws-async
             '("s3api" "list-buckets")
             :on-success (lambda (p) (setq result (list :ok p)))
             :on-error (lambda (e) (setq result (list :err e))))))))
    (should (= before (length (s3-manager-test--scratch-buffers))))))

(ert-deftest s3-manager-test-transport-timeout ()
  (let ((before (length (s3-manager-test--scratch-buffers)))
        (result 'pending))
    (s3-manager-test--with-fake-aws (:delay "5")
      (let ((s3-manager-timeout 1))
        (s3-manager-test--collect result
          (s3-manager--aws-async
           '("s3api" "list-buckets")
           :on-success (lambda (p) (setq result (list :ok p)))
           :on-error (lambda (e) (setq result (list :err e)))))))
    (should (eq (nth 0 (cadr result)) 's3-manager-timeout-error))
    (should (= before (length (s3-manager-test--scratch-buffers))))))


;;;; CLI discovery

(ert-deftest s3-manager-test-cli-version-parsing ()
  (let ((s3-manager--cli-version nil))
    (s3-manager-test--with-fake-aws
        (:stdout "aws-cli/2.33.30 Python/3.13.11 Linux/7.0 exe/x86_64\\n")
      (should (equal (s3-manager--cli-version) "2.33.30")))))

(ert-deftest s3-manager-test-cli-version-is-cached-per-program ()
  "A successful probe is cached, but only for the program it probed.
Caching a failure would make the remedy the error message suggests --
install the CLI, or set `s3-manager-aws-program' -- ineffective until
Emacs restarted."
  (let ((s3-manager--cli-version (cons "some-aws" "2.20.0")))
    (let ((s3-manager-aws-program "some-aws"))
      (should (equal (s3-manager--cli-version) "2.20.0")))
    ;; A different program must be probed afresh, not answered from cache.
    (let ((s3-manager-aws-program "s3-manager-no-such-program"))
      (should (eq (s3-manager--cli-version) 'missing)))))

(ert-deftest s3-manager-test-cli-missing-is-not-cached ()
  "After installing the CLI the next probe must succeed without a restart."
  (let ((s3-manager--cli-version nil))
    (let ((s3-manager-aws-program "s3-manager-no-such-program"))
      (should (eq (s3-manager--cli-version) 'missing)))
    (should (null s3-manager--cli-version))
    (s3-manager-test--with-fake-aws (:stdout "aws-cli/2.33.30 Python/3.13\\n")
      (should (equal (s3-manager--cli-version) "2.33.30")))))

(ert-deftest s3-manager-test-cli-missing-is-reported ()
  (let ((s3-manager--cli-version nil)
        (s3-manager-aws-program "s3-manager-no-such-program"))
    (should (eq (s3-manager--cli-version) 'missing))
    (should-error (s3-manager--check-cli) :type 'user-error)))

(ert-deftest s3-manager-test-check-executable-is-instant ()
  "The interactive path must not pay for `aws --version'.

Measured at 0.55s of Python interpreter startup, spent on the very first
keystroke, which would break the package's one promise about never
blocking Emacs.  Presence is checked here; the version is confirmed in
the background."
  (let ((s3-manager--cli-version nil)
        (start (float-time)))
    (s3-manager--check-executable)
    (should (< (- (float-time) start) 0.05)))
  (let ((s3-manager-aws-program "s3-manager-no-such-program"))
    (should-error (s3-manager--check-executable) :type 'user-error)))

(ert-deftest s3-manager-test-check-version-warns-when-too-old ()
  "An old CLI ignores endpoint_url silently, so say so -- in the background."
  (let ((s3-manager--cli-version nil)
        (warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type message &rest _)
                 (push message warnings))))
      (s3-manager-test--with-fake-aws (:stdout "aws-cli/2.9.1 Python/3.13\\n")
        (s3-manager--check-version)
        (should (s3-manager-test--wait (lambda () warnings)))))
    (should (seq-find (lambda (w) (string-match-p "2\\.13\\.0" w)) warnings))
    (should (seq-find (lambda (w) (string-match-p "endpoint_url" w)) warnings))))

(ert-deftest s3-manager-test-check-version-is-quiet-when-current ()
  (let ((s3-manager--cli-version nil)
        (warnings nil))
    (cl-letf (((symbol-function 'display-warning)
               (lambda (&rest args) (push args warnings))))
      (s3-manager-test--with-fake-aws (:stdout "aws-cli/2.33.30 Python/3.13\\n")
        (s3-manager--check-version)
        (should (s3-manager-test--wait
                 (lambda () (consp s3-manager--cli-version))))))
    (should (null warnings))
    (should (equal (cdr s3-manager--cli-version) "2.33.30"))))

(ert-deftest s3-manager-test-check-version-probes-once ()
  (let ((s3-manager--cli-version (cons s3-manager-aws-program "2.33.30"))
        (calls 0))
    (cl-letf* ((original (symbol-function 's3-manager--aws-async))
               ((symbol-function 's3-manager--aws-async)
                (lambda (&rest args) (cl-incf calls) (apply original args))))
      (s3-manager--check-version))
    (should (zerop calls))))

(ert-deftest s3-manager-test-cli-too-old-is-rejected ()
  "Below 2.13.0 the CLI ignores endpoint_url in ~/.aws/config silently."
  (let ((s3-manager--cli-version (cons s3-manager-aws-program "2.9.1")))
    (should-error (s3-manager--check-cli) :type 'user-error))
  (let ((s3-manager--cli-version (cons s3-manager-aws-program "2.13.0")))
    (should (equal (s3-manager--check-cli) "2.13.0"))))


;;;; Offline validation against the real AWS CLI

(defun s3-manager-test--skeleton-status (argv)
  "Return the exit status of the real CLI parsing ARGV with no network access."
  (let ((s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil)
        ;; Without this the CLI looks for an EC2 metadata service first.
        (process-environment (cons "AWS_EC2_METADATA_DISABLED=true"
                                   process-environment)))
    (apply #'call-process "aws" nil nil nil
           (append (s3-manager--base-args nil)
                   argv
                   '("--generate-cli-skeleton" "output")))))

(ert-deftest s3-manager-test-argv-is-accepted-by-the-real-cli ()
  "The CLI parses the package's own service arguments without network access.

`--generate-cli-skeleton' runs the real argument parser and exits 0
without contacting anything, so a parameter the service does not have
fails here rather than in production.  The builders are the ones the
package calls, so the vectors checked are the ones it sends.

The pagination flags are excluded deliberately: botocore turns
`--max-items' and friends into a `PaginationConfig' entry, which the
skeleton generator rejects with exit 252.  The listing's own
`--no-paginate' is not one of them."
  :tags '(cli)
  (skip-unless (executable-find "aws"))
  (dolist (case '(("p/" . nil) ("p/" . "tok") ("" . nil) ("" . "tok")))
    (with-temp-buffer
      (setq s3-manager--bucket "example"
            s3-manager--prefix (car case))
      (should (= 0 (s3-manager-test--skeleton-status
                    (s3-manager--list-objects-args (cdr case)))))))
  (should (= 0 (s3-manager-test--skeleton-status
                (s3-manager--head-object-args "example" "p/a.txt"))))
  (should (= 0 (s3-manager-test--skeleton-status
                (s3-manager--delete-args "example" '("a.txt" "-foo")))))
  (should (= 0 (s3-manager-test--skeleton-status
                (s3-manager--s3api-args "put-object"
                                        '((Bucket . "example") (Key . "p/"))))))
  (should (= 0 (s3-manager-test--skeleton-status
                (s3-manager--s3api-args "delete-object"
                                        '((Bucket . "example") (Key . "p/"))))))
  ;; Guard the guard: an invented parameter name in the JSON must fail.
  (should-not (= 0 (s3-manager-test--skeleton-status
                    (s3-manager--s3api-args
                     "head-object"
                     '((Bucket . "example") (Key . "p/") (NoSuchParam . "x")))))))

(ert-deftest s3-manager-test-cli-takes-dash-and-file-keys-in-json ()
  "Keys the CLI would read as an option or a file are accepted inside the JSON.
Only `--generate-cli-skeleton' runs, so no endpoint or credentials are used."
  :tags '(cli)
  (skip-unless (executable-find "aws"))
  (dolist (key '("-foo" "file:///nonexistent"))
    (should (= 0 (s3-manager-test--skeleton-status
                  (s3-manager--head-object-args "media" key))))))


;;;; Profile discovery and selection

(defmacro s3-manager-test--with-clean-profiles (&rest body)
  "Run BODY with the profile caches empty and restored afterwards."
  (declare (indent 0))
  `(let ((s3-manager--profiles nil)
         (s3-manager--profiles-waiting nil)
         (s3-manager--profile-history nil))
     ,@body))

(ert-deftest s3-manager-test-profiles-are-parsed ()
  "`configure list-profiles' emits bare names, one per line."
  (s3-manager-test--with-clean-profiles
    (let ((result 'pending))
      (s3-manager-test--with-fake-aws
          (:stdout "default\\nproduction\\nminio\\n")
        (s3-manager--with-profiles (lambda (p) (setq result p)))
        (should (s3-manager-test--wait
                 (lambda () (not (eq result 'pending))))))
      (should (equal result '("default" "production" "minio")))
      (should (equal s3-manager--profiles '("default" "production" "minio"))))))

(ert-deftest s3-manager-test-list-profiles-names-the-profiles ()
  (s3-manager-test--with-clean-profiles
    (let ((messages nil)
          (s3-manager--cli-version nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (s3-manager-test--with-fake-aws (:stdout "default\\nproduction\\n")
          (s3-manager-list-profiles)
          (should (s3-manager-test--wait
                   (lambda ()
                     (seq-find (lambda (m) (string-prefix-p "S3 profiles" m))
                               messages))))))
      (should (member "S3 profiles: default, production" messages)))))

(ert-deftest s3-manager-test-list-profiles-says-when-there-are-none ()
  (s3-manager-test--with-clean-profiles
    (let ((messages nil)
          (s3-manager--cli-version nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (s3-manager-test--with-fake-aws (:stdout "")
          (s3-manager-list-profiles)
          (should (s3-manager-test--wait
                   (lambda ()
                     (seq-find (lambda (m) (string-match-p "no AWS profiles" m))
                               messages))))))
      (should-not (seq-find (lambda (m) (string-prefix-p "S3 profiles" m))
                            messages)))))

(ert-deftest s3-manager-test-profiles-uses-no-profile-flag ()
  "Discovery must not pass --profile: it is what discovers them."
  (s3-manager-test--with-clean-profiles
    (let ((argv-file (make-temp-file "s3-profiles-argv"))
          (result 'pending))
      (unwind-protect
          (progn
            (s3-manager-test--with-fake-aws
                (:stdout "default\\n" :argv-file argv-file)
              (s3-manager--with-profiles (lambda (p) (setq result p)))
              (should (s3-manager-test--wait
                       (lambda () (not (eq result 'pending))))))
            (let ((argv (with-temp-buffer
                          (insert-file-contents argv-file)
                          (split-string (buffer-string) "\n" t))))
              (should (equal argv '("--no-cli-pager" "--no-cli-auto-prompt"
                                    "configure" "list-profiles")))
              (should-not (member "--profile" argv))))
        (delete-file argv-file)))))

(ert-deftest s3-manager-test-profiles-empty-is-not-an-error ()
  "A machine with no ~/.aws exits 0 with no output."
  (s3-manager-test--with-clean-profiles
    (let ((result 'pending))
      (s3-manager-test--with-fake-aws (:stdout "")
        (s3-manager--with-profiles (lambda (p) (setq result (list :got p))))
        (should (s3-manager-test--wait
                 (lambda () (not (eq result 'pending))))))
      (should (equal result '(:got nil)))
      ;; Not cached: the remedy is to run `aws configure', and the next
      ;; attempt should see that it was run.
      (should (null s3-manager--profiles)))))

(ert-deftest s3-manager-test-profiles-are-cached ()
  "A second lookup must not spawn a second process."
  (s3-manager-test--with-clean-profiles
    (let ((result 'pending))
      (s3-manager-test--with-fake-aws (:stdout "default\\n")
        (s3-manager--with-profiles (lambda (p) (setq result p)))
        (should (s3-manager-test--wait
                 (lambda () (not (eq result 'pending))))))
      ;; With the program pointed at something that cannot run, a cache miss
      ;; would fail loudly.
      (let ((s3-manager-aws-program "s3-manager-no-such-program")
            (again 'pending))
        (s3-manager--with-profiles (lambda (p) (setq again p)))
        (should (equal again '("default")))))))

(ert-deftest s3-manager-test-forget-profiles-forces-a-reread ()
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles '("stale"))
    (s3-manager-forget-profiles)
    (should (null s3-manager--profiles))))

(ert-deftest s3-manager-test-concurrent-lookups-share-one-process ()
  "Two callers must produce one subprocess and one prompt, not two."
  (s3-manager-test--with-clean-profiles
    (let ((argv-file (make-temp-file "s3-profiles-argv"))
          (calls 0)
          (first 'pending) (second 'pending))
      (unwind-protect
          (s3-manager-test--with-fake-aws
              (:stdout "default\\nproduction\\n" :delay "0.2"
               :argv-file argv-file)
            (cl-letf* ((original (symbol-function 's3-manager--aws-async))
                       ((symbol-function 's3-manager--aws-async)
                        (lambda (&rest args)
                          (cl-incf calls)
                          (apply original args))))
              (s3-manager--with-profiles (lambda (p) (setq first p)))
              (s3-manager--with-profiles (lambda (p) (setq second p)))
              (should (s3-manager-test--wait
                       (lambda () (not (or (eq first 'pending)
                                           (eq second 'pending))))))
              (should (= calls 1))
              (should (equal first '("default" "production")))
              (should (equal second first))))
        (delete-file argv-file)))))

(defvar s3-manager-test--inside-resolver nil
  "Bound to t only for the dynamic extent of the discovery resolver.")

(ert-deftest s3-manager-test-profile-callbacks-do-not-run-in-a-sentinel ()
  "Callbacks may prompt, so they must not run inside a process sentinel.

`completing-read' called from a sentinel reenters the minibuffer at an
arbitrary point in whatever Emacs happened to be doing.  Discovery hands
control back through a timer first, and this pins that: the resolver is
what the sentinel calls, so a callback observing its dynamic extent
would prove the hop had been removed.

Note that `inhibit-quit' cannot be used to detect this -- it is t inside
timers as well as sentinels."
  (s3-manager-test--with-clean-profiles
    (let ((observed 'unset) (result 'pending))
      (cl-letf* ((original (symbol-function 's3-manager--profiles-resolved))
                 ((symbol-function 's3-manager--profiles-resolved)
                  (lambda (&rest args)
                    (let ((s3-manager-test--inside-resolver t))
                      (apply original args)))))
        (s3-manager-test--with-fake-aws (:stdout "default\\n")
          (s3-manager--with-profiles
           (lambda (p)
             (setq observed s3-manager-test--inside-resolver
                   result p)))
          (should (s3-manager-test--wait
                   (lambda () (not (eq result 'pending)))))))
      (should (equal result '("default")))
      (should (null observed)))))

(ert-deftest s3-manager-test-cached-profiles-callback-is-synchronous ()
  "The cached path runs in the caller's own extent, so the prompt is normal."
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles '("default" "production"))
    (let ((ran nil))
      (s3-manager--with-profiles (lambda (_) (setq ran t)))
      ;; No event loop was pumped: this must already have happened.
      (should ran))))

(ert-deftest s3-manager-test-read-profile-prompts-and-passes-the-choice ()
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles '("default" "production"))
    (let (collection chosen)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt coll &rest _)
                   (setq collection coll)
                   "production")))
        (s3-manager-read-profile (lambda (p) (setq chosen p))))
      (should (equal collection '("default" "production")))
      (should (equal chosen "production")))))

(ert-deftest s3-manager-test-read-profile-prompt-names-the-refresh ()
  "The list is cached for the session, so the prompt says how to re-read it."
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles '("default"))
    (let (prompt)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (p &rest _) (setq prompt p) "default")))
        (s3-manager-read-profile #'ignore))
      (should (string-match-p "s3-manager-forget-profiles" prompt)))))

(ert-deftest s3-manager-test-read-profile-with-none-configured ()
  "With no profiles there is nothing to prompt for; say so, do not prompt."
  (s3-manager-test--with-clean-profiles
    (let ((prompted nil) (chosen 'none) (messages nil))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) (setq prompted t) ""))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (s3-manager-test--with-fake-aws (:stdout "")
          (s3-manager-read-profile (lambda (p) (setq chosen p)))
          (s3-manager-test--wait
           (lambda ()
             (seq-find (lambda (m) (string-match-p "aws configure" m)) messages))
           2)))
      (should-not prompted)
      (should (eq chosen 'none))
      (should (seq-find (lambda (m) (string-match-p "aws configure" m))
                        messages)))))

(ert-deftest s3-manager-test-profile-discovery-survives-its-buffer-being-killed ()
  "The discovery runs in its own buffer, so killing the caller's loses nothing."
  (s3-manager-test--with-clean-profiles
    (let ((result 'pending)
          (caller (generate-new-buffer " *profile-caller*")))
      (s3-manager-test--with-fake-aws (:stdout "default\\nproduction\\n")
        (with-current-buffer caller
          (s3-manager--with-profiles (lambda (p) (setq result p))))
        (kill-buffer caller)
        (should (s3-manager-test--wait (lambda () (not (eq result 'pending))))))
      (should (equal result '("default" "production"))))))

(ert-deftest s3-manager-test-profile-discovery-retries-after-the-cli-cannot-start ()
  "A discovery that never starts leaves nothing waiting, so the next call tries again."
  (s3-manager-test--with-clean-profiles
    (let ((s3-manager-aws-program "/nonexistent/s3-manager-aws"))
      (condition-case nil (s3-manager--with-profiles #'ignore) (error nil)))
    (should-not s3-manager--profiles-waiting)
    (let ((result 'pending))
      (s3-manager-test--with-fake-aws (:stdout "default\\n")
        (s3-manager--with-profiles (lambda (p) (setq result p)))
        (should (s3-manager-test--wait (lambda () (not (eq result 'pending))))))
      (should (equal result '("default"))))))

(ert-deftest s3-manager-test-forget-profiles-clears-a-stuck-discovery ()
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles-waiting (list #'ignore))
    (cl-letf (((symbol-function 'message) #'ignore))
      (s3-manager-forget-profiles))
    (should-not s3-manager--profiles-waiting)
    (should-not s3-manager--profiles)))

(ert-deftest s3-manager-test-failing-profile-callback-does-not-stop-the-others ()
  "When the first waiting callback signals, the second still runs."
  (s3-manager-test--with-clean-profiles
    (s3-manager-test--with-fresh-error-buffer
      (let ((second 'pending))
        (s3-manager-test--with-fake-aws (:stdout "default\\n")
          (s3-manager--with-profiles (lambda (_) (error "First callback broke")))
          (s3-manager--with-profiles (lambda (p) (setq second p)))
          (should (s3-manager-test--wait (lambda () (not (eq second 'pending))))))
        (should (equal second '("default")))))))

(ert-deftest s3-manager-test-profile-discovery-announces-itself ()
  (s3-manager-test--with-clean-profiles
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (s3-manager-test--with-fake-aws (:stdout "default\\n")
          (s3-manager--with-profiles #'ignore)
          (should (member "S3: reading AWS profiles..." messages))
          (should (s3-manager-test--wait (lambda () s3-manager--profiles)))))
      (should (member "S3: reading AWS profiles..." messages)))))

(defun s3-manager-test--prompt-profile (profiles history)
  "Return what `s3-manager-read-profile' offers for PROFILES after HISTORY.
The result is a plist: :prompt, :default and :chosen (the callback's argument)."
  (let ((seen nil) (chosen 'none))
    (s3-manager-test--with-clean-profiles
      (setq s3-manager--profiles profiles
            s3-manager--profile-history history)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (prompt _coll _pred _req _init _hist default &rest _)
                   (setq seen (list prompt default))
                   (or default "production"))))
        (s3-manager-read-profile (lambda (p) (setq chosen p)))))
    (list :prompt (car seen) :default (cadr seen) :chosen chosen)))

(ert-deftest s3-manager-test-profile-prompt-offers-the-last-choice-as-default ()
  (let ((run (s3-manager-test--prompt-profile
              '("default" "production" "minio") '("minio" "production"))))
    (should (equal (plist-get run :default) "minio"))
    (should (string-match-p "(default minio)" (plist-get run :prompt)))))

(ert-deftest s3-manager-test-profile-prompt-falls-back-to-default-profile ()
  (let ((run (s3-manager-test--prompt-profile
              '("default" "production") '("gone"))))
    (should (equal (plist-get run :default) "default"))
    (should (string-match-p "(default default)" (plist-get run :prompt)))))

(ert-deftest s3-manager-test-profile-prompt-has-no-default-without-one ()
  (let ((run (s3-manager-test--prompt-profile '("production") nil)))
    (should-not (plist-get run :default))
    (should-not (string-match-p "(default" (plist-get run :prompt)))))

(ert-deftest s3-manager-test-empty-profile-answer-is-refused ()
  (let ((called nil))
    (s3-manager-test--with-clean-profiles
      (setq s3-manager--profiles '("default" "production"))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "")))
        (let ((err (should-error (s3-manager-read-profile
                                  (lambda (_) (setq called t)))
                                 :type 'user-error)))
          (should (string-match-p "No profile chosen" (cadr err))))))
    (should-not called)))

(ert-deftest s3-manager-test-profile-discovery-failure-is-reported ()
  (s3-manager-test--with-clean-profiles
    (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
    (let ((called nil))
      (s3-manager-test--with-fake-aws
          (:stderr "Unable to parse config file\\n" :exit 255)
        (s3-manager--with-profiles (lambda (_) (setq called t)))
        (s3-manager-test--wait (lambda () (get-buffer "*S3 Manager Error*")) 2))
      (should-not called)
      (should (get-buffer "*S3 Manager Error*"))
      (with-current-buffer "*S3 Manager Error*"
        (should (string-match-p "list-profiles" (buffer-string))))
      (kill-buffer "*S3 Manager Error*"))))


;;;; Bucket listing and the major mode

;; Built rather than written out, so the tests carry no escaped JSON.
(defconst s3-manager-test--one-bucket-json
  (json-serialize
   '((Buckets . [((Name . "media")
                  (CreationDate . "2026-08-01T00:00:00+00:00"))])))
  "A `list-buckets' response holding a single bucket.")

(defconst s3-manager-test--no-buckets-json
  (json-serialize '((Buckets . [])))
  "A `list-buckets' response for an account with no buckets.")

(defmacro s3-manager-test--in-bucket-buffer (profile &rest body)
  "Run BODY in a fresh bucket-list buffer for PROFILE, then kill it."
  (declare (indent 1))
  `(let ((buffer (s3-manager--bucket-buffer ,profile)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (kill-buffer buffer))))

(ert-deftest s3-manager-test-format-date ()
  (should (equal (s3-manager--format-date "2026-08-01T10:22:31+00:00")
                 "2026-08-01"))
  ;; Absent or malformed values must render, not signal.
  (should (equal (s3-manager--format-date nil) "-"))
  (should (equal (s3-manager--format-date "") "-"))
  (should (equal (s3-manager--format-date "2026-08") "-")))

(ert-deftest s3-manager-test-format-datetime ()
  (should (equal (s3-manager--format-datetime "2026-08-01T10:22:31+00:00")
                 "2026-08-01 10:22:31"))
  ;; Absent or malformed values must render, not signal.
  (should (equal (s3-manager--format-datetime nil) "-"))
  (should (equal (s3-manager--format-datetime "") "-"))
  (should (equal (s3-manager--format-datetime "2026-08-01T10:22") "-")))

(ert-deftest s3-manager-test-buffer-name ()
  (should (equal (s3-manager--buffer-name "production") "*s3: production*"))
  (should (equal (s3-manager--buffer-name "production" "media")
                 "*s3: production/media*"))
  (should (equal (s3-manager--buffer-name nil) "*s3: default*")))

(ert-deftest s3-manager-test-render-buckets-from-fixture ()
  "The recorded response renders in order, with names as entry ids."
  (with-temp-buffer
    (s3-manager-mode)
    (setq tabulated-list-format s3-manager--bucket-list-format)
    (tabulated-list-init-header)
    (s3-manager--render-buckets (s3-manager-test--json "list-buckets.json"))
    (should (equal (mapcar #'car tabulated-list-entries) '("media" "backups")))
    ;; Created first, Name last: see `s3-manager--bucket-list-format'.
    (should (equal (aref (cadr (assoc "media" tabulated-list-entries)) 0)
                   "2026-08-01"))
    (should (equal (aref (cadr (assoc "media" tabulated-list-entries)) 1)
                   "media"))
    ;; and it actually painted
    (should (string-match-p "media" (buffer-string)))
    (should (string-match-p "backups" (buffer-string)))))

(ert-deftest s3-manager-test-render-buckets-empty ()
  "An account with no buckets renders empty rather than signalling."
  (with-temp-buffer
    (s3-manager-mode)
    (setq tabulated-list-format s3-manager--bucket-list-format)
    (tabulated-list-init-header)
    (s3-manager--render-buckets nil)
    (should (null tabulated-list-entries))
    (should (string-match-p "empty" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-bucket-buffer-end-to-end ()
  "A live-shaped round trip: request, render, header line, status."
  (s3-manager-test--with-fake-aws
      (:stdout s3-manager-test--one-bucket-json)
    (s3-manager-test--in-bucket-buffer "production"
      (should (derived-mode-p 's3-manager-mode))
      (should (equal s3-manager--profile "production"))
      (should (null s3-manager--bucket))
      (should (equal s3-manager--prefix ""))
      ;; The fetch is asynchronous, so it is still loading right now.
      (should (eq s3-manager--status 'loading))
      (should (string-match-p "loading" (s3-manager-test--header)))
      (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
      (should (equal (mapcar #'car tabulated-list-entries) '("media")))
      (should (string-match-p "1 bucket" (s3-manager-test--header)))
      (should (string-match-p "production" (s3-manager-test--header))))))

(ert-deftest s3-manager-test-bucket-buffer-is-named-per-profile ()
  (s3-manager-test--with-fake-aws (:stdout s3-manager-test--no-buckets-json)
    (s3-manager-test--in-bucket-buffer "staging"
      (should (equal (buffer-name) "*s3: staging*"))
      (should (s3-manager-test--wait (lambda () (null s3-manager--status)))))))

(ert-deftest s3-manager-test-bucket-listing-argv ()
  "The listing must ask for JSON and carry the chosen profile."
  (let ((argv-file (make-temp-file "s3-buckets-argv")))
    (unwind-protect
        (s3-manager-test--with-fake-aws
            (:stdout s3-manager-test--no-buckets-json :argv-file argv-file)
          (s3-manager-test--in-bucket-buffer "production"
            (should (s3-manager-test--wait
                     (lambda () (null s3-manager--status)))))
          (should (equal (with-temp-buffer
                           (insert-file-contents argv-file)
                           (split-string (buffer-string) "\n" t))
                         '("--profile" "production"
                           "--no-cli-pager" "--no-cli-auto-prompt"
                           "s3api" "list-buckets" "--output" "json"))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-bucket-listing-error-sets-status ()
  "A failure must leave the buffer usable and say so, not throw."
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
  (s3-manager-test--with-fake-aws
      (:stderr "\\nAn error occurred (AccessDenied) when calling the ListBuckets operation: nope\\n"
       :exit 254)
    (s3-manager-test--in-bucket-buffer "production"
      (should (s3-manager-test--wait (lambda () (eq s3-manager--status 'error))))
      (should (string-match-p "failed" (s3-manager-test--header)))
      (should (get-buffer "*S3 Manager Error*"))
      (with-current-buffer "*S3 Manager Error*"
        (should (string-match-p "AccessDenied" (buffer-string))))))
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*")))

(ert-deftest s3-manager-test-refresh-refetches ()
  "`g' goes through `revert-buffer' and must issue a new request."
  (let ((calls 0))
    (s3-manager-test--with-fake-aws (:stdout s3-manager-test--no-buckets-json)
      (cl-letf* ((original (symbol-function 's3-manager--aws-async))
                 ((symbol-function 's3-manager--aws-async)
                  (lambda (&rest args) (cl-incf calls) (apply original args))))
        (s3-manager-test--in-bucket-buffer "production"
          (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
          (should (= calls 1))
          ;; `g' is bound by `special-mode' to `revert-buffer', which this
          ;; mode redirects; exercise that path rather than calling reload.
          (revert-buffer)
          (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
          (should (= calls 2)))))))

(ert-deftest s3-manager-test-revert-function-is-replaced ()
  "The parent mode's synchronous revert would never re-fetch."
  (with-temp-buffer
    (s3-manager-mode)
    (should (eq revert-buffer-function #'s3-manager--revert))
    ;; `revert-buffer' supplies three arguments; accepting fewer breaks `g'.
    (should (equal (func-arity #'s3-manager--revert) '(0 . 3)))))

(ert-deftest s3-manager-test-column-titles-are-visible ()
  "The column titles must survive this mode using the header line.

`tabulated-list-init-header' installs them into `header-line-format',
which is where the profile and s3:// path go, so the titles are rendered
into the buffer instead.  Asserting only on `header-line-format' hid
their loss entirely."
  (with-temp-buffer
    (s3-manager-mode)
    (setq tabulated-list-format s3-manager--bucket-list-format)
    (tabulated-list-init-header)
    (s3-manager--render-buckets (s3-manager-test--json "list-buckets.json"))
    (should (null tabulated-list-use-header-line))
    (let ((first-line (car (split-string (buffer-string) "\n"))))
      (should (string-match-p "Name" first-line))
      (should (string-match-p "Created" first-line)))
    ;; and the S3 context still owns the header line
    (should (string-match-p "buckets" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-mode-reserves-a-mark-column ()
  "`tabulated-list-put-tag' silently does nothing when padding is 0."
  (with-temp-buffer
    (s3-manager-mode)
    (should (= tabulated-list-padding 2))))

(ert-deftest s3-manager-test-mode-cancels-on-kill ()
  "Killing a buffer mid-request must not orphan the process.
With :noquery t, Emacs would not even prompt about it at exit."
  (let ((buffer nil) (proc nil))
    (s3-manager-test--with-fake-aws (:stdout s3-manager-test--no-buckets-json :delay "5")
      (setq buffer (s3-manager--bucket-buffer "production"))
      (with-current-buffer buffer (setq proc s3-manager--process))
      (should (process-live-p proc))
      (kill-buffer buffer)
      (should-not (process-live-p proc)))))

(ert-deftest s3-manager-test-stale-listing-is-not-rendered ()
  "A response for a superseded request must not paint over a newer one."
  (s3-manager-test--with-fake-aws (:stdout s3-manager-test--no-buckets-json :delay "0.3")
    (let ((buffer (s3-manager--bucket-buffer "production")))
      (unwind-protect
          (with-current-buffer buffer
            (let ((first-process s3-manager--process))
              ;; Refresh before the first response lands.
              (s3-manager--reload)
              (should-not (eq s3-manager--process first-process))
              (should (s3-manager-test--wait
                       (lambda () (null s3-manager--status))))
              ;; One render, from the surviving request.
              (should (null tabulated-list-entries))))
        (kill-buffer buffer)))))

(ert-deftest s3-manager-test-refresh-outside-an-s3-buffer ()
  (with-temp-buffer
    (should-error (s3-manager-refresh) :type 'user-error)))

(ert-deftest s3-manager-test-entry-point-checks-the-cli ()
  "`s3-manager' must fail cleanly when the CLI is unusable."
  (let ((s3-manager--cli-version nil)
        (s3-manager-aws-program "s3-manager-no-such-program"))
    (should-error (s3-manager) :type 'user-error)))


;;;; Object listing

(ert-deftest s3-manager-test-strip-prefix ()
  (should (equal (s3-manager--strip-prefix "videos/2026/" "videos/") "2026/"))
  (should (equal (s3-manager--strip-prefix "README.md" "") "README.md"))
  (should (equal (s3-manager--strip-prefix "README.md" nil) "README.md"))
  ;; A key that does not start with the prefix is left alone.
  (should (equal (s3-manager--strip-prefix "other/x" "videos/") "other/x")))

(ert-deftest s3-manager-test-parent-prefix ()
  (should (equal (s3-manager--parent-prefix "videos/2026/") "videos/"))
  (should (equal (s3-manager--parent-prefix "videos/") ""))
  (should (equal (s3-manager--parent-prefix "") ""))
  (should (equal (s3-manager--parent-prefix "a/b/c/") "a/b/")))

(ert-deftest s3-manager-test-parent-prefix-keeps-newlines-and-stops-at-the-root ()
  "Newlines are ordinary characters in a prefix, and the root has no parent."
  (should (equal (s3-manager--parent-prefix "") ""))
  (should (equal (s3-manager--parent-prefix "a/") ""))
  (should (equal (s3-manager--parent-prefix "a/b/") "a/"))
  (should (equal (s3-manager--parent-prefix "a/b\nc/d/") "a/b\nc/"))
  (should (equal (s3-manager--parent-prefix "/") "")))

(ert-deftest s3-manager-test-entries-from-root-listing ()
  "CommonPrefixes become directories, Contents become objects."
  (let ((entries (s3-manager--entries-from-listing
                  (s3-manager-test--json "list-objects-root.json") "")))
    (should (= (length entries) 3))
    (should (equal (mapcar #'s3-manager-entry-display-name entries)
                   '("images/" "videos/" "README.md")))
    (should (equal (mapcar #'s3-manager-entry-type entries)
                   '(directory directory object)))
    (let ((readme (nth 2 entries)))
      (should (equal (s3-manager-entry-key readme) "README.md"))
      (should (= (s3-manager-entry-size readme) 1234))
      (should (equal (s3-manager-entry-storage-class readme) "STANDARD")))))

(ert-deftest s3-manager-test-entries-strip-the-parent-prefix ()
  (let ((entries (s3-manager--entries-from-listing
                  (s3-manager-test--json "list-objects-nested.json") "videos/")))
    (should (member "2026/" (mapcar #'s3-manager-entry-display-name entries)))
    (should (member "old.mp4" (mapcar #'s3-manager-entry-display-name entries)))
    ;; Keys stay absolute even though the displayed names are relative.
    (should (member "videos/old.mp4" (mapcar #'s3-manager-entry-key entries)))))

(ert-deftest s3-manager-test-directory-marker-is-dropped ()
  "A zero-byte object whose key IS the prefix must not become a row.

The S3 console and several compatible servers create these; left in,
every directory shows a phantom blank-named file inside itself."
  (let* ((entries (s3-manager--entries-from-listing
                   (s3-manager-test--json "list-objects-nested.json") "videos/"))
         (names (mapcar #'s3-manager-entry-display-name entries)))
    (should-not (member "" names))
    (should-not (member "videos/" (mapcar #'s3-manager-entry-key
                                          (seq-filter
                                           (lambda (e)
                                             (eq (s3-manager-entry-type e)
                                                 'object))
                                           entries))))
    (should (= (length entries) 2))))

(ert-deftest s3-manager-test-entries-from-empty-listing ()
  "Contents and CommonPrefixes are absent, not empty, when nothing matches."
  (let ((response (s3-manager-test--json "list-objects-empty.json")))
    (should (null (alist-get 'Contents response)))
    (should (null (alist-get 'CommonPrefixes response)))
    (should (null (s3-manager--entries-from-listing response "zzz/")))))

(ert-deftest s3-manager-test-count-pluralises-by-number ()
  (should (equal (s3-manager--count 1 "object") "1 object"))
  (should (equal (s3-manager--count 0 "object") "0 objects"))
  (should (equal (s3-manager--count 2 "object") "2 objects"))
  (should (equal (s3-manager--count 1 "directory" "directories") "1 directory"))
  (should (equal (s3-manager--count 2 "directory" "directories") "2 directories")))

(ert-deftest s3-manager-test-key-targets-run-from-the-parent-to-the-root ()
  "Each level above a key, nearest first, as (BUCKET PREFIX CHILD); CHILD is the full key."
  (should (equal (s3-manager--key-targets "bk" "a/b/c.txt")
                 '(("bk" "a/b/" "a/b/c.txt") ("bk" "a/" "a/b/") ("bk" "" "a/"))))
  (should (null (s3-manager--key-targets "bk" ""))))

(ert-deftest s3-manager-test-do-listings-beneath-reaches-the-subtree-only ()
  "With BENEATH, listings under the prefix are visited; a sibling sharing
its first characters, such as ab/ for a/, is not."
  (let ((buffers
         (mapcar (lambda (prefix)
                   (let ((buffer (generate-new-buffer "*s3 dolist*")))
                     (with-current-buffer buffer
                       (s3-manager-mode)
                       (setq s3-manager--profile "p"
                             s3-manager--bucket "bk"
                             s3-manager--prefix prefix))
                     buffer))
                 '("a/" "a/deep/" "ab/" "z/")))
        (seen nil))
    (unwind-protect
        (progn
          (s3-manager--do-listings "p" "bk" "a/"
                                   (lambda () (push s3-manager--prefix seen))
                                   t)
          (should (equal (sort seen #'string<) '("a/" "a/deep/")))
          (setq seen nil)
          (s3-manager--do-listings "p" "bk" "a/"
                                   (lambda () (push s3-manager--prefix seen)))
          (should (equal seen '("a/"))))
      (mapc #'kill-buffer buffers))))

(ert-deftest s3-manager-test-format-size ()
  (should (equal (s3-manager--format-size 0) "0 B"))
  (should (equal (s3-manager--format-size 1234) "1.2 KiB"))
  (should (equal (s3-manager--format-size 1932735283) "1.8 GiB"))
  ;; Directories carry no size.
  (should (equal (s3-manager--format-size nil) "-")))

(ert-deftest s3-manager-test-name-is-the-last-column ()
  "The variable-width column must come last in both layouts.

`tabulated-list' does not truncate, so a value wider than its column
pushes every column after it out of alignment.  Names are the only
unbounded field -- S3 keys are long and bucket names run to 63
characters -- so with them last an overlong one can only run off the
right-hand end."
  (dolist (format (list s3-manager--object-list-format
                        s3-manager--bucket-list-format))
    (let ((titles (mapcar #'car (append format nil))))
      (should (equal (car (last titles)) "Name"))
      ;; Every column before it is a fixed-width field.
      (should-not (member "Name" (butlast titles)))))
  ;; And the rows agree with the headers.
  (let ((row (s3-manager--entry-row
              (s3-manager-entry--create :type 'object :key "a/long-name.bin"
                                        :display-name "long-name.bin"
                                        :size 2048
                                        :last-modified "2026-09-01T00:00:00+00:00"))))
    (should (equal (aref (cadr row) 0) "2 KiB"))
    (should (equal (aref (cadr row) 1) "2026-09-01 00:00:00"))
    (should (equal (aref (cadr row) 2) "long-name.bin"))))

(ert-deftest s3-manager-test-a-long-name-cannot-misalign-a-row ()
  "A name far wider than its column leaves the other fields in place."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media" s3-manager--prefix "")
    (setq tabulated-list-format s3-manager--object-list-format)
    (tabulated-list-init-header)
    (setq tabulated-list-entries
          (mapcar #'s3-manager--entry-row
                  (list (s3-manager-entry--create
                         :type 'object :key "short.txt" :display-name "short.txt"
                         :size 10 :last-modified "2026-09-01T00:00:00+00:00")
                        (s3-manager-entry--create
                         :type 'object
                         :key (concat (make-string 120 ?x) ".bin")
                         :display-name (concat (make-string 120 ?x) ".bin")
                         :size 20 :last-modified "2026-09-02T00:00:00+00:00"))))
    (tabulated-list-print)
    ;; Both dates start at the same column, whatever the name lengths.
    (goto-char (point-min))
    (let (date-columns)
      (while (not (eobp))
        (when (tabulated-list-get-id)
          (let ((line (buffer-substring (line-beginning-position)
                                        (line-end-position))))
            (push (string-match "2026-09-0" line) date-columns)))
        (forward-line 1))
      (should (= 2 (length date-columns)))
      (should (apply #'= date-columns)))))

(ert-deftest s3-manager-test-sorters-put-directories-first ()
  "Directories lead under every column, as in Dired."
  (let* ((entries (s3-manager--entries-from-listing
                   (s3-manager-test--json "list-objects-root.json") ""))
         (rows (mapcar #'s3-manager--entry-row entries)))
    (dolist (sorter (list #'s3-manager--sort-by-name
                          #'s3-manager--sort-by-size
                          #'s3-manager--sort-by-time))
      (let ((sorted (sort (copy-sequence rows) sorter)))
        (should (equal (mapcar (lambda (row)
                                 (s3-manager-entry-type (car row)))
                               sorted)
                       '(directory directory object)))))))

(ert-deftest s3-manager-test-directories-lead-under-any-reversed-column ()
  "Directories still lead when any column's sort is reversed.
Reversing a column makes `tabulated-list-mode' call the sorter with its
two arguments swapped, which -- unguarded -- flips the directory-first
ranking along with the column being sorted."
  (dolist (column '("Name" "Size" "Modified (UTC)"))
    (with-temp-buffer
      (s3-manager-mode)
      (setq tabulated-list-format s3-manager--object-list-format)
      (tabulated-list-init-header)
      (setq tabulated-list-entries
            (mapcar #'s3-manager--entry-row
                    (list (s3-manager-entry--create
                           :type 'object :key "old.txt" :display-name "old.txt"
                           :size 10 :last-modified "2026-09-01T00:00:00+00:00")
                          (s3-manager-entry--create
                           :type 'directory :key "sub/" :display-name "sub/")
                          (s3-manager-entry--create
                           :type 'object :key "new.txt" :display-name "new.txt"
                           :size 20 :last-modified "2026-09-05T00:00:00+00:00"))))
      (setq tabulated-list-sort-key (cons column t))
      (tabulated-list-print)
      (goto-char (point-min))
      (let (order)
        (while (not (eobp))
          (when (tabulated-list-get-id)
            (push (s3-manager-entry-type (tabulated-list-get-id)) order))
          (forward-line 1))
        (should (equal (car (nreverse order)) 'directory))))))

(ert-deftest s3-manager-test-size-sorts-numerically ()
  "The displayed size is a string in which \"9 B\" follows \"1.8 GiB\"."
  (let* ((small (s3-manager-entry--create :type 'object :key "a" :size 9))
         (large (s3-manager-entry--create :type 'object :key "b"
                                          :size 1932735283))
         (rows (list (s3-manager--entry-row large)
                     (s3-manager--entry-row small))))
    (should (equal (mapcar (lambda (row) (s3-manager-entry-size (car row)))
                           (sort rows #'s3-manager--sort-by-size))
                   '(9 1932735283)))
    ;; The lexicographic order the default sorter would have produced.
    (should (string< "1.8 GiB" "9 B"))))

(ert-deftest s3-manager-test-directory-entries-are-structurally-equal ()
  "Point restoration on `^' depends on a synthesized entry matching.

The entry is rebuilt rather than remembered when there is no history, so
it must compare `equal' to the row parsed from the listing.  Adding a
slot that a real entry fills and a synthetic one does not would break
this silently."
  (let* ((parsed (car (s3-manager--entries-from-listing
                       (s3-manager-test--json "list-objects-nested.json")
                       "videos/")))
         (synthetic (s3-manager--directory-entry "videos/2026/" "videos/")))
    (should (equal (s3-manager-entry-key parsed) "videos/2026/"))
    (should (equal parsed synthetic))
    (should-not (eq parsed synthetic))))

(ert-deftest s3-manager-test-list-objects-argv ()
  "The prefix is omitted at the root, and both paging flags are equal."
  (let ((s3-manager-page-size 1000))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--bucket "media"
            s3-manager--prefix "")
      (let ((argv (s3-manager--list-objects-args)))
        (should (equal (seq-take argv 2) '("s3api" "list-objects-v2")))
        (should (equal (s3-manager-test--parameters argv)
                       '((Bucket . "media") (Delimiter . "/") (MaxKeys . 1000))))
        (should (equal (last argv 3) '("--no-paginate" "--output" "json"))))
      (setq s3-manager--prefix "videos/2026/")
      (should (equal (s3-manager-test--parameters (s3-manager--list-objects-args))
                     '((Bucket . "media") (Prefix . "videos/2026/")
                       (Delimiter . "/") (MaxKeys . 1000)))))))

(ert-deftest s3-manager-test-listing-never-uses-max-items ()
  "`--max-items' drops CommonPrefixes from a truncated listing.

It counts only the primary result key, so a listing cut by it reports
zero prefixes and resuming never recovers them: every directory
disappears.  The raw API is used instead, where MaxKeys covers objects
and prefixes together."
  (let ((s3-manager-page-size 250))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--bucket "media"
            s3-manager--prefix "")
      (let* ((args (s3-manager--list-objects-args "TOK"))
             (params (s3-manager-test--parameters args)))
        (should-not (member "--max-items" args))
        (should-not (member "--page-size" args))
        (should-not (member "--starting-token" args))
        (should (member "--no-paginate" args))
        (should (equal (alist-get 'MaxKeys params) 250))
        (should (equal (alist-get 'ContinuationToken params) "TOK"))))))

(ert-deftest s3-manager-test-truncated-listing-is-flagged ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media" s3-manager--prefix "")
    (setq tabulated-list-format s3-manager--object-list-format)
    (tabulated-list-init-header)
    (s3-manager-test--render
     (s3-manager-test--json "list-objects-truncated.json"))
    (should s3-manager--next-token)
    (should (string-match-p "for more" (s3-manager-test--header)))))


;;;; Navigation

(ert-deftest s3-manager-test-descend-and-ascend ()
  "RET into a prefix and `^' back out, with point restored."
  (s3-manager-test--with-fake-aws
      (:stdout (s3-manager-test--fixture "list-objects-root.json"))
    (let ((buffer (s3-manager--object-buffer "production" "media" "")))
      (unwind-protect
          (with-current-buffer buffer
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (should (equal (buffer-name) "*s3: production/media*"))
            (should (equal s3-manager--prefix ""))
            ;; Move to the "videos/" row and enter it.
            (s3-manager--goto-entry
             (s3-manager--directory-entry "videos/" ""))
            (should (equal (s3-manager-entry-key (tabulated-list-get-id))
                           "videos/"))
            (s3-manager-open)
            (should (equal s3-manager--prefix "videos/"))
            (should (equal (caar s3-manager--history) ""))
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            ;; And back up, landing on the row we came from.
            (s3-manager-up)
            (should (equal s3-manager--prefix ""))
            (should (null s3-manager--history))
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (should (equal (s3-manager-entry-key (tabulated-list-get-id))
                           "videos/")))
        (kill-buffer buffer)))))

(ert-deftest s3-manager-test-ascend-without-history ()
  "Arriving somewhere without descending still restores point.
The entry to land on is synthesized, which only works because struct
equality is structural."
  (s3-manager-test--with-fake-aws
      (:stdout (s3-manager-test--fixture "list-objects-root.json"))
    (let ((buffer (s3-manager--object-buffer "production" "media" "videos/")))
      (unwind-protect
          (with-current-buffer buffer
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (should (null s3-manager--history))
            (s3-manager-up)
            (should (equal s3-manager--prefix ""))
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (should (equal (s3-manager-entry-key (tabulated-list-get-id))
                           "videos/")))
        (kill-buffer buffer)))))

(ert-deftest s3-manager-test-up-from-root-returns-to-buckets ()
  (s3-manager-test--with-fake-aws (:stdout s3-manager-test--one-bucket-json)
    (let ((objects (s3-manager--object-buffer "production" "media" "")))
      (unwind-protect
          (with-current-buffer objects
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (s3-manager-up)
            (let ((buckets (get-buffer "*s3: production*")))
              (should buckets)
              (with-current-buffer buckets
                (should (null s3-manager--bucket))
                (should (s3-manager-test--wait
                         (lambda () (null s3-manager--status))))
                ;; Point lands on the bucket just left, when it is listed.
                (should (equal (tabulated-list-get-id) "media")))
              (kill-buffer buckets)))
        (kill-buffer objects)))))

(ert-deftest s3-manager-test-object-buffer-defaults-to-newest-first ()
  "A fresh object listing opens sorted by Modified, newest first."
  (s3-manager-test--with-fake-aws
      (:stdout (concat "{\"CommonPrefixes\":[{\"Prefix\":\"sub/\"}],"
                       "\"Contents\":["
                       "{\"Key\":\"old.txt\","
                       "\"LastModified\":\"2026-09-01T00:00:00+00:00\","
                       "\"Size\":10,\"StorageClass\":\"STANDARD\"},"
                       "{\"Key\":\"new.txt\","
                       "\"LastModified\":\"2026-09-05T00:00:00+00:00\","
                       "\"Size\":20,\"StorageClass\":\"STANDARD\"}],"
                       "\"Prefix\":\"\"}"))
    (let ((buffer (s3-manager--object-buffer "production" "media" "")))
      (unwind-protect
          (with-current-buffer buffer
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (should (equal tabulated-list-sort-key '("Modified (UTC)" . t)))
            (goto-char (point-min))
            (let (order)
              (while (not (eobp))
                (when (tabulated-list-get-id)
                  (push (s3-manager-entry-key (tabulated-list-get-id)) order))
                (forward-line 1))
              ;; Directory first, then objects newest first.
              (should (equal (nreverse order) '("sub/" "new.txt" "old.txt")))))
        (kill-buffer buffer)))))

(ert-deftest s3-manager-test-bucket-buffer-still-defaults-to-name ()
  "The bucket list is unaffected: it still opens sorted by Name, ascending."
  (s3-manager-test--with-fake-aws (:stdout s3-manager-test--one-bucket-json)
    (let ((buffer (s3-manager--bucket-buffer "production")))
      (unwind-protect
          (with-current-buffer buffer
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (should (equal tabulated-list-sort-key '("Name" . nil))))
        (kill-buffer buffer)))))

(ert-deftest s3-manager-test-up-from-the-bucket-list-refuses ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket nil)
    (should-error (s3-manager-up) :type 'user-error)))

(ert-deftest s3-manager-test-open-a-bucket ()
  "RET in the bucket list opens that bucket's object buffer."
  (s3-manager-test--with-fake-aws
      (:stdout (s3-manager-test--fixture "list-objects-root.json"))
    (let ((buckets (get-buffer-create "*s3: production*")))
      (unwind-protect
          (with-current-buffer buckets
            (s3-manager-mode)
            (setq s3-manager--profile "production" s3-manager--bucket nil)
            (setq tabulated-list-format s3-manager--bucket-list-format)
            (tabulated-list-init-header)
            (s3-manager--render-buckets
             (s3-manager-test--json "list-buckets.json"))
            (goto-char (point-min))
            (s3-manager--goto-entry "media")
            (s3-manager-open)
            (let ((objects (get-buffer "*s3: production/media*")))
              (should objects)
              (with-current-buffer objects
                (should (equal s3-manager--bucket "media"))
                (should (equal s3-manager--prefix ""))
                (should (s3-manager-test--wait
                         (lambda () (null s3-manager--status)))))
              (kill-buffer objects)))
        (kill-buffer buckets)))))

(ert-deftest s3-manager-test-entry-at-point-refuses-empty-rows ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq tabulated-list-format s3-manager--object-list-format)
    (tabulated-list-init-header)
    (setq tabulated-list-entries nil)
    (tabulated-list-print)
    (should-error (s3-manager--entry-at-point) :type 'user-error)))

(ert-deftest s3-manager-test-object-buffer-is-reused-across-prefixes ()
  "One buffer per bucket, not one per prefix."
  (s3-manager-test--with-fake-aws
      (:stdout (s3-manager-test--fixture "list-objects-root.json"))
    (let ((buffer (s3-manager--object-buffer "production" "media" "")))
      (unwind-protect
          (with-current-buffer buffer
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (s3-manager--goto-entry (s3-manager--directory-entry "videos/" ""))
            (s3-manager-open)
            (should (s3-manager-test--wait (lambda () (null s3-manager--status))))
            (should (eq (current-buffer) buffer))
            (should (= 1 (length (seq-filter
                                  (lambda (b)
                                    (string-prefix-p "*s3: production/"
                                                     (buffer-name b)))
                                  (buffer-list))))))
        (kill-buffer buffer)))))


(ert-deftest s3-manager-test-open-reuses-the-window ()
  "Entering a bucket must reuse the window, as `dired-find-file' does.
`pop-to-buffer' splits a single-window frame, which is how this first
shipped: the bucket list stayed on screen beside the bucket just entered,
and no Emacs file browser behaves that way."
  (s3-manager-test--with-fake-aws
      (:stdout s3-manager-test--one-bucket-json)
    (let ((bucket-buf (s3-manager--bucket-buffer "production"))
          (object-buf nil))
      (unwind-protect
          (progn
            (with-current-buffer bucket-buf
              (should (s3-manager-test--wait
                       (lambda ()
                         (and (null s3-manager--status)
                              tabulated-list-entries)))))
            (delete-other-windows)
            (switch-to-buffer bucket-buf)
            (should (= 1 (length (window-list))))
            (with-current-buffer bucket-buf
              (goto-char (point-min))
              ;; Row one is the column-title line: this mode renders it in
              ;; the buffer rather than the header line.
              (forward-line 1)
              (should (equal (tabulated-list-get-id) "media"))
              (s3-manager-open))
            (setq object-buf (get-buffer "*s3: production/media*"))
            (should (bufferp object-buf))
            (should (= 1 (length (window-list))))
            (should (eq (window-buffer (selected-window)) object-buf)))
        (when (buffer-live-p bucket-buf) (kill-buffer bucket-buf))
        (when (and object-buf (buffer-live-p object-buf))
          (kill-buffer object-buf))))))


;;;; Cache

(defmacro s3-manager-test--with-clean-cache (&rest body)
  "Run BODY against an empty listing cache."
  (declare (indent 0))
  `(let ((s3-manager--cache (make-hash-table :test #'equal))
         (s3-manager-cache-max-entries 200))
     ,@body))

(ert-deftest s3-manager-test-cache-key-includes-the-endpoint ()
  "The same bucket name on two endpoints is two different buckets."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--profile "p" s3-manager--bucket "media"
          s3-manager--prefix "x/")
    (let ((aws (let ((s3-manager-endpoint-url nil)
                     (s3-manager-endpoint-alist nil))
                 (s3-manager--cache-key)))
          (minio (let ((s3-manager-endpoint-url "https://minio.example.com")
                       (s3-manager-endpoint-alist nil))
                   (s3-manager--cache-key))))
      (should-not (equal aws minio))
      (should (equal aws '("p" nil "media" "x/"))))))

(ert-deftest s3-manager-test-cache-key-for-another-bucket ()
  "A copy invalidates a listing of a bucket this buffer is not showing."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--profile "p" s3-manager--bucket "media"
          s3-manager--prefix "x/")
    (let ((s3-manager-endpoint-url nil)
          (s3-manager-endpoint-alist nil))
      (should (equal (s3-manager--cache-key-for "p" "backup" "y/")
                     '("p" nil "backup" "y/")))
      ;; The buffer-local form is the same shape, so a key built either way
      ;; finds the same entry.
      (should (equal (s3-manager--cache-key)
                     (s3-manager--cache-key-for "p" "media" "x/"))))))

(ert-deftest s3-manager-test-cache-roundtrip-and-invalidate ()
  (s3-manager-test--with-clean-cache
    (let ((key '("p" nil "media" "")))
      (should (null (s3-manager--cache-get key)))
      (s3-manager--cache-put key '(entry) "tok")
      (let ((page (s3-manager--cache-get key)))
        (should (equal (s3-manager-page-entries page) '(entry)))
        (should (equal (s3-manager-page-next-token page) "tok"))
        (should (= 1 (s3-manager-page-pages page))))
      (s3-manager--cache-invalidate key)
      (should (null (s3-manager--cache-get key))))))

(ert-deftest s3-manager-test-cache-purge-whole-bucket ()
  (s3-manager-test--with-clean-cache
    (dolist (prefix '("" "a/" "a/b/" "c/"))
      (s3-manager--cache-put (list "p" nil "media" prefix) nil nil nil))
    (s3-manager--cache-put '("p" nil "other" "") nil nil nil)
    (s3-manager--cache-put '("q" nil "media" "") nil nil nil)
    (should (= 4 (s3-manager--cache-purge "p" "media")))
    ;; Other buckets and other profiles are untouched.
    (should (s3-manager--cache-get '("p" nil "other" "")))
    (should (s3-manager--cache-get '("q" nil "media" "")))))

(ert-deftest s3-manager-test-cache-purge-under-a-prefix ()
  "A recursive change invalidates a prefix and everything beneath it."
  (s3-manager-test--with-clean-cache
    (dolist (prefix '("" "a/" "a/b/" "a/b/c/" "ab/" "z/"))
      (s3-manager--cache-put (list "p" nil "media" prefix) nil nil nil))
    (should (= 3 (s3-manager--cache-purge "p" "media" "a/")))
    (should (null (s3-manager--cache-get '("p" nil "media" "a/"))))
    (should (null (s3-manager--cache-get '("p" nil "media" "a/b/c/"))))
    ;; "ab/" merely starts with "a", it is not under "a/".
    (should (s3-manager--cache-get '("p" nil "media" "ab/")))
    (should (s3-manager--cache-get '("p" nil "media" "")))
    (should (s3-manager--cache-get '("p" nil "media" "z/")))))

(ert-deftest s3-manager-test-cache-is-capped ()
  "A deep walk must not retain listings without bound."
  (let ((s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-cache-max-entries 3))
    (dotimes (i 10)
      (s3-manager--cache-put (list "p" nil "media" (format "%d/" i))
                             nil nil nil))
    (should (<= (hash-table-count s3-manager--cache) 3))
    ;; The most recent survive; the earliest are gone.
    (should (s3-manager--cache-get '("p" nil "media" "9/")))
    (should (null (s3-manager--cache-get '("p" nil "media" "0/"))))))

(ert-deftest s3-manager-test-clear-cache-command ()
  (s3-manager-test--with-clean-cache
    (s3-manager--cache-put '("p" nil "media" "") nil nil nil)
    (let ((messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (s3-manager-clear-cache))
      (should (zerop (hash-table-count s3-manager--cache))))))

(ert-deftest s3-manager-test-navigation-uses-the-cache ()
  "Descending and coming back must not re-issue a request."
  (s3-manager-test--with-clean-cache
    (let ((calls 0))
      (s3-manager-test--with-fake-aws
          (:stdout (s3-manager-test--fixture "list-objects-root.json"))
        (cl-letf* ((original (symbol-function 's3-manager--aws-async))
                   ((symbol-function 's3-manager--aws-async)
                    (lambda (&rest args) (cl-incf calls) (apply original args))))
          (let ((buffer (s3-manager--object-buffer "production" "media" "")))
            (unwind-protect
                (with-current-buffer buffer
                  (should (s3-manager-test--wait
                           (lambda () (null s3-manager--status))))
                  (should (= calls 1))
                  (s3-manager--goto-entry
                   (s3-manager--directory-entry "videos/" ""))
                  (s3-manager-open)
                  (should (s3-manager-test--wait
                           (lambda () (null s3-manager--status))))
                  (should (= calls 2))
                  ;; Back to a prefix already seen: served from cache, and
                  ;; synchronously, so no event loop is pumped at all.
                  (s3-manager-up)
                  (should (null s3-manager--status))
                  (should (= calls 2))
                  (should (equal s3-manager--prefix ""))
                  (should (equal (s3-manager-entry-key (tabulated-list-get-id))
                                 "videos/")))
              (kill-buffer buffer))))))))

(ert-deftest s3-manager-test-refresh-bypasses-the-cache ()
  "`g' means the cached copy is not to be trusted."
  (s3-manager-test--with-clean-cache
    (let ((calls 0))
      (s3-manager-test--with-fake-aws
          (:stdout (s3-manager-test--fixture "list-objects-root.json"))
        (cl-letf* ((original (symbol-function 's3-manager--aws-async))
                   ((symbol-function 's3-manager--aws-async)
                    (lambda (&rest args) (cl-incf calls) (apply original args))))
          (let ((buffer (s3-manager--object-buffer "production" "media" "")))
            (unwind-protect
                (with-current-buffer buffer
                  (should (s3-manager-test--wait
                           (lambda () (null s3-manager--status))))
                  (should (= calls 1))
                  (s3-manager-refresh)
                  (should (s3-manager-test--wait
                           (lambda () (null s3-manager--status))))
                  (should (= calls 2)))
              (kill-buffer buffer))))))))

(ert-deftest s3-manager-test-refresh-with-prefix-arg-purges-the-bucket ()
  (s3-manager-test--with-clean-cache
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "media"
            s3-manager--prefix "a/")
      (dolist (prefix '("" "a/" "b/"))
        (s3-manager--cache-put (list "p" nil "media" prefix) nil nil nil))
      (cl-letf (((symbol-function 's3-manager--reload) #'ignore)
                ((symbol-function 'message) #'ignore))
        ;; Without the argument only this prefix goes.
        (s3-manager-refresh)
        (should (= 2 (hash-table-count s3-manager--cache)))
        ;; With it, the whole bucket does.
        (s3-manager-refresh t)
        (should (zerop (hash-table-count s3-manager--cache)))))))


;;;; Pagination

(ert-deftest s3-manager-test-continuation-token-argv ()
  (let ((s3-manager-page-size 1000))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--bucket "media" s3-manager--prefix "")
      (let ((params (s3-manager-test--parameters
                     (s3-manager--list-objects-args "TOKEN123"))))
        (should (equal (alist-get 'ContinuationToken params) "TOKEN123"))
        (should (equal (alist-get 'MaxKeys params) 1000)))
      ;; Absent when there is nothing to resume from.
      (should-not (alist-get 'ContinuationToken
                             (s3-manager-test--parameters
                              (s3-manager--list-objects-args)))))))

(ert-deftest s3-manager-test-render-truncated-caches-the-token ()
  "A partly-loaded prefix resumes rather than restarting."
  (s3-manager-test--with-clean-cache
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "media"
            s3-manager--prefix "")
      (setq tabulated-list-format s3-manager--object-list-format)
      (tabulated-list-init-header)
      (s3-manager-test--render
       (s3-manager-test--json "list-objects-truncated.json"))
      (let ((page (s3-manager--cache-get (s3-manager--cache-key))))
        (should page)
        (should (equal (s3-manager-page-next-token page)
                       s3-manager--next-token))
        (should (s3-manager-page-next-token page))
        (should (= 1 (length (s3-manager-page-entries page))))
        ;; Reinstalling the cached page restores the token, so `+' still
        ;; knows where to resume from.
        (setq s3-manager--next-token nil s3-manager--entries nil)
        (s3-manager--install-page page)
        (should s3-manager--next-token)
        (should (= 1 (length s3-manager--entries)))))))

(ert-deftest s3-manager-test-load-more-appends ()
  "The second page extends the listing instead of replacing it."
  (s3-manager-test--with-clean-cache
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "media"
            s3-manager--prefix "")
      (setq tabulated-list-format s3-manager--object-list-format)
      (tabulated-list-init-header)
      ;; First page, truncated.
      (s3-manager-test--render
       (s3-manager-test--json "list-objects-truncated.json"))
      (should (= 1 (length s3-manager--entries)))
      (should s3-manager--next-token)
      ;; Second page, complete.
      (s3-manager-test--render
       (s3-manager-test--json "list-objects-root.json") t)
      (should (= 4 (length s3-manager--entries)))
      (should (null s3-manager--next-token))
      (should (equal (mapcar #'s3-manager-entry-key s3-manager--entries)
                     '("a.txt" "images/" "videos/" "README.md")))
      ;; The header no longer offers more.
      (should-not (string-match-p "for more" (s3-manager-test--header))))))

(ert-deftest s3-manager-test-load-more-sends-the-token ()
  (s3-manager-test--with-clean-cache
    (let ((argv-file (make-temp-file "s3-more-argv")))
      (unwind-protect
          (with-temp-buffer
            (s3-manager-mode)
            (setq s3-manager--profile "p" s3-manager--bucket "media"
                  s3-manager--prefix "")
            (setq tabulated-list-format s3-manager--object-list-format)
            (tabulated-list-init-header)
            (s3-manager-test--render
             (s3-manager-test--json "list-objects-truncated.json"))
            (let ((token s3-manager--next-token))
              (s3-manager-test--with-fake-aws
                  (:stdout (s3-manager-test--fixture "list-objects-root.json")
                   :argv-file argv-file)
                (s3-manager-load-more)
                (should (s3-manager-test--wait
                         (lambda () (null s3-manager--status)))))
              (let ((argv (car (s3-manager-test--argv-records argv-file))))
                (should (equal (alist-get 'ContinuationToken
                                          (s3-manager-test--parameters argv))
                               token))))
            ;; And it appended.
            (should (= 4 (length s3-manager--entries))))
        (delete-file argv-file)))))

(ert-deftest s3-manager-test-load-more-refuses-when-complete ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media" s3-manager--next-token nil)
    (should-error (s3-manager-load-more) :type 'user-error)))

(ert-deftest s3-manager-test-load-more-refuses-in-the-bucket-list ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket nil s3-manager--next-token "tok")
    (should-error (s3-manager-load-more) :type 'user-error)))

(ert-deftest s3-manager-test-load-more-is-bound ()
  (should (eq (keymap-lookup s3-manager-mode-map "+") #'s3-manager-load-more))
  (should (eq (keymap-lookup s3-manager-mode-map "g r") #'s3-manager-refresh))
  ;; `g' is a prefix, so `gg' can reach the top of the buffer the way Evil
  ;; and `evil-collection''s Dired both spell it.
  (should-not (commandp (keymap-lookup s3-manager-mode-map "g")))
  (should (eq (keymap-lookup s3-manager-mode-map "g g")
              #'s3-manager-beginning-of-listing)))

(ert-deftest s3-manager-test-load-more-on-a-complete-listing-names-the-folder-key ()
  "On a complete listing `+' says so and names the key that makes a folder."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media" s3-manager--next-token nil)
    (let ((err (should-error (s3-manager-load-more) :type 'user-error)))
      (should (string-match-p (regexp-quote "M-+ creates a folder") (cadr err))))))

(ert-deftest s3-manager-test-load-more-names-a-rebound-folder-key ()
  "The hint follows a rebinding of the folder command instead of naming M-+."
  (with-temp-buffer
    (s3-manager-mode)
    (let ((map (copy-keymap s3-manager-mode-map)))
      (keymap-set map "M-+" nil)
      (keymap-set map "F" #'s3-manager-create-directory)
      (use-local-map map)
      (setq s3-manager--bucket "media" s3-manager--next-token nil)
      (let ((err (should-error (s3-manager-load-more) :type 'user-error)))
        (should (string-match-p "F creates a folder" (cadr err)))
        (should-not (string-match-p (regexp-quote "M-+") (cadr err)))))))


;;;; Transfers

(defmacro s3-manager-test--in-object-buffer (&rest body)
  "Run BODY in a buffer showing a rendered object listing."
  (declare (indent 0))
  `(with-temp-buffer
     (s3-manager-mode)
     (setq s3-manager--profile "production"
           s3-manager--bucket "media"
           s3-manager--prefix "")
     (setq tabulated-list-format s3-manager--object-list-format)
     (tabulated-list-init-header)
     (let ((s3-manager--cache (make-hash-table :test #'equal)))
       (s3-manager-test--render
        (s3-manager-test--json "list-objects-root.json")))
     ,@body))

(defun s3-manager-test--goto-object ()
  "Put point on the first object row."
  (s3-manager--goto-entry
   (car (seq-filter (lambda (e) (eq (s3-manager-entry-type e) 'object))
                    s3-manager--entries))))

(defun s3-manager-test--goto-directory ()
  "Put point on the first directory row."
  (s3-manager--goto-entry
   (car (seq-filter (lambda (e) (eq (s3-manager-entry-type e) 'directory))
                    s3-manager--entries))))

(ert-deftest s3-manager-test-format-progress ()
  (should (equal (s3-manager--format-progress
                  "Completed 70.5 KiB/70.5 KiB (558.5 KiB/s) with 1 file(s) remaining")
                 "70.5 KiB/70.5 KiB 558.5 KiB/s"))
  ;; Anything unrecognised is truncated rather than dropped.
  (let ((formatted (s3-manager--format-progress (make-string 200 ?x))))
    (should (<= (length formatted) 40))))

(ert-deftest s3-manager-test-s3-uri ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media")
    (should (equal (s3-manager--s3-uri "videos/a.mp4") "s3://media/videos/a.mp4"))
    (should (equal (s3-manager--s3-uri "videos/") "s3://media/videos/"))))

(ert-deftest s3-manager-test-uri-names-a-bucket-explicitly ()
  "A copy's destination need not be the bucket this buffer is showing."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media")
    (should (equal (s3-manager--uri "backup" "a.txt") "s3://backup/a.txt"))
    ;; The buffer-local form is the same function with the bucket filled in.
    (should (equal (s3-manager--s3-uri "a.txt")
                   (s3-manager--uri "media" "a.txt")))))

(ert-deftest s3-manager-test-parse-uri ()
  (should (equal (s3-manager--parse-uri "s3://b/k") '("b" . "k")))
  (should (equal (s3-manager--parse-uri "s3://b/a/b/c.txt") '("b" . "a/b/c.txt")))
  ;; The bucket root, both spellings.
  (should (equal (s3-manager--parse-uri "s3://b/") '("b" . "")))
  (should (equal (s3-manager--parse-uri "s3://b") '("b" . "")))
  ;; A key may begin with a slash; S3 allows it and we must not eat it.
  (should (equal (s3-manager--parse-uri "s3://b//k") '("b" . "/k"))))

(ert-deftest s3-manager-test-parse-uri-keeps-an-awkward-key-intact ()
  "Keys are arbitrary bytes.  A regexp using `.' would truncate this one."
  (should (equal (s3-manager--parse-uri "s3://b/we\nird") '("b" . "we\nird")))
  (should (equal (s3-manager--parse-uri "s3://b/100%") '("b" . "100%"))))

(ert-deftest s3-manager-test-parse-uri-refuses-junk ()
  "Only what would otherwise reach the CLI as a mystery is refused."
  (dolist (bad '("/tmp/x" "s3:/b/k" "" "s3://" "s3:// b/k"))
    (should-error (s3-manager--parse-uri bad) :type 'user-error)))

(ert-deftest s3-manager-test-copy-key-normalises-a-typed-destination ()
  "What the prompt showed is what happens; only two things are coerced."
  ;; An object aimed at a prefix goes into it under its own name.
  (should (equal (s3-manager--copy-key "backup/" "a.png" nil) "backup/a.png"))
  (should (equal (s3-manager--copy-key "" "a.png" nil) "a.png"))
  ;; An object aimed at a key keeps that key -- this is a rename.
  (should (equal (s3-manager--copy-key "backup/b.png" "a.png" nil) "backup/b.png"))
  ;; A prefix always ends in a slash, however it was typed.
  (should (equal (s3-manager--copy-key "backup" "share/" t) "backup/"))
  (should (equal (s3-manager--copy-key "backup/" "share/" t) "backup/"))
  ;; A prefix is NOT given the source's name here; see `s3-manager--key-into'.
  (should (equal (s3-manager--copy-key "archive/" "share/" t) "archive/")))

(ert-deftest s3-manager-test-copy-key-closes-the-measured-mv-bypass ()
  "`s3 mv' compares the URIs as typed, so one dropped slash defeats it.

Measured against aws-cli/2.33.30:
  aws s3 mv s3://b/share/ s3://b/share --recursive --dryrun
exits 0 and maps every object under share/ onto itself, which for a
move means copying each onto itself and then deleting it.  Normalising
before comparing is what makes that unreachable."
  (let ((destination (s3-manager--copy-key "share" "share/" t)))
    (should (equal destination "share/"))
    (should-error (s3-manager--check-destination "b" "share/" "b" destination t)
                  :type 'user-error)))

(ert-deftest s3-manager-test-key-into-keeps-the-source-name ()
  "The rule `C' uses, and the destination `c' offers for editing."
  (should (equal (s3-manager--key-into "backup/" "share/") "backup/share/"))
  (should (equal (s3-manager--key-into "backup/" "a.png") "backup/a.png"))
  (should (equal (s3-manager--key-into "" "share/") "share/")))

(ert-deftest s3-manager-test-check-destination-refuses-itself ()
  (should-error (s3-manager--check-destination "b" "a.png" "b" "a.png" nil)
                :type 'user-error)
  (should-error (s3-manager--check-destination "b" "share/" "b" "share/" t)
                :type 'user-error)
  ;; The same key in another bucket is a different object.
  (should-not (s3-manager--check-destination "b" "a.png" "other" "a.png" nil)))

(ert-deftest s3-manager-test-check-destination-refuses-an-overlap ()
  "Objects under an overlapping prefix are both source and destination.
The CLI allows it and exits 0, but which of its worker threads reaches
such an object first is a race, so this is refused rather than asked
about."
  ;; Destination inside source.
  (should-error (s3-manager--check-destination "b" "share/" "b" "share/sub/" t)
                :type 'user-error)
  ;; Source inside destination.
  (should-error (s3-manager--check-destination "b" "share/sub/" "b" "share/" t)
                :type 'user-error)
  ;; Siblings are fine, and so is the same spelling across buckets.
  (should-not (s3-manager--check-destination "b" "share/" "b" "backup/" t))
  (should-not (s3-manager--check-destination "b" "share/" "other" "share/sub/" t)))

(ert-deftest s3-manager-test-check-destination-refuses-an-access-point ()
  "Two names for one bucket defeat any comparison of two strings.
The CLI's own `s3 mv' documentation warns that a move between them can
delete the object."
  (dolist (bucket '("arn:aws:s3:us-east-1:1:accesspoint/ap" "my-ap-s3alias"
                    "my-ap--op-s3" ""))
    (should-error (s3-manager--check-destination "b" "a.png" bucket "a.png" nil)
                  :type 'user-error))
  (should-not (s3-manager--check-destination "b" "a.png" "plain-bucket" "a.png" nil)))

(ert-deftest s3-manager-test-get-args ()
  "The download argv, as a value, so it can be shown as well as run."
  (should (equal (s3-manager--get-args "s3://b/k" "/tmp/out")
                 '("s3" "cp" "s3://b/k" "/tmp/out" "--progress-frequency" "1")))
  (should (equal (s3-manager--get-args "s3://b/p/" "/tmp/d/" t)
                 '("s3" "cp" "s3://b/p/" "/tmp/d/"
                   "--recursive" "--progress-frequency" "1")))
  ;; Both suppress the progress the mode line depends on, so neither may
  ;; appear -- the same contract `s3-manager--upload-args' carries.
  (dolist (args (list (s3-manager--get-args "s3://b/k" "/tmp/o")
                      (s3-manager--get-args "s3://b/p/" "/tmp/d/" t)))
    (should-not (member "--quiet" args))
    (should-not (member "--only-show-errors" args))))

(ert-deftest s3-manager-test-view-shares-the-download-args ()
  "`RET' on a small object is a download; it must not drift from one.

Three commands build this vector -- `s3-manager-get',
`s3-manager-get-recursive' and `s3-manager-view' -- and the point of a
single builder is that showing the user a command cannot describe
something other than what runs."
  (let ((argv-file (make-temp-file "s3-view-argv"))
        (view-buffer nil)
        (s3-manager--view-pending nil))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          ;; The view takes over only the window that still shows the listing.
          (set-window-buffer (selected-window) (current-buffer))
          (cl-letf* (((symbol-function 'pop-to-buffer-same-window)
                      (lambda (buffer &rest _) (setq view-buffer buffer)))
                     ((symbol-function 'message) #'ignore)
                     (original (symbol-function 's3-manager--transfer))
                     ((symbol-function 's3-manager--transfer)
                      (lambda (args description &optional on-done on-failure on-cancel)
                        ;; The real CLI would have written the object here.
                        (write-region "hello from s3\n" nil (nth 3 args) nil 'silent)
                        (funcall original args description on-done on-failure on-cancel))))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (s3-manager-view)
              (s3-manager-test--wait-for-argv argv-file 1)
              (should (s3-manager-test--wait (lambda () (buffer-live-p view-buffer))))))
          (let* ((argv (car (s3-manager-test--argv-records argv-file)))
                 (tail (seq-drop argv 4)))   ; past the four base args
            ;; The destination is a temporary file, so compare around it.
            (should (equal (seq-take tail 3) '("s3" "cp" "s3://media/README.md")))
            (should (equal (seq-drop tail 4) '("--progress-frequency" "1")))))
      (when (buffer-live-p view-buffer) (kill-buffer view-buffer))
      (s3-manager--view-discard-all)
      (delete-file argv-file))))

(ert-deftest s3-manager-test-get-argv ()
  "Downloading uses `s3 cp', which does multipart and reports progress."
  (let* ((argv-file (make-temp-file "s3-get-argv"))
         (directory (file-name-as-directory (make-temp-file "s3dl" t)))
         (destination (expand-file-name "README.md" directory)))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) destination)))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (s3-manager-get)
              (should (s3-manager-test--wait
                       (lambda () (null s3-manager--operations))))))
          (let ((argv (with-temp-buffer
                        (insert-file-contents argv-file)
                        (split-string (buffer-string) "\n" t))))
            (should (equal argv
                           (list "--profile" "production"
                                 "--no-cli-pager" "--no-cli-auto-prompt"
                                 "s3" "cp" "s3://media/README.md" destination
                                 "--progress-frequency" "1")))
            ;; Both of these suppress the progress output the mode line needs.
            (should-not (member "--quiet" argv))
            (should-not (member "--only-show-errors" argv))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-get-recursive-argv ()
  (let* ((argv-file (make-temp-file "s3-getr-argv"))
         (destination (file-name-as-directory (make-temp-file "s3dlr" t))))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-directory)
          (cl-letf (((symbol-function 'read-directory-name)
                     (lambda (&rest _) destination)))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (s3-manager-get-recursive)
              (should (s3-manager-test--wait
                       (lambda () (null s3-manager--operations))))))
          (let ((argv (with-temp-buffer
                        (insert-file-contents argv-file)
                        (split-string (buffer-string) "\n" t))))
            (should (equal argv
                           (list "--profile" "production"
                                 "--no-cli-pager" "--no-cli-auto-prompt"
                                 "s3" "cp" "s3://media/images/" destination
                                 "--recursive" "--progress-frequency" "1")))))
      (delete-file argv-file)
      (delete-directory destination t))))

(ert-deftest s3-manager-test-get-recursive-default-stays-inside-the-download-directory ()
  "Whatever a prefix is called, the default offered lands directly inside
the download directory: a name such as ~root or .. must not reach past it."
  (let ((directory (file-name-as-directory (make-temp-file "s3dl-hostile" t))))
    (unwind-protect
        (let ((s3-manager-download-directory directory))
          (dolist (prefix '("~root/" "../" "/"))
            (s3-manager-test--in-listing "list-objects-hostile-names.json"
              (let ((offered nil))
                (s3-manager-test--goto-key prefix)
                (cl-letf (((symbol-function 'read-directory-name)
                           (lambda (_prompt default &rest _)
                             (setq offered default)
                             directory))
                          ((symbol-function 'message) #'ignore))
                  (s3-manager-test--with-fake-aws (:stdout "")
                    (s3-manager-get-recursive)
                    (should (s3-manager-test--wait
                             (lambda () (null s3-manager--operations))))))
                (should (equal (file-name-directory offered) directory))))))
      (delete-directory directory t))))

(ert-deftest s3-manager-test-download-of-a-tilde-object-stays-in-the-chosen-directory ()
  "Answering a directory to a single download puts the object inside it, even
when the object is named ~root."
  (let ((directory (file-name-as-directory (make-temp-file "s3dl-tilde" t)))
        (argv-file (make-temp-file "s3-tilde-argv")))
    (unwind-protect
        (s3-manager-test--in-listing "list-objects-hostile-names.json"
          (s3-manager-test--goto-key "~root")
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) directory)))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (s3-manager-get)
              (should (s3-manager-test--wait
                       (lambda () (null s3-manager--operations))))))
          (let ((argv (with-temp-buffer
                        (insert-file-contents argv-file)
                        (split-string (buffer-string) "\n" t))))
            (should (member (file-name-concat directory "s3-object") argv))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-get-refuses-a-prefix ()
  (s3-manager-test--in-object-buffer
    (s3-manager-test--goto-directory)
    (should-error (s3-manager-get) :type 'user-error)))

(ert-deftest s3-manager-test-get-recursive-refuses-an-object ()
  (s3-manager-test--in-object-buffer
    (s3-manager-test--goto-object)
    (should-error (s3-manager-get-recursive) :type 'user-error)))

(ert-deftest s3-manager-test-get-refuses-in-the-bucket-list ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket nil)
    (should-error (s3-manager-get) :type 'user-error)
    (should-error (s3-manager-get-recursive) :type 'user-error)))

(ert-deftest s3-manager-test-get-confirms-before-overwriting ()
  "`aws s3 cp' overwrites silently, so this is the only chance to ask."
  (let ((destination (make-temp-file "s3-existing")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) destination))
                    ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
            (should-error (s3-manager-get) :type 'user-error))
          ;; Nothing was started.
          (should (null s3-manager--operations)))
      (delete-file destination))))

(ert-deftest s3-manager-test-get-into-a-directory-uses-the-object-name ()
  (let ((directory (file-name-as-directory (make-temp-file "s3dldir" t)))
        (argv-file (make-temp-file "s3-getdir-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) directory)))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (s3-manager-get)
              (should (s3-manager-test--wait
                       (lambda () (null s3-manager--operations))))))
          (let ((argv (with-temp-buffer
                        (insert-file-contents argv-file)
                        (split-string (buffer-string) "\n" t))))
            (should (member (expand-file-name "README.md" directory) argv))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-transfer-is-not-cancellable-by-navigation ()
  "Pressing `^' must not abort a multi-gigabyte download.

A transfer is deliberately not registered in `s3-manager--process', so
`s3-manager--cancel' -- which every navigation runs -- cannot reach it."
  (s3-manager-test--with-scratch-directory (directory "s3dl")
    (let ((destination (expand-file-name "x" directory)))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-object)
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (&rest _) destination)))
          (s3-manager-test--with-fake-aws (:stdout "" :delay "1")
            (s3-manager-get)
            (should s3-manager--operations)
            ;; The slot the canceller consults stays empty.
            (should (null s3-manager--process))
            (s3-manager--cancel)
            (should (s3-manager-test--wait
                     (lambda () (null s3-manager--operations))))
            ;; It ran to completion despite the cancel.
            (should (null s3-manager--transfer-status))))))))

(ert-deftest s3-manager-test-transfer-outlives-the-listing-timeout ()
  "A transfer must not be killed for being large.

`s3-manager-timeout' arms a timer for a total duration, not for a period
of silence, so before `s3-manager-transfer-timeout' existed any transfer
running longer than it was deleted mid-flight and reported as
`s3-manager-timeout-error' -- while the CLI was alive and still writing
progress.  Here the listing timeout is one second and the transfer takes
three."
  (s3-manager-test--with-scratch-directory (directory "s3dl")
    (let ((destination (expand-file-name "x" directory))
          (reported nil))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-object)
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (&rest _) destination))
                  ((symbol-function 's3-manager--report-error)
                   (lambda (err &rest _) (push (car err) reported))))
          (s3-manager-test--with-fake-aws (:stdout "" :delay "3")
            (let ((s3-manager-timeout 1)
                  (s3-manager-transfer-timeout nil))
              (s3-manager-get)
              (should (s3-manager-test--wait
                       (lambda () (null s3-manager--operations))
                       10)))))
        (should (null reported))
        (should (null s3-manager--transfer-status))))))

(ert-deftest s3-manager-test-transfer-timeout-is-honoured-when-set ()
  "Setting `s3-manager-transfer-timeout' must still bound a transfer.
The default is nil, but nil must be a choice rather than the only
behaviour -- otherwise the fix above is indistinguishable from deleting
the timeout code."
  (s3-manager-test--with-scratch-directory (directory "s3dl")
    (let ((destination (expand-file-name "x" directory))
          (reported nil))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-object)
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (&rest _) destination))
                  ((symbol-function 's3-manager--report-error)
                   (lambda (err &rest _) (push (car err) reported))))
          (s3-manager-test--with-fake-aws (:stdout "" :delay "3")
            (let ((s3-manager-transfer-timeout 1))
              (s3-manager-get)
              (should (s3-manager-test--wait
                       (lambda () reported) 10)))))
        (should (equal reported '(s3-manager-timeout-error)))))))

(ert-deftest s3-manager-test-listings-still-time-out ()
  "The transfer fix must not disable the timeout everywhere.
A listing that never answers is stuck, and `s3-manager-timeout' is what
releases it."
  (let ((reported nil))
    (s3-manager-test--with-fake-aws (:stdout "" :delay "3")
      (with-temp-buffer
        (s3-manager-mode)
        (setq s3-manager--profile "production"
              s3-manager--bucket "media"
              s3-manager--prefix "")
        (let ((s3-manager-timeout 1))
          (cl-letf (((symbol-function 's3-manager--report-error)
                     (lambda (err &rest _) (push (car err) reported))))
            (s3-manager--fetch-listing)
            (should (s3-manager-test--wait (lambda () reported) 10))))
        (should (equal reported '(s3-manager-timeout-error)))))))

(ert-deftest s3-manager-test-transfer-progress-reaches-the-mode-line ()
  (s3-manager-test--with-scratch-directory (directory "s3dl")
    (let ((destination (expand-file-name "x" directory))
          (seen nil))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-object)
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (&rest _) destination)))
          (s3-manager-test--with-fake-aws
              (:stdout "Completed 1.0 KiB/2.0 KiB (500 B/s) with 1 file(s) remaining\\r"
               :linger "0.5")
            (s3-manager-get)
            ;; Collect every status observed, since completion clears it.
            (s3-manager-test--wait
             (lambda ()
               (push s3-manager--transfer-status seen)
               (null s3-manager--operations)))))
        (should (member "1.0 KiB/2.0 KiB 500 B/s" seen))
        ;; Cleared once nothing is running.
        (should (null s3-manager--transfer-status))
        (should (equal (s3-manager--mode-line-status) ""))))))

(ert-deftest s3-manager-test-concurrent-transfers-are-counted ()
  "Finishing one transfer must not hide another still running."
  (s3-manager-test--with-scratch-directory (directory "s3dl")
    (let ((destination (expand-file-name "x" directory)))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-object)
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (&rest _) destination)))
          (s3-manager-test--with-fake-aws (:stdout "" :delay "0.4")
            (s3-manager-get)
            (s3-manager-get)
            (should (= 2 (length s3-manager--operations)))
            (should (string-match-p "2: " (s3-manager--mode-line-status)))
            (should (s3-manager-test--wait
                     (lambda () (null s3-manager--operations))))
            (should (null s3-manager--transfer-status))))))))

(ert-deftest s3-manager-test-failed-transfer-reports-and-clears ()
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
  (s3-manager-test--with-scratch-directory (directory "s3dl")
    (let ((destination (expand-file-name "x" directory)))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-object)
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (&rest _) destination)))
          (s3-manager-test--with-fake-aws
              (:stderr "fatal error: An error occurred (404) calling HeadObject\\n"
               :exit 1)
            (s3-manager-get)
            (should (s3-manager-test--wait
                     (lambda () (null s3-manager--operations))))))
        ;; The counter came back down and the indicator is gone.
        (should (null s3-manager--transfer-status))
        (should (get-buffer "*S3 Manager Error*"))
        (with-current-buffer "*S3 Manager Error*"
          ;; Exit 1 from `aws s3' is partial success, not a flat failure.
          (should (string-match-p "partial" (buffer-string))))))
    (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))))

(ert-deftest s3-manager-test-download-is-reachable-without-a-key ()
  "`G' is deliberately unbound; `C' and `M-x' both still reach the downloads.

`s3-manager-copy' falls back to these two when no other window holds
anything, so a key each would only buy forcing a download past a visible
S3 listing -- and it would cost `G', which Evil wants for end-of-buffer."
  (should-not (keymap-lookup s3-manager-mode-map "G"))
  (should (eq (keymap-lookup s3-manager-mode-map "R") #'s3-manager-rename))
  ;; Still commands, so `M-x' reaches them.
  (should (commandp 's3-manager-get))
  (should (commandp 's3-manager-get-recursive))
  ;; And `C' is the fallback path, not a separate implementation.
  (should (eq (keymap-lookup s3-manager-mode-map "C") #'s3-manager-copy)))


;;;; Marks

(defmacro s3-manager-test--in-many-buffer (&rest body)
  "Run BODY in a buffer showing three objects and one prefix."
  (declare (indent 0))
  `(with-temp-buffer
     (s3-manager-mode)
     (setq s3-manager--profile "production"
           s3-manager--bucket "media"
           s3-manager--prefix "")
     (setq tabulated-list-format s3-manager--object-list-format)
     (tabulated-list-init-header)
     (let ((s3-manager--cache (make-hash-table :test #'equal)))
       (s3-manager-test--render
        (s3-manager-test--json "list-objects-many.json")))
     ,@body))

(defun s3-manager-test--mark-line-chars ()
  "Return the mark column of every printed row, top to bottom."
  (save-excursion
    (goto-char (point-min))
    (let ((chars nil))
      (while (not (eobp))
        (push (buffer-substring (line-beginning-position)
                                (+ (line-beginning-position) 1))
              chars)
        (forward-line 1))
      (nreverse chars))))

(ert-deftest s3-manager-test-mark-and-unmark ()
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry
     (car (seq-filter (lambda (e) (eq (s3-manager-entry-type e) 'object))
                      s3-manager--entries)))
    (s3-manager-mark-delete)
    (should (equal (s3-manager-test--flagged-keys) '("a.txt")))
    ;; `d' advances, Dired-style, so a second one marks the next row.
    (s3-manager-mark-delete)
    (should (equal (s3-manager-test--flagged-keys) '("a.txt" "b.txt")))
    ;; And `u' removes going back over them.
    (goto-char (point-min))
    (s3-manager--goto-entry
     (car (seq-filter (lambda (e) (equal (s3-manager-entry-key e) "a.txt"))
                      s3-manager--entries)))
    (s3-manager-unmark)
    (should (equal (s3-manager-test--flagged-keys) '("b.txt")))))

(ert-deftest s3-manager-test-marks-appear-in-the-buffer ()
  "The reserved padding column is where the tag goes."
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry
     (car (seq-filter (lambda (e) (equal (s3-manager-entry-key e) "b.txt"))
                      s3-manager--entries)))
    (s3-manager-mark-delete)
    (should (member "D" (s3-manager-test--mark-line-chars)))
    (should (= 1 (seq-count (lambda (c) (equal c "D"))
                            (s3-manager-test--mark-line-chars))))))

(ert-deftest s3-manager-test-marks-survive-a-repaint ()
  "`tabulated-list-print' erases the buffer, so marks must be re-applied.

Its UPDATE argument is no help: it leaves stale tags on unchanged rows
rather than preserving live ones."
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry
     (car (seq-filter (lambda (e) (equal (s3-manager-entry-key e) "b.txt"))
                      s3-manager--entries)))
    (s3-manager-mark-delete)
    (should (member "D" (s3-manager-test--mark-line-chars)))
    (s3-manager--print-list)
    (should (equal (s3-manager-test--flagged-keys) '("b.txt")))
    (should (member "D" (s3-manager-test--mark-line-chars)))))

(ert-deftest s3-manager-test-marks-survive-a-re-sort ()
  "Marks are keyed by S3 key, not by line, so sorting cannot move them."
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry
     (car (seq-filter (lambda (e) (equal (s3-manager-entry-key e) "c.txt"))
                      s3-manager--entries)))
    (s3-manager-mark-delete)
    (setq tabulated-list-sort-key '("Size" . t))
    (s3-manager--print-list)
    (should (equal (s3-manager-test--flagged-keys) '("c.txt")))
    (should (member "D" (s3-manager-test--mark-line-chars)))))

(ert-deftest s3-manager-test-unmark-all ()
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry
     (car (seq-filter (lambda (e) (eq (s3-manager-entry-type e) 'object))
                      s3-manager--entries)))
    (s3-manager-mark-delete)
    (s3-manager-mark-delete)
    (should (= 2 (length (s3-manager-test--flagged-keys))))
    (cl-letf (((symbol-function 'message) #'ignore))
      (s3-manager-unmark-all))
    (should (null (s3-manager-test--flagged-keys)))
    (should-not (member "D" (s3-manager-test--mark-line-chars)))))

(ert-deftest s3-manager-test-prefixes-cannot-be-marked ()
  "Batch-deleting several prefixes behind one confirmation is too blunt."
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry (s3-manager--directory-entry "sub/" ""))
    (should-error (s3-manager-mark-delete) :type 'user-error)
    (should (null (s3-manager-test--flagged-keys)))))

(ert-deftest s3-manager-test-marks-are-dropped-when-the-prefix-changes ()
  "Marks name keys in one listing.

Carried into another prefix they would be invisible yet still acted on
by `x', which would delete objects the user cannot see."
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry
     (car (seq-filter (lambda (e) (eq (s3-manager-entry-type e) 'object))
                      s3-manager--entries)))
    (s3-manager-mark-delete)
    (should (= 1 (hash-table-count s3-manager--marks)))
    (s3-manager--set-prefix "sub/")
    (should (zerop (hash-table-count s3-manager--marks)))
    ;; Re-showing the same prefix keeps them, as `g' should.
    (s3-manager--set-prefix "sub/")
    (should (zerop (hash-table-count s3-manager--marks)))))


(defmacro s3-manager-test--in-listing (fixture &rest body)
  "Run BODY in an object listing rendered from the FIXTURE file."
  (declare (indent 1))
  `(with-temp-buffer
     (s3-manager-mode)
     (setq s3-manager--profile "production"
           s3-manager--bucket "media"
           s3-manager--prefix "")
     (setq tabulated-list-format s3-manager--object-list-format)
     (tabulated-list-init-header)
     (let ((s3-manager--cache (make-hash-table :test #'equal)))
       (s3-manager-test--render (s3-manager-test--json ,fixture)))
     ,@body))

(defun s3-manager-test--printed-keys ()
  "Return the key of every entry row printed in this buffer, top to bottom."
  (save-excursion
    (goto-char (point-min))
    (let ((keys nil))
      (while (not (eobp))
        (let ((id (tabulated-list-get-id)))
          (when (s3-manager-entry-p id)
            (push (s3-manager-entry-key id) keys)))
        (forward-line 1))
      (nreverse keys))))

(defun s3-manager-test--tags ()
  "Return (KEY . MARK) for every entry row, MARK being its padding column."
  (save-excursion
    (goto-char (point-min))
    (let ((tags nil))
      (while (not (eobp))
        (let ((id (tabulated-list-get-id)))
          (when (s3-manager-entry-p id)
            (push (cons (s3-manager-entry-key id)
                        (buffer-substring-no-properties
                         (line-beginning-position)
                         (1+ (line-beginning-position))))
                  tags)))
        (forward-line 1))
      (nreverse tags))))

(defun s3-manager-test--tagged ()
  "Return (KEY . MARK) for each row carrying a mark, sorted by key."
  (sort (seq-remove (lambda (tag) (equal (cdr tag) " "))
                    (s3-manager-test--tags))
        (lambda (a b) (string< (car a) (car b)))))

(defun s3-manager-test--check-marks-after (repaint)
  "Flag a.txt, mark b.txt, call REPAINT, then check tags and the deletion.
Execution must delete exactly the flagged key."
  (let ((argv-file (make-temp-file "s3-del-argv")))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-key "a.txt")
          (s3-manager-mark-delete)
          (s3-manager-test--goto-key "b.txt")
          (s3-manager-mark)
          (funcall repaint)
          (should (equal (s3-manager-test--tagged)
                         (list (cons "a.txt" (string s3-manager--delete-char))
                               (cons "b.txt" (string s3-manager--mark-char)))))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws
                (:stdout (s3-manager-test--fixture "delete-objects-ok.json")
                 :argv-file argv-file)
              (s3-manager-execute)
              (should (s3-manager-test--wait
                       (lambda () (not (gethash "a.txt" s3-manager--marks)))))
              ;; `x' acts on the flag alone; the general mark on b.txt stays.
              (should (eql (gethash "b.txt" s3-manager--marks)
                           s3-manager--mark-char))
              (should (s3-manager-test--wait
                       (lambda ()
                         (seq-find (lambda (r) (member "delete-objects" r))
                                   (s3-manager-test--argv-records argv-file)))))
              ;; Let the refresh that follows the delete spawn in this env.
              (s3-manager-test--wait #'ignore 0.3)))
          (let ((delete (seq-find (lambda (r) (member "delete-objects" r))
                                  (s3-manager-test--argv-records argv-file))))
            (should (equal (s3-manager-test--sent-keys delete) '("a.txt")))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-failed-listing-shows-no-parent-rows ()
  "A directory whose listing fails must not leave its parent's rows actionable."
  (let ((argv-file (make-temp-file "s3-rows-argv")))
    (unwind-protect
        (s3-manager-test--with-fresh-error-buffer
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:exit 254 :stderr "An error occurred (AccessDenied) when calling the ListObjectsV2 operation: Access Denied"
                   :argv-file argv-file)
                (s3-manager-open)
                (should (s3-manager-test--wait
                         (lambda () (eq s3-manager--status 'error))))
                (should-not (s3-manager-test--printed-keys))
                (should-error (s3-manager-execute) :type 'user-error)))
            (should-not (seq-find (lambda (r) (member "delete-objects" r))
                                  (s3-manager-test--argv-records argv-file)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-rows-of-a-loading-prefix-are-not-actionable ()
  "While a directory loads, the old rows stay readable but nothing may act on them."
  (let ((argv-file (make-temp-file "s3-rows-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (let ((readme (seq-find (lambda (e) (equal (s3-manager-entry-key e) "README.md"))
                                  s3-manager--entries)))
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout (s3-manager-test--fixture "list-objects-empty.json")
                   :delay "1" :argv-file argv-file)
                (s3-manager-open)
                (should (eq s3-manager--status 'loading))
                (should (member "README.md" (s3-manager-test--printed-keys)))
                (s3-manager--goto-entry readme)
                (dolist (command '(s3-manager-mark s3-manager-mark-delete
                                   s3-manager-delete s3-manager-open))
                  (should (equal (cadr (should-error (funcall command)
                                                     :type 'user-error))
                                 "Still loading")))
                (should (s3-manager-test--wait
                         (lambda () (not (eq s3-manager--status 'loading)))))))
            (should-not (seq-find (lambda (r) (member "delete-objects" r))
                                  (s3-manager-test--argv-records argv-file)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-load-more-waits-for-a-prefix-and-its-failure ()
  "The parent's next page is never fetched while a directory opened from it runs."
  (let ((argv-file (make-temp-file "s3-rows-argv")))
    (unwind-protect
        (s3-manager-test--in-listing "list-objects-truncated-with-prefix.json"
          (s3-manager-test--goto-directory)
          (s3-manager-test--with-fresh-error-buffer
            (cl-letf (((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:exit 254 :stderr "boom" :delay "0.5" :argv-file argv-file)
                (s3-manager-open)
                (should (equal (cadr (should-error (s3-manager-load-more)
                                                   :type 'user-error))
                               "Still loading"))
                (should (s3-manager-test--wait
                         (lambda () (eq s3-manager--status 'error))))
                (should (string-match-p
                         "Listing failed"
                         (cadr (should-error (s3-manager-load-more)
                                             :type 'user-error))))))
            (should-not (seq-find (lambda (r) (member "tok-1" r))
                                  (s3-manager-test--argv-records argv-file)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-failed-refresh-keeps-its-rows-actionable ()
  "A failed re-read of the prefix on screen keeps its rows, and they still mark."
  (s3-manager-test--with-fresh-error-buffer
    (s3-manager-test--in-object-buffer
      (cl-letf (((symbol-function 'display-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (s3-manager-test--with-fake-aws (:exit 254 :stderr "boom")
          (s3-manager-refresh)
          (should (s3-manager-test--wait
                   (lambda () (eq s3-manager--status 'error))))
          (should (member "README.md" (s3-manager-test--printed-keys)))
          (s3-manager-test--goto-key "README.md")
          (s3-manager-mark-delete)
          (should (equal (s3-manager-test--flagged-keys) '("README.md"))))))))

(ert-deftest s3-manager-test-failed-load-more-keeps-its-rows-and-reports ()
  "A failed `+' leaves the rows already shown and the token, and reports why."
  (s3-manager-test--in-listing "list-objects-truncated-with-prefix.json"
    (let ((rows (length s3-manager--entries))
          (token s3-manager--next-token))
      (s3-manager-test--with-fresh-error-buffer
        (cl-letf (((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'message) #'ignore))
          (s3-manager-test--with-fake-aws (:exit 254 :stderr "boom-from-the-cli")
            (s3-manager-load-more)
            (should (s3-manager-test--wait
                     (lambda () (eq s3-manager--status 'error))))))
        (should (= rows (length s3-manager--entries)))
        (should (equal token s3-manager--next-token))
        (should (string-match-p "boom-from-the-cli"
                                (s3-manager-test--error-text)))))))

(ert-deftest s3-manager-test-failed-load-more-keeps-its-token ()
  "A failed next-page request keeps its token, so pressing again asks for the same page."
  (let ((argv-file (make-temp-file "s3-more-argv")))
    (unwind-protect
        (s3-manager-test--in-listing "list-objects-truncated-with-prefix.json"
          (s3-manager-test--with-fresh-error-buffer
            (cl-letf (((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:exit 254 :stderr "boom" :argv-file argv-file)
                (s3-manager-load-more)
                (should (s3-manager-test--wait
                         (lambda () (eq s3-manager--status 'error)))))
              (s3-manager-test--with-fake-aws
                  (:stdout (s3-manager-test--fixture "list-objects-root.json")
                   :argv-file argv-file)
                (s3-manager-load-more)
                (should (s3-manager-test--wait
                         (lambda () (null s3-manager--status))))))
            (should (equal (mapcar (lambda (r)
                                     (alist-get 'ContinuationToken
                                                (s3-manager-test--parameters r)))
                                   (s3-manager-test--argv-records argv-file))
                           '("tok-1" "tok-1")))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-marks-follow-their-rows-through-a-sort ()
  "Sorting by Size, then reversing, repaints every row; each tag stays on its own object."
  (s3-manager-test--check-marks-after
   (lambda ()
     (tabulated-list-sort 0)
     (tabulated-list-sort 0))))

(ert-deftest s3-manager-test-marks-follow-their-rows-through-a-widen ()
  "Widening a column repaints every row; each tag stays on its own object."
  (s3-manager-test--check-marks-after
   (lambda ()
     (tabulated-list-sort 0)
     (s3-manager-test--goto-key "a.txt")
     (move-to-column 4)
     (tabulated-list-widen-current-column 2))))

(ert-deftest s3-manager-test-unmarking-then-sorting-leaves-no-tag ()
  "Once every mark is removed, a re-sort leaves no tag on any row."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-mark-delete)
    (s3-manager-test--goto-key "b.txt")
    (s3-manager-mark)
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-unmark)
    (s3-manager-test--goto-key "b.txt")
    (s3-manager-unmark)
    (tabulated-list-sort 0)
    (should (zerop (hash-table-count s3-manager--marks)))
    (should-not (s3-manager-test--tagged))
    (should (equal (seq-uniq (mapcar #'cdr (s3-manager-test--tags)))
                   '(" ")))))


;;;; Deletion

(ert-deftest s3-manager-test-delete-parameters ()
  "The parameters are JSON naming the bucket and each key, so keys need no escaping by us."
  (let ((json (s3-manager--json
               (s3-manager--delete-parameters "media" '("a/b.txt" "we\"ird\nkey")))))
    (should (equal json
                   "{\"Bucket\":\"media\",\"Delete\":{\"Objects\":[{\"Key\":\"a/b.txt\"},{\"Key\":\"we\\\"ird\\nkey\"}]}}"))))

(ert-deftest s3-manager-test-execute-argv ()
  (let ((argv-file (make-temp-file "s3-del-argv")))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager--goto-entry
           (car (seq-filter (lambda (e) (equal (s3-manager-entry-key e) "a.txt"))
                            s3-manager--entries)))
          (s3-manager-mark-delete)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws
                (:stdout (s3-manager-test--fixture "delete-objects-ok.json")
                 :argv-file argv-file)
              (s3-manager-execute)
              (should (s3-manager-test--wait
                       (lambda ()
                         (zerop (hash-table-count s3-manager--marks)))))))
          (let ((argv (car (s3-manager-test--argv-records argv-file))))
            (should (equal (seq-take argv 6)
                           '("--profile" "production"
                             "--no-cli-pager" "--no-cli-auto-prompt"
                             "s3api" "delete-objects")))
            (should (equal (s3-manager-test--parameters argv)
                           '((Bucket . "media")
                             (Delete . ((Objects . (((Key . "a.txt")))))))))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-execute-refuses-without-marks ()
  (s3-manager-test--in-many-buffer
    (should-error (s3-manager-execute) :type 'user-error)))

(ert-deftest s3-manager-test-execute-aborts-on-refusal ()
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry
     (car (seq-filter (lambda (e) (eq (s3-manager-entry-type e) 'object))
                      s3-manager--entries)))
    (s3-manager-mark-delete)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
      (should-error (s3-manager-execute) :type 'user-error))
    ;; The marks are still there, so the user can reconsider.
    (should (= 1 (length (s3-manager-test--flagged-keys))))))

(ert-deftest s3-manager-test-delete-prompt-says-what-it-destroys ()
  "The delete question gives the count, the listing and the names it will delete."
  (let ((asked nil))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (setq asked p) nil))
              ((symbol-function 'message) #'ignore))
      (s3-manager-test--in-many-buffer
        (s3-manager-test--goto-key "a.txt")
        (s3-manager-mark-delete)
        (should-error (s3-manager-execute) :type 'user-error)
        (should (string-match-p
                 (regexp-quote "Delete 1 object from s3://media/ (a.txt)? ") asked))
        (s3-manager-test--goto-key "b.txt")
        (s3-manager-mark-delete)
        (should-error (s3-manager-execute) :type 'user-error)
        (should (string-match-p
                 (regexp-quote "Delete 2 objects from s3://media/ (a.txt, b.txt)? ") asked))))))

(ert-deftest s3-manager-test-delete-prompt-names-three-then-an-ellipsis ()
  "Four flagged objects name three of them and say there are more."
  (let ((asked nil))
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (setq asked p) nil))
              ((symbol-function 'message) #'ignore))
      (s3-manager-test--in-listing "list-objects-four.json"
        (dolist (key '("a.txt" "b.txt" "c.txt" "d.txt"))
          (s3-manager-test--goto-key key)
          (s3-manager-mark-delete))
        (should-error (s3-manager-execute) :type 'user-error)
        (should (string-match-p
                 (regexp-quote "Delete 4 objects from s3://media/ (a.txt, b.txt, c.txt, …)? ")
                 asked))))))

(ert-deftest s3-manager-test-delete-refuses-when-only-general-marks-exist ()
  "A general mark is not a flag, so x says nothing is flagged and deletes nothing."
  (let ((argv-file (make-temp-file "s3-del-argv"))
        (asked nil))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-key "a.txt")
          (s3-manager-mark)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (p) (setq asked p) t))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (should (string-match-p
                       "Nothing flagged"
                       (cadr (should-error (s3-manager-execute)
                                           :type 'user-error))))))
          (should-not asked)
          (should-not (s3-manager-test--argv-records argv-file)))
      (delete-file argv-file))))


(ert-deftest s3-manager-test-partial-delete-is-not-reported-as-success ()
  "`delete-objects' exits 0 even when individual keys fail.

The Errors array has to be read on the success path; ignoring it would
report a partial deletion as a complete one."
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
  (let ((messages nil))
    (s3-manager-test--in-many-buffer
      (dolist (key '("a.txt" "b.txt" "c.txt"))
        (s3-manager-test--goto-key key)
        (s3-manager-mark-delete))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages))))
        (s3-manager-test--with-fake-aws
            (:stdout (s3-manager-test--fixture "delete-objects-partial.json"))
          (s3-manager-execute)
          (should (s3-manager-test--wait
                   (lambda () (seq-find (lambda (m) (string-match-p "failed" m))
                                        messages)))))))
    (should (seq-find (lambda (m) (string-match-p "deleted 2, 1 failed" m))
                      messages))
    (should (get-buffer "*S3 Manager Error*"))
    (with-current-buffer "*S3 Manager Error*"
      (should (string-match-p "AccessDenied" (buffer-string)))
      (should (string-match-p "c\\.txt" (buffer-string)))))
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*")))

(defmacro s3-manager-test--in-flagged (keys &rest body)
  "Run BODY in a root listing whose object KEYS are all flagged for deletion.
Only the entries and the marks exist; no rows are printed."
  (declare (indent 1))
  `(with-temp-buffer
     (s3-manager-mode)
     (setq s3-manager--profile "production"
           s3-manager--bucket "media"
           s3-manager--prefix "")
     (setq tabulated-list-format s3-manager--object-list-format)
     (tabulated-list-init-header)
     (let ((keys ,keys))
       (setq s3-manager--entries
             (mapcar (lambda (key)
                       (s3-manager-entry--create
                        :type 'object :key key :display-name key))
                     keys))
       (dolist (key keys)
         (puthash key s3-manager--delete-char s3-manager--marks)))
     ,@body))

(defun s3-manager-test--sent-keys (argv)
  "Return the keys in the Delete parameters of the delete-objects ARGV, in order."
  (mapcar (lambda (object) (alist-get 'Key object))
          (alist-get 'Objects
                     (alist-get 'Delete (s3-manager-test--parameters argv)))))

(defun s3-manager-test--delete-stub (answer calls)
  "Return a stand-in for `s3-manager--aws-async' that answers delete-objects.
ANSWER is called with the call number and the chunk's keys, and returns
\\=(:ok RESPONSE) or \\=(:error ERR).  Every command is pushed onto the
list in the car of CALLS, answered or not."
  (let ((number 0))
    (lambda (args &rest props)
      (push args (car calls))
      (when (equal (nth 1 args) "delete-objects")
        (setq number (1+ number))
        (let ((outcome (funcall answer number
                                (s3-manager-test--sent-keys args))))
          (if (eq (car outcome) :ok)
              (funcall (plist-get props :on-success) (cadr outcome))
            (funcall (plist-get props :on-error) (cadr outcome))))))))

(defun s3-manager-test--numbered-keys (count)
  "Return COUNT keys, k1 to kCOUNT, in order."
  (mapcar (lambda (i) (format "k%d" i)) (number-sequence 1 count)))

(ert-deftest s3-manager-test-execute-sends-2500-keys-in-three-calls ()
  "2500 flagged keys go out as 1000, 1000 and 500, in listing order."
  (let ((keys (s3-manager-test--numbered-keys 2500))
        (argv-file (make-temp-file "s3-batch-argv"))
        (messages nil))
    (unwind-protect
        (s3-manager-test--in-flagged keys
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (s3-manager-test--with-fake-aws (:stdout "{}" :argv-file argv-file)
              (s3-manager-execute)
              (should (s3-manager-test--wait
                       (lambda ()
                         (seq-find (lambda (m) (string-match-p "deleted 2500 objects" m))
                                   messages))))))
          (let ((calls (seq-filter (lambda (argv) (member "delete-objects" argv))
                                   (s3-manager-test--argv-records argv-file))))
            (should (equal (mapcar (lambda (argv)
                                     (length (s3-manager-test--sent-keys argv)))
                                   calls)
                           '(1000 1000 500)))
            (should (equal (apply #'append
                                  (mapcar #'s3-manager-test--sent-keys calls))
                           keys)))
          (should (zerop (hash-table-count s3-manager--marks)))
          (should (string-match-p "deleted 2500 objects" (car messages))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-execute-counts-refusals-in-the-first-and-last-batch ()
  "Keys refused in two of three batches are both counted and named, and stay flagged."
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
  (let ((keys (s3-manager-test--numbered-keys 2500))
        (calls (list nil))
        (messages nil))
    (unwind-protect
        (s3-manager-test--in-flagged keys
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages)))
                    ((symbol-function 's3-manager--aws-async)
                     (s3-manager-test--delete-stub
                      (lambda (_number sent)
                        (list :ok
                              (list (cons 'Errors
                                          (mapcar (lambda (key)
                                                    (list (cons 'Key key)
                                                          (cons 'Code "AccessDenied")
                                                          (cons 'Message "Access Denied")))
                                                  (seq-filter
                                                   (lambda (key)
                                                     (member key '("k5" "k2400")))
                                                   sent))))))
                      calls)))
            (s3-manager-execute))
          (should (seq-find (lambda (m)
                              (equal m "S3: deleted 2498, 2 failed -- see *S3 Manager Error*"))
                            messages))
          (should (= 2 (hash-table-count s3-manager--marks)))
          (should (gethash "k5" s3-manager--marks))
          (should (gethash "k2400" s3-manager--marks))
          (with-current-buffer "*S3 Manager Error*"
            (should (string-match-p "\\_<k5\\_>" (buffer-string)))
            (should (string-match-p "\\_<k2400\\_>" (buffer-string)))))
      (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*")))))

(ert-deftest s3-manager-test-execute-stops-at-a-failed-batch ()
  "A failed request ends the run: no third call, and the rest stays flagged."
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
  (let ((keys (s3-manager-test--numbered-keys 2500))
        (calls (list nil))
        (messages nil))
    (unwind-protect
        (s3-manager-test--in-flagged keys
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages)))
                    ((symbol-function 's3-manager--aws-async)
                     (s3-manager-test--delete-stub
                      (lambda (number _sent)
                        (if (= number 2)
                            (list :error
                                  (list 's3-manager-cli-error "delete-objects" 255
                                        "An error occurred (InternalError) when calling the DeleteObjects operation"))
                          (list :ok nil)))
                      calls)))
            (s3-manager-execute))
          (should (= 2 (seq-count (lambda (argv) (member "delete-objects" argv))
                                  (car calls))))
          (should (seq-find (lambda (argv) (member "list-objects-v2" argv))
                            (car calls)))
          (should (seq-find (lambda (m)
                              (equal m "S3: deleted 1000, 1500 failed -- see *S3 Manager Error*"))
                            messages))
          (with-current-buffer "*S3 Manager Error*"
            (should (string-match-p "^=== .*  delete-objects$" (buffer-string)))
            (should (string-match-p "InternalError" (buffer-string))))
          (should (= 1500 (hash-table-count s3-manager--marks)))
          (should (gethash "k1001" s3-manager--marks))
          (should-not (gethash "k1000" s3-manager--marks)))
      (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*")))))

(defun s3-manager-test--delete-argument-bytes (bucket keys)
  "Return the size in bytes of the whole `--cli-input-json' argument for KEYS."
  (string-bytes
   (cadr (member "--cli-input-json"
                 (s3-manager--s3api-args
                  "delete-objects" (s3-manager--delete-parameters bucket keys))))))

(ert-deftest s3-manager-test-delete-batches-fit-the-argument-limit ()
  "Every batch's whole JSON argument fits the limit; order and content survive the split."
  (let* ((bucket (make-string 255 ?b))
         (long (cl-loop for i below 1000
                        collect (format "%s%04d" (make-string 196 ?x) i)))
         (keys (append '("we\"ird\nkey" "café/ñ.txt" "日本語/キー") long))
         (batches (s3-manager--delete-batches bucket keys)))
    (should (> (length batches) 1))
    (should (equal (apply #'append batches) keys))
    (dolist (batch batches)
      (should (<= (length batch) s3-manager--delete-batch-size))
      (should (<= (s3-manager-test--delete-argument-bytes bucket batch)
                  s3-manager--delete-payload-limit)))))

(ert-deftest s3-manager-test-delete-batches-of-short-keys-cap-at-1000 ()
  (let ((batches (s3-manager--delete-batches
                  "media" (s3-manager-test--numbered-keys 1001))))
    (should (equal (mapcar #'length batches) '(1000 1)))))

(ert-deftest s3-manager-test-delete-batches-give-an-oversize-key-its-own-batch ()
  (let* ((big (make-string (+ s3-manager--delete-payload-limit 100) ?b))
         (batches (s3-manager--delete-batches "media" (list "a" big "c"))))
    (should (equal batches (list (list "a") (list big) (list "c"))))
    (should-not (s3-manager--delete-batches "media" nil))))

(ert-deftest s3-manager-test-execute-leaves-a-plain-mark-alone ()
  "`x' acts on the flags only: a general mark on another row survives."
  (let ((argv-file (make-temp-file "s3-star-argv")))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-key "a.txt")
          (s3-manager-mark-delete)
          (s3-manager-test--goto-key "b.txt")
          (s3-manager-mark)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws
                (:stdout (s3-manager-test--fixture "delete-objects-ok.json")
                 :argv-file argv-file)
              (s3-manager-execute)
              (should (s3-manager-test--wait
                       (lambda () (not (gethash "a.txt" s3-manager--marks)))))))
          (should (eql (gethash "b.txt" s3-manager--marks) s3-manager--mark-char)))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-execute-forgets-marks-only-where-it-ran ()
  "A batch that lands after the user moved on drops its listings and flags
only in the listing it ran from; marks in the prefix now shown survive."
  (let ((messages nil)
        (argv-file (make-temp-file "s3-move-argv")))
    (unwind-protect
        (s3-manager-test--in-flagged '("a/x.txt" "a/y.txt")
          (setq s3-manager--prefix "a/")
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (s3-manager-test--with-fake-aws
                (:stdout (s3-manager-test--fixture "delete-objects-ok.json")
                 :delay "0.3" :argv-file argv-file)
              (s3-manager--cache-put '("production" nil "media" "a/") nil nil nil)
              (s3-manager--cache-put '("production" nil "media" "") nil nil nil)
              (s3-manager-execute)
              (s3-manager--set-prefix "b/")
              (puthash "b/c.txt" s3-manager--mark-char s3-manager--marks)
              (should (s3-manager-test--wait
                       (lambda ()
                         (seq-find (lambda (m) (string-match-p "deleted 2 objects" m))
                                   messages))))
              (should (null (s3-manager--cache-get '("production" nil "media" "a/"))))
              (should (null (s3-manager--cache-get '("production" nil "media" ""))))
              (should (eql (gethash "b/c.txt" s3-manager--marks)
                           s3-manager--mark-char)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-delete-error-report-replays-only-the-refused-key ()
  "The command in the error report names the profile and endpoint, and only the refused key."
  (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
  (let ((messages nil)
        (s3-manager-endpoint-url "https://minio.example.com")
        (s3-manager-endpoint-alist nil))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (dolist (key '("a.txt" "b.txt" "c.txt"))
            (s3-manager-test--goto-key key)
            (s3-manager-mark-delete))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (s3-manager-test--with-fake-aws
                (:stdout (s3-manager-test--fixture "delete-objects-partial.json"))
              (s3-manager-execute)
              (should (s3-manager-test--wait
                       (lambda ()
                         (seq-find (lambda (m) (string-match-p "failed" m))
                                   messages))))))
          (with-current-buffer "*S3 Manager Error*"
            (let ((text (buffer-string)))
              (should (string-match-p (regexp-quote "--profile production") text))
              (should (string-match-p
                       (regexp-quote "--endpoint-url https://minio.example.com")
                       text))
              (should (string-match-p "c\\.txt" text))
              (should-not (string-match-p "a\\.txt" text))
              (should-not (string-match-p "b\\.txt" text)))))
      (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*")))))

(ert-deftest s3-manager-test-delete-object-argv-and-confirmation ()
  (let ((argv-file (make-temp-file "s3-del1-argv"))
        (prompts nil))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager--goto-entry
           (car (seq-filter (lambda (e) (equal (s3-manager-entry-key e) "b.txt"))
                            s3-manager--entries)))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (prompt) (push prompt prompts) t))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws (:stdout "{}" :argv-file argv-file)
              (s3-manager-delete)
              (should (= 2 (length (s3-manager-test--wait-for-argv
                                    argv-file 2))))))
          ;; The prompt names the full URI, not a bare key.
          (should (seq-find (lambda (p) (string-match-p "s3://media/b\\.txt" p))
                            prompts))
          (let ((records (s3-manager-test--argv-records argv-file)))
            (should (equal (seq-take (car records) 6)
                           '("--profile" "production"
                             "--no-cli-pager" "--no-cli-auto-prompt"
                             "s3api" "delete-object")))
            (should (equal (s3-manager-test--parameters (car records))
                           '((Bucket . "media") (Key . "b.txt"))))
            (should (equal (last (car records) 2) '("--output" "json")))
            ;; And the listing was re-read afterwards.
            (should (member "list-objects-v2" (cadr records)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-recursive-delete-demands-a-typed-yes ()
  "The one unbounded destructive operation must not ride on one keystroke."
  (let ((argv-file (make-temp-file "s3-rm-argv"))
        (used-yes-or-no nil))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager--goto-entry (s3-manager--directory-entry "sub/" ""))
          (cl-letf (((symbol-function 'y-or-n-p)
                     (lambda (&rest _) (error "y-or-n-p is too weak here")))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (prompt) (setq used-yes-or-no prompt) t))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (s3-manager-delete)
              (should (s3-manager-test--wait-for-argv argv-file 1))))
          (should used-yes-or-no)
          (should (string-match-p "Recursively delete ALL" used-yes-or-no))
          (let ((records (s3-manager-test--argv-records argv-file)))
            (should (equal (car records)
                           '("--profile" "production"
                             "--no-cli-pager" "--no-cli-auto-prompt"
                             "s3" "rm" "s3://media/sub/"
                             "--recursive" "--only-show-errors")))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-recursive-delete-abort ()
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry (s3-manager--directory-entry "sub/" ""))
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil)))
      (should-error (s3-manager-delete) :type 'user-error))))

(ert-deftest s3-manager-test-recursive-delete-purges-the-cache-below ()
  "Everything at or under the deleted prefix must be forgotten.

And so must the listing that was showing it.  The deleted prefix sits
*below* that listing, so purging at-and-under the prefix alone leaves
the parent cached -- and the refresh then redisplays a prefix that no
longer exists.  Found by watching a real recursive delete: every object
was gone from S3, yet the row was still on screen."
  (let ((messages nil))
    (s3-manager-test--in-many-buffer
      (s3-manager--goto-entry (s3-manager--directory-entry "sub/" ""))
      (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages)))
                ((symbol-function 's3-manager--reload) #'ignore))
        (s3-manager-test--with-fake-aws (:stdout "")
          (dolist (prefix '("" "sub/" "sub/deep/" "other/"))
            (s3-manager--cache-put (list "production" nil "media" prefix)
                                   nil nil nil))
          (s3-manager-delete)
          (should (s3-manager-test--wait
                   (lambda ()
                     (seq-find (lambda (m) (string-match-p "deleted everything" m))
                               messages))))
          (should (null (s3-manager--cache-get '("production" nil "media" "sub/"))))
          (should (null (s3-manager--cache-get '("production" nil "media" "sub/deep/"))))
          ;; The listing being shown, which contained the row.
          (should (null (s3-manager--cache-get '("production" nil "media" ""))))
          ;; Unrelated prefixes are untouched.
          (should (s3-manager--cache-get '("production" nil "media" "other/"))))))))

(ert-deftest s3-manager-test-single-delete-invalidates-its-listing ()
  "The listing the object was shown in goes, and so does its parent's.
Unrelated prefixes stay cached."
  (let ((messages nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-key "b.txt")
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) messages)))
                ((symbol-function 's3-manager--reload) #'ignore))
        (s3-manager-test--with-fake-aws (:stdout "{}")
          (dolist (prefix '("" "a/" "b/"))
            (s3-manager--cache-put (list "production" nil "media" prefix)
                                   nil nil nil))
          (s3-manager-delete)
          (should (s3-manager-test--wait
                   (lambda ()
                     (seq-find (lambda (m) (equal m "S3: deleted s3://media/b.txt"))
                               messages))))
          (should (null (s3-manager--cache-get '("production" nil "media" ""))))
          (should (s3-manager--cache-get '("production" nil "media" "a/")))
          (should (s3-manager--cache-get '("production" nil "media" "b/"))))))))

(ert-deftest s3-manager-test-single-delete-answered-no-calls-nothing ()
  (let ((argv-file (make-temp-file "s3-del-no-argv")))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-key "b.txt")
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
            (s3-manager-test--with-fake-aws (:stdout "{}" :argv-file argv-file)
              (should-error (s3-manager-delete) :type 'user-error)
              (s3-manager-test--wait #'ignore 0.3)
              (should-not (s3-manager-test--argv-records argv-file)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-single-delete-drops-the-flag-on-success ()
  (let ((argv-file (make-temp-file "s3-del-ok-argv")) (messages nil))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-key "b.txt")
          (s3-manager-mark-delete)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (s3-manager-test--with-fake-aws (:stdout "{}" :argv-file argv-file)
              (s3-manager-test--goto-key "b.txt")
              (s3-manager-delete)
              (should (= 2 (length (s3-manager-test--wait-for-argv argv-file 2))))))
          (should-not (gethash "b.txt" s3-manager--marks))
          (should (member "S3: deleted s3://media/b.txt" messages)))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-single-delete-keeps-the-flag-when-it-fails ()
  "A refused delete is reported, its flag kept, and the listing re-read."
  (let ((argv-file (make-temp-file "s3-del-fail-argv")) (messages nil))
    (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-key "b.txt")
          (s3-manager-mark-delete)
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (s3-manager-test--with-fake-aws
                (:stdout "" :exit 1 :argv-file argv-file
                 :stderr "An error occurred (AccessDenied) when calling the DeleteObject operation: denied")
              (s3-manager-test--goto-key "b.txt")
              (s3-manager-delete)
              (should (= 2 (length (s3-manager-test--wait-for-argv argv-file 2))))))
          (should (eql (gethash "b.txt" s3-manager--marks) s3-manager--delete-char))
          (should (seq-find (lambda (m) (string-match-p "see \\*S3 Manager Error\\*" m))
                            messages))
          (with-current-buffer "*S3 Manager Error*"
            (should (string-match-p "AccessDenied" (buffer-string)))
            ;; The re-listing fails with the same stderr, so only the delete's
            ;; own report names the operation that was refused.
            (should (string-match-p "^=== .*  delete-object$" (buffer-string)))
            (should (string-match-p "^command +: .*s3api delete-object"
                                    (buffer-string)))))
      (delete-file argv-file)
      (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*")))))

(ert-deftest s3-manager-test-deleting-the-last-object-drops-the-parent-listing ()
  "Once `only/' is empty, the root listing that shows it must be re-read."
  (let ((argv-file (make-temp-file "s3-del-last-argv")))
    (unwind-protect
        (with-temp-buffer
          (s3-manager-mode)
          (setq s3-manager--profile "production" s3-manager--bucket "media"
                s3-manager--prefix "only/")
          (setq tabulated-list-format s3-manager--object-list-format)
          (tabulated-list-init-header)
          (s3-manager-test--render (s3-manager-test--json "list-objects-only.json"))
          (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws (:stdout "{}" :argv-file argv-file)
              (dolist (prefix '("" "only/"))
                (s3-manager--cache-put (list "production" nil "media" prefix)
                                       nil nil nil))
              (s3-manager-test--goto-key "only/x.txt")
              (s3-manager-delete)
              (should (= 2 (length (s3-manager-test--wait-for-argv argv-file 2))))
              (should (null (s3-manager--cache-get
                             '("production" nil "media" "")))))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-failed-recursive-delete-rereads-what-it-touched ()
  "Exit 1 means some objects were removed, so the listing and the cached
listings under the prefix are dropped and re-read, not kept."
  (let ((argv-file (make-temp-file "s3-rmfail-argv")) (messages nil))
    (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*"))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager--goto-entry (s3-manager--directory-entry "sub/" ""))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) messages))))
            (s3-manager-test--with-fake-aws
                (:exit 1 :stderr "boom: partial failure" :argv-file argv-file)
              (dolist (prefix '("sub/" "sub/deep/" "other/"))
                (s3-manager--cache-put (list "production" nil "media" prefix)
                                       nil nil nil))
              (s3-manager-delete)
              (should (s3-manager-test--wait
                       (lambda ()
                         (seq-find (lambda (m) (string-match-p "see \\*S3" m))
                                   messages))))
              (should (s3-manager-test--wait-for-argv argv-file 2))
              (should (null (s3-manager--cache-get '("production" nil "media" "sub/"))))
              (should (null (s3-manager--cache-get
                             '("production" nil "media" "sub/deep/"))))
              (should (s3-manager--cache-get '("production" nil "media" "other/")))))
          (with-current-buffer "*S3 Manager Error*"
            (should (string-match-p "boom: partial failure" (buffer-string)))
            (should (string-match-p "^=== .*  s3 rm --recursive$" (buffer-string)))
            (should (string-match-p "^command +: .*s3 rm s3://media/sub/"
                                    (buffer-string)))))
      (delete-file argv-file)
      (when (get-buffer "*S3 Manager Error*") (kill-buffer "*S3 Manager Error*")))))

(ert-deftest s3-manager-test-delete-refuses-in-the-bucket-list ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket nil)
    (should-error (s3-manager-delete) :type 'user-error)
    (should-error (s3-manager-execute) :type 'user-error)))

(ert-deftest s3-manager-test-delete-keys-are-bound ()
  (should (eq (keymap-lookup s3-manager-mode-map "d") #'s3-manager-mark-delete))
  (should (eq (keymap-lookup s3-manager-mode-map "u") #'s3-manager-unmark))
  (should (eq (keymap-lookup s3-manager-mode-map "U") #'s3-manager-unmark-all))
  (should (eq (keymap-lookup s3-manager-mode-map "x") #'s3-manager-execute))
  (should (eq (keymap-lookup s3-manager-mode-map "D") #'s3-manager-delete)))


;;;; Batch robustness

(ert-deftest s3-manager-test-repeated-names-each-appear-once ()
  "The clashing names go into a prompt, so each must be named once.
Both call sites feed the result to `string-join', and a name repeated
per occurrence would read as more collisions than there are."
  (should (equal (s3-manager--repeated '("a" "b" "a" "c" "b" "a")) '("a" "b")))
  (should (equal (s3-manager--repeated '("x.txt" "x.txt")) '("x.txt")))
  (should (null (s3-manager--repeated '("a" "b" "c"))))
  (should (null (s3-manager--repeated nil))))

(ert-deftest s3-manager-test-dired-upload-refuses-duplicate-names ()
  "Two marked files with the same name would race on one key.
Keys come from the leaf, so /a/x.txt and /b/x.txt both write
PREFIX/x.txt.  The overwrite probe cannot see it -- neither key exists
yet -- so it has to be refused up front."
  (skip-unless (require 'dired nil t))
  (s3-manager-test--in-object-buffer
    (let ((s3-buffer (current-buffer))
          (a (make-temp-file "s3-dup-a" t))
          (b (make-temp-file "s3-dup-b" t)))
      (unwind-protect
          (progn
            (write-region "1\n" nil (expand-file-name "x.txt" a) nil 'silent)
            (write-region "2\n" nil (expand-file-name "x.txt" b) nil 'silent)
            (with-temp-buffer
              (dired-mode)
              (cl-letf (((symbol-function 'dired-get-marked-files)
                         (lambda (&rest _)
                           (list (expand-file-name "x.txt" a)
                                 (expand-file-name "x.txt" b))))
                        ((symbol-function 's3-manager--dired-target)
                         (lambda () s3-buffer)))
                (should-error (s3-manager-dired-upload) :type 'user-error))))
        (delete-directory a t)
        (delete-directory b t)))))

(ert-deftest s3-manager-test-upload-batch-survives-an-unreadable-source ()
  "One vanished file must not abandon the rest of the batch.
`s3-manager--upload-start' signals for an unreadable source, and from
inside the loop that unwound it: the later files were never attempted,
no refresh ran, and no summary was printed."
  (let ((present (make-temp-file "s3-batch" nil ".txt" "x\n"))
        (gone (make-temp-file "s3-batch-gone" nil ".txt" "x\n"))
        (also (make-temp-file "s3-batch-also" nil ".txt" "x\n"))
        (said nil))
    (delete-file gone)
    (unwind-protect
        (s3-manager-test--with-fresh-error-buffer
          (s3-manager-test--in-object-buffer
            (cl-letf (((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) said))))
              (s3-manager-test--with-fake-aws (:stdout "")
                ;; The vanished one is in the middle.
                (s3-manager--upload-batch (list present gone also) "")
                (should (s3-manager-test--wait
                         (lambda ()
                           (seq-find (lambda (m)
                                       (string-match-p "uploaded" m))
                                     said)))))))
          ;; Both survivors were attempted, and the summary is honest.
          (should (seq-find (lambda (m)
                              (string-match-p "uploaded 2, 1 failed" m))
                            said))
          (should (string-match-p "No longer readable"
                                  (s3-manager-test--error-text))))
      (delete-file present)
      (delete-file also))))

(ert-deftest s3-manager-test-upload-batch-runs-at-most-batch-jobs-at-once ()
  "A Dired buffer can hand this hundreds of marked files, and each transfer
holds a process, a pipe and two buffers, so the batch is bounded by
`s3-manager-batch-jobs'."
  (let ((sources (mapcar (lambda (n)
                           (make-temp-file (format "s3-seq-%d-" n) nil ".txt"
                                           "x\n"))
                         '(1 2 3 4)))
        (peak 0) (said nil))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (let ((s3-manager-batch-jobs 2))
            (cl-letf (((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) said))))
              (s3-manager-test--with-fake-aws (:stdout "" :delay "0.2")
                (s3-manager--upload-batch sources "")
                ;; Sample while they run; the predicate never holds, so this
                ;; is a bounded poll rather than an assertion.
                (s3-manager-test--wait
                 (lambda ()
                   (setq peak (max peak (length s3-manager--operations)))
                   nil)
                 1.0)
                (should (s3-manager-test--wait
                         (lambda () (null s3-manager--operations)) 10)))))
          (should (= 2 peak))
          (should (= 1 (length (seq-filter
                                (lambda (m) (string-match-p "uploaded" m))
                                said)))))
      (mapc #'delete-file sources))))

(ert-deftest s3-manager-test-remote-paths-are-refused-both-ways ()
  "TRAMP paths reach neither the upload nor the download prompt's result.
`aws' cannot read or write one, and the download path would create a
directory on the remote host before failing."
  (cl-letf (((symbol-function 'read-file-name)
             (lambda (&rest _) "/ssh:host:/tmp/thing.txt"))
            ((symbol-function 'file-remote-p)
             (lambda (name &rest _) (string-prefix-p "/ssh:" name))))
    (should-error (s3-manager--upload-source) :type 'user-error)
    (should-error (s3-manager--read-destination-file "thing.txt")
                  :type 'user-error)))


;;;; Deadlines on unbounded commands

(ert-deftest s3-manager-test-unbounded-commands-take-the-transfer-timeout ()
  "Anything whose duration is set by the data, not by the service, must
use `s3-manager-transfer-timeout'.  A recursive delete and either dry
run can all outlast `s3-manager-timeout', and being killed mid-delete
and told \"No response after 120 seconds\" is the worst of both."
  (let ((seen nil))
    (cl-letf (((symbol-function 's3-manager--aws-async)
               (lambda (args &rest plist)
                 (push (cons (nth 1 args)
                             (list (plist-member plist :timeout)
                                   (plist-get plist :timeout)))
                       seen)
                 nil))
              ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
              ((symbol-function 'message) #'ignore))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-directory)
        (s3-manager--delete-prefix "images/")
        (s3-manager-delete-recursive-dry-run))
      (s3-manager-test--with-upload-source source
        (s3-manager-test--in-object-buffer
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) source)))
            (s3-manager-upload-dry-run)))))
    (should (= 3 (length seen)))
    (dolist (entry seen)
      ;; Present, and nil -- inheriting the default by omission is the bug.
      (should (nth 1 entry))
      (should (null (nth 2 entry))))))

(ert-deftest s3-manager-test-mode-line-quotes-percent-in-progress ()
  "Progress text is re-read as a mode-line construct, so a `%' in an
object key must not be expanded.  `s3-manager--quote-percent' exists for
this and the header line already used it; this path did not."
  (let ((proc (s3-manager-test--fake-operation "upload")))
    (unwind-protect
        (with-temp-buffer
          (s3-manager-mode)
          (setq s3-manager--operations (list proc)
                s3-manager--transfer-status "upload: sale-50%-off.png")
          ;; `format-mode-line' needs a live window and returns "" in batch, so
          ;; assert the contract directly: the `%' is doubled on the way out.
          (let ((fragment (s3-manager--mode-line-status)))
            (should (string-match-p "sale-50%%-off\\.png" fragment))
            (should-not (string-match-p "50%-off" fragment))))
      (delete-process proc))))


;;;; Dired interoperability

(ert-deftest s3-manager-test-dwim-directory-follows-the-option ()
  "A visible Dired buffer decides the default, but only when
`dired-dwim-target' is on: nil there means the user does not want it."
  (skip-unless (require 'dired-aux nil t))
  (cl-letf (((symbol-function 'dired-dwim-target-directory)
             (lambda () "/tmp/from-dired/")))
    (let ((dired-dwim-target t))
      (should (equal (s3-manager--dwim-directory) "/tmp/from-dired/")))
    (let ((dired-dwim-target nil))
      (should (null (s3-manager--dwim-directory))))))

(ert-deftest s3-manager-test-local-default-prefers-the-dired-window ()
  "Both directions default to the other window, falling back to the
download directory when there is no Dired buffer to borrow from."
  (cl-letf (((symbol-function 's3-manager--dwim-directory)
             (lambda () "/tmp/from-dired")))
    (should (equal (s3-manager--local-default-directory) "/tmp/from-dired/")))
  (cl-letf (((symbol-function 's3-manager--dwim-directory) (lambda () nil)))
    (let ((s3-manager-download-directory "/tmp/downloads"))
      (should (equal (s3-manager--local-default-directory) "/tmp/downloads/")))))

(ert-deftest s3-manager-test-download-defaults-to-the-dired-window ()
  "`G' offers the Dired directory rather than `s3-manager-download-directory'."
  (let ((offered nil)
        (target (file-name-as-directory (make-temp-file "s3-dired" t))))
    (unwind-protect
        (cl-letf (((symbol-function 's3-manager--dwim-directory)
                   (lambda () target))
                  ((symbol-function 'read-file-name)
                   (lambda (_prompt dir &rest _)
                     (setq offered dir)
                     (expand-file-name "README.md" dir))))
          (let ((s3-manager-download-directory "/tmp/never-used/"))
            (s3-manager--read-destination-file "README.md"))
          (should (equal offered target)))
      (delete-directory target t))))

(ert-deftest s3-manager-test-upload-defaults-to-the-dired-window ()
  "`P' offers the same directory, so the two-window workflow is symmetric."
  (let ((offered nil)
        (source (make-temp-file "s3-upload" nil ".txt" "x\n")))
    (unwind-protect
        (cl-letf (((symbol-function 's3-manager--dwim-directory)
                   (lambda () "/tmp/from-dired"))
                  ((symbol-function 'read-file-name)
                   (lambda (_prompt dir &rest _) (setq offered dir) source)))
          (s3-manager--upload-source)
          (should (equal offered "/tmp/from-dired/")))
      (delete-file source))))


;;;; C copies to the other window

(ert-deftest s3-manager-test-copy-key-is-bound ()
  (should (eq (keymap-lookup s3-manager-mode-map "C") #'s3-manager-copy)))

(ert-deftest s3-manager-test-copy-dispatches-on-the-entry-type ()
  "`C' means copy, and the entry decides whether that is recursive.
Choosing between `G' and `R' by hand is the thing this removes."
  (let ((called nil))
    (cl-letf (((symbol-function 's3-manager--download)
               (lambda (entries) (setq called (cons 'get entries))))
              ((symbol-function 's3-manager-get-recursive)
               (lambda () (setq called 'recursive))))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-object)
        (s3-manager-copy)
        ;; Nothing is marked, so the download gets exactly the row under the
        ;; cursor -- one entry, not the whole listing.
        (should (eq (car called) 'get))
        (should (equal (mapcar #'s3-manager-entry-key (cdr called))
                       (list (s3-manager-entry-key
                              (s3-manager--entry-at-point)))))
        (s3-manager-test--goto-directory)
        (s3-manager-copy)
        (should (eq called 'recursive))))))

(ert-deftest s3-manager-test-copy-refuses-in-the-bucket-list ()
  (let ((called nil))
    (cl-letf (((symbol-function 's3-manager--download)
               (lambda (_entries) (setq called t))))
      (with-temp-buffer
        (s3-manager-mode)
        (setq s3-manager--bucket nil)
        (should-error (s3-manager-copy) :type 'user-error)
        (should (null called))))))

(ert-deftest s3-manager-test-visible-listing-excludes-the-selected-window ()
  "Asked from the S3 buffer itself, the answer is the *other* window."
  (s3-manager-test--in-object-buffer
    (let ((self (current-buffer)))
      (cl-letf (((symbol-function 'window-list)
                 (lambda (&rest _) (list 'w)))
                ((symbol-function 'selected-window) (lambda () 'w))
                ((symbol-function 'window-buffer) (lambda (_) self)))
        (should (null (s3-manager--visible-listing)))))))

(ert-deftest s3-manager-test-dired-copy-uploads-when-a-listing-is-visible ()
  "`C' in Dired uploads when an S3 listing is on screen."
  (skip-unless (require 'dired nil t))
  (let ((uploaded nil) (copied nil))
    (cl-letf (((symbol-function 's3-manager--visible-listing)
               (lambda () (get-buffer-create "*fake s3*")))
              ((symbol-function 's3-manager-dired-upload)
               (lambda () (setq uploaded t)))
              ((symbol-function 'dired-do-copy)
               (lambda (&optional _) (setq copied t))))
      (with-temp-buffer
        (dired-mode)
        (s3-manager-dired-do-copy)
        (should uploaded)
        (should (null copied))))))

(ert-deftest s3-manager-test-dired-copy-falls-back-to-dired ()
  "With no listing on screen it is exactly `dired-do-copy', prefix and all."
  (skip-unless (require 'dired nil t))
  (let ((uploaded nil) (copied 'no))
    (cl-letf (((symbol-function 's3-manager--visible-listing) (lambda () nil))
              ((symbol-function 's3-manager-dired-upload)
               (lambda () (setq uploaded t)))
              ((symbol-function 'dired-do-copy)
               (lambda (&optional arg) (setq copied arg))))
      (with-temp-buffer
        (dired-mode)
        (s3-manager-dired-do-copy 3)
        (should (null uploaded))
        ;; The numeric argument reaches `dired-do-copy' untouched, or `C-u 3 C'
        ;; would silently copy one file instead of three.
        (should (equal copied 3))))))

(ert-deftest s3-manager-test-dired-copy-ignores-a-buried-listing ()
  "An S3 buffer that exists but is in no window must not hijack `C'.
Otherwise an ordinary copy becomes an upload to a bucket the user
cannot see -- which is why the rule is the window layout, not
`buffer-list'."
  (skip-unless (require 'dired nil t))
  (let ((uploaded nil) (copied nil)
        (buried (get-buffer-create "*s3: buried/bucket*")))
    (unwind-protect
        (progn
          (with-current-buffer buried
            (s3-manager-mode)
            (setq s3-manager--bucket "bucket"))
          (cl-letf (((symbol-function 's3-manager-dired-upload)
                     (lambda () (setq uploaded t)))
                    ((symbol-function 'dired-do-copy)
                     (lambda (&optional _) (setq copied t))))
            (with-temp-buffer
              (dired-mode)
              ;; The buffer is live but displayed nowhere.
              (should (null (s3-manager--visible-listing)))
              (s3-manager-dired-do-copy)
              (should (null uploaded))
              (should copied))))
      (kill-buffer buried))))


;;;; Dired batch upload

(defmacro s3-manager-test--with-dired (var files &rest body)
  "Bind VAR to a Dired buffer over a directory holding FILES, run BODY."
  (declare (indent 2))
  `(let ((directory (make-temp-file "s3-dired" t)))
     (unwind-protect
         (progn
           (dolist (name ,files)
             (write-region "x\n" nil (expand-file-name name directory)
                           nil 'silent))
           (let ((,var (dired-noselect directory)))
             (unwind-protect (with-current-buffer ,var ,@body)
               (kill-buffer ,var))))
       (delete-directory directory t))))

(defun s3-manager-test--mark-all ()
  "Mark every file in the current Dired buffer."
  (goto-char (point-min))
  (dired-mark-files-regexp "\\.txt\\'"))

(ert-deftest s3-manager-test-dired-upload-needs-a-dired-buffer ()
  (with-temp-buffer
    (should-error (s3-manager-dired-upload) :type 'user-error)))

(ert-deftest s3-manager-test-dired-upload-needs-an-s3-buffer ()
  "With no listing to upload into there is nothing to ask about."
  (skip-unless (require 'dired nil t))
  (s3-manager-test--with-dired buffer '("a.txt")
    (cl-letf (((symbol-function 'buffer-list) (lambda () nil))
              ((symbol-function 'window-list) (lambda (&rest _) nil)))
      (should-error (s3-manager-dired-upload) :type 'user-error))))

(ert-deftest s3-manager-test-dired-upload-refuses-remote-files ()
  "`aws' cannot read a TRAMP path, so say so rather than let it fail."
  (skip-unless (require 'dired nil t))
  (s3-manager-test--with-dired buffer '("a.txt")
    (cl-letf (((symbol-function 'dired-get-marked-files)
               (lambda (&rest _) '("/ssh:host:/tmp/a.txt"))))
      (should-error (s3-manager--dired-sources) :type 'user-error))))

(ert-deftest s3-manager-test-dired-upload-uploads-every-marked-file ()
  "Three marks produce three probes and three transfers, into the prefix."
  (skip-unless (require 'dired nil t))
  (let ((argv-file (make-temp-file "s3-dired-argv"))
        (asked nil))
    (unwind-protect
        (progn
          (s3-manager-test--with-dired buffer '("a.txt" "b.txt" "c.txt")
            (s3-manager-test--in-object-buffer
              (setq s3-manager--prefix "docs/")
              (let ((s3-buffer (current-buffer)))
                (with-current-buffer buffer
                  (s3-manager-test--mark-all)
                  (cl-letf (((symbol-function 's3-manager--dired-target)
                             (lambda () s3-buffer))
                            ((symbol-function 'yes-or-no-p)
                             (lambda (p) (setq asked p) t))
                            ((symbol-function 'message) #'ignore))
                    (s3-manager-test--with-fake-aws
                        (:stdout "" :argv-file argv-file
                         :head-exit 254
                         :head-stderr s3-manager-test--head-404)
                      (s3-manager-dired-upload)
                      (should (s3-manager-test--wait
                               (lambda ()
                                 (>= (length (s3-manager-test--argv-records
                                              argv-file))
                                     6))))))))))
          (let* ((records (s3-manager-test--argv-records argv-file))
                 (probes (seq-filter (lambda (r) (member "head-object" r))
                                     records))
                 (copies (seq-filter (lambda (r) (member "cp" r)) records)))
            (should (= 3 (length probes)))
            (should (= 3 (length copies)))
            (dolist (copy copies)
              (should (seq-find (lambda (a)
                                  (string-prefix-p "s3://media/docs/" a))
                                copy)))
            ;; One prompt for the batch, not one per file.
            (should (string-match-p "Upload 3 files" asked))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-dired-upload-names-what-it-would-overwrite ()
  "Existing keys are named in the single confirmation."
  (skip-unless (require 'dired nil t))
  (let ((asked nil))
    (s3-manager-test--with-dired buffer '("a.txt")
      (s3-manager-test--in-object-buffer
        (let ((s3-buffer (current-buffer)))
          (with-current-buffer buffer
            (s3-manager-test--mark-all)
            (cl-letf (((symbol-function 's3-manager--dired-target)
                       (lambda () s3-buffer))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (p) (setq asked p) nil))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout ""
                   :head-exit 0
                   :head-stdout (json-serialize '((ContentLength . 10))))
                (s3-manager-dired-upload)
                (should (s3-manager-test--wait (lambda () asked)))))))))
    (should (string-match-p "overwriting 1" asked))))

(ert-deftest s3-manager-test-dired-upload-refreshes-once ()
  "N transfers, one refresh -- not one per file."
  (skip-unless (require 'dired nil t))
  (let ((refreshes 0))
    (s3-manager-test--with-dired buffer '("a.txt" "b.txt")
      (s3-manager-test--in-object-buffer
        (let ((s3-buffer (current-buffer)))
          (with-current-buffer buffer
            (s3-manager-test--mark-all)
            (cl-letf (((symbol-function 's3-manager--dired-target)
                       (lambda () s3-buffer))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 's3-manager--after-upload)
                       (lambda (&rest _) (setq refreshes (1+ refreshes))))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :head-exit 254
                   :head-stderr s3-manager-test--head-404)
                (s3-manager-dired-upload)
                (should (s3-manager-test--wait
                         (lambda () (> refreshes 0))))
                (s3-manager-test--wait #'ignore 0.3)))))))
    (should (= 1 refreshes))))

(ert-deftest s3-manager-test-dired-upload-counts-failures ()
  "A batch is not atomic, so the report says how many failed."
  (skip-unless (require 'dired nil t))
  (let ((said nil))
    (s3-manager-test--with-dired buffer '("a.txt" "b.txt")
      (s3-manager-test--in-object-buffer
        (let ((s3-buffer (current-buffer)))
          (with-current-buffer buffer
            (s3-manager-test--mark-all)
            (cl-letf (((symbol-function 's3-manager--dired-target)
                       (lambda () s3-buffer))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) said))))
              ;; Every `s3 cp' fails; the probes still report 404.
              (s3-manager-test--with-fake-aws
                  (:stderr "upload failed" :exit 1
                   :head-exit 254 :head-stderr s3-manager-test--head-404)
                (s3-manager-dired-upload)
                ;; Wait for the batch summary, not merely for something
                ;; saying "failed": each transfer reports its own failure
                ;; first, so the looser predicate let the assertion run
                ;; before the batch had finished counting.
                (should (s3-manager-test--wait
                         (lambda ()
                           (seq-find (lambda (m) (string-match-p "uploaded" m))
                                     said))))))))))
    (should (seq-find (lambda (m) (string-match-p "uploaded 0, 2 failed" m))
                      said))))


(defconst s3-manager-test--head-404
  (concat "An error occurred (404) when calling the HeadObject operation:"
          " Not Found")
  "The stderr the CLI produces for a key that does not exist.")

(defconst s3-manager-test--head-403
  (concat "An error occurred (403) when calling the HeadObject operation:"
          " Forbidden")
  "The stderr real AWS produces for a key the caller may not look at.")

(defmacro s3-manager-test--with-upload-source (var &rest body)
  "Bind VAR to a readable temporary file and run BODY, then remove it."
  (declare (indent 1))
  `(let ((,var (make-temp-file "s3-upload" nil ".txt" "payload\n")))
     (unwind-protect (progn ,@body)
       (when (file-exists-p ,var) (delete-file ,var)))))

(defun s3-manager-test--dired-upload-question (prepare)
  "Return the question a dired upload asks about the files PREPARE marks.
PREPARE runs in the Dired buffer, over a directory holding a.txt and b.txt."
  (let ((question nil))
    (s3-manager-test--with-dired buffer '("a.txt" "b.txt")
      (funcall prepare)
      (s3-manager-test--in-object-buffer
        (let ((s3-buffer (current-buffer)))
          (with-current-buffer buffer
            (cl-letf (((symbol-function 's3-manager--dired-target)
                       (lambda () s3-buffer))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (p) (setq question p) nil))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :head-exit 254 :head-stderr s3-manager-test--head-404)
                (s3-manager-dired-upload)
                (s3-manager-test--wait (lambda () question))))))))
    question))

(ert-deftest s3-manager-test-dired-upload-asks-a-typed-question ()
  "A batch of plain files is confirmed by a typed answer, never a single key."
  (skip-unless (require 'dired nil t))
  (let ((argv-file (make-temp-file "s3-dired-argv"))
        (typed nil)
        (quick nil))
    (unwind-protect
        (s3-manager-test--with-dired buffer '("a.txt" "b.txt")
          (s3-manager-test--in-object-buffer
            (setq s3-manager--prefix "docs/")
            (let ((s3-buffer (current-buffer)))
              (with-current-buffer buffer
                (s3-manager-test--mark-all)
                (cl-letf (((symbol-function 's3-manager--dired-target)
                           (lambda () s3-buffer))
                          ((symbol-function 'y-or-n-p)
                           (lambda (p) (push p quick) t))
                          ((symbol-function 'yes-or-no-p)
                           (lambda (p) (setq typed p) t))
                          ((symbol-function 'message) #'ignore))
                  (s3-manager-test--with-fake-aws
                      (:stdout "" :argv-file argv-file
                       :head-exit 254 :head-stderr s3-manager-test--head-404)
                    (s3-manager-dired-upload)
                    (should (s3-manager-test--wait
                             (lambda ()
                               (= 2 (length (s3-manager-test--cp-records
                                             argv-file))))))
                    (s3-manager-test--wait #'ignore 0.3))))))
          (should (string-match-p "Upload 2 files to s3://media/docs/" typed))
          (should-not quick))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-dired-upload-question-counts-what-it-uploads ()
  "The question counts files and directories, and names the unchecked part only with a directory."
  (skip-unless (require 'dired nil t))
  (let ((mixed (s3-manager-test--dired-upload-question
                (lambda ()
                  (make-directory (expand-file-name "sub" default-directory))
                  (write-region "x\n" nil
                                (expand-file-name "sub/inner.txt" default-directory)
                                nil 'silent)
                  (revert-buffer)
                  (goto-char (point-min))
                  (dired-mark-files-regexp "\\`\\(a\\.txt\\|sub\\)\\'"))))
        (plain (s3-manager-test--dired-upload-question
                #'s3-manager-test--mark-all)))
    (should (string-match-p "Upload 1 file and 1 directory to s3://media/" mixed))
    (should (string-match-p "under directories unchecked" mixed))
    (should (string-match-p "Upload 2 files to s3://media/" plain))
    (should-not (string-match-p "unchecked" plain))))


;;;; Upload

(ert-deftest s3-manager-test-upload-key-name-derivation ()
  "The key is the source's leaf, and an unusable name is refused.
Refused rather than replaced with a fallback: inventing a name for a
downloaded copy costs nothing, whereas inventing one for an upload
writes the user's bytes to a key they never named."
  (should (equal (s3-manager--upload-key-name "/a/b/c.txt") "c.txt"))
  (should (equal (s3-manager--upload-key-name "/a/b/dir/") "dir"))
  (should (equal (s3-manager--upload-key-name "/a/b/has space.txt")
                 "has space.txt"))
  ;; A leading tilde needs no guard here: nothing expands it on the S3 side.
  (should (equal (s3-manager--upload-key-name "/a/b/~weird") "~weird"))
  (should-error (s3-manager--upload-key-name "/") :type 'user-error))

(ert-deftest s3-manager-test-upload-key-uses-the-listing-prefix ()
  "The destination is the prefix on screen, not the row point is on."
  (should (equal (s3-manager--upload-key "/home/u/a.txt" "docs/") "docs/a.txt"))
  (should (equal (s3-manager--upload-key "/home/u/a.txt" "") "a.txt")))

(ert-deftest s3-manager-test-upload-argv-probes-then-transfers ()
  "A single-file upload is one head-object probe and one `s3 cp'.
The probe is `s3api', so exits 1 and 2 stay hard errors there; the
transfer is `s3', where they mean partial success."
  (let ((argv-file (make-temp-file "s3-upload-argv")))
    (unwind-protect
        (s3-manager-test--with-upload-source source
          (s3-manager-test--in-object-buffer
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (&rest _) source))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file
                   :head-exit 254 :head-stderr s3-manager-test--head-404)
                (s3-manager-upload)
                (should (s3-manager-test--wait
                         (lambda ()
                           (>= (length (s3-manager-test--argv-records argv-file))
                               2)))))))
          (let* ((records (s3-manager-test--argv-records argv-file))
                 (probe (nth 0 records))
                 (transfer (nth 1 records))
                 (name (file-name-nondirectory source)))
            (should (equal (seq-take probe 6)
                           '("--profile" "production"
                             "--no-cli-pager" "--no-cli-auto-prompt"
                             "s3api" "head-object")))
            (should (equal (s3-manager-test--parameters probe)
                           `((Bucket . "media") (Key . ,name))))
            (should (equal (last probe 2) '("--output" "json")))
            (should (equal transfer
                           (list "--profile" "production"
                                 "--no-cli-pager" "--no-cli-auto-prompt"
                                 "s3" "cp" source (concat "s3://media/" name)
                                 "--progress-frequency" "1")))
            ;; Both suppress the progress the mode line needs.
            (should-not (member "--quiet" transfer))
            (should-not (member "--only-show-errors" transfer))
            (should-not (member "--recursive" transfer))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-upload-proceeds-when-the-key-is-absent ()
  "A 404 from the probe means nothing is being overwritten: no prompt."
  (let ((argv-file (make-temp-file "s3-upload-argv")))
    (unwind-protect
        (s3-manager-test--with-upload-source source
          (s3-manager-test--in-object-buffer
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (&rest _) source))
                      ((symbol-function 'y-or-n-p)
                       (lambda (&rest _) (error "Must not prompt when absent")))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file
                   :head-exit 254 :head-stderr s3-manager-test--head-404)
                (s3-manager-upload)
                ;; The counter is transient -- the fake CLI can start and
                ;; finish between polls -- so wait on the invocations.
                (should (s3-manager-test--wait
                         (lambda ()
                           (>= (length (s3-manager-test--argv-records
                                        argv-file))
                               2)))))))
          (let ((records (s3-manager-test--argv-records argv-file)))
            (should (member "head-object" (nth 0 records)))
            (should (member "cp" (nth 1 records)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-upload-confirms-before-overwriting ()
  "An existing key must be named, with its size and date, before it goes."
  (let ((prompt nil))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (p) (setq prompt p) nil)))
      (should-error
       (s3-manager--confirm-overwrite
        (s3-manager-test--json "head-object.json") "s3://media/README.md"
        "Upload aborted")
       :type 'user-error))
    (should (string-match-p "s3://media/README.md" prompt))
    (should (string-match-p "12 MiB" prompt))
    (should (string-match-p "2026-09-01" prompt))))

(ert-deftest s3-manager-test-single-overwrite-asks-a-typed-question ()
  "An existing key is confirmed by a typed answer, even though the probe answers late."
  (let ((argv-file (make-temp-file "s3-up-argv"))
        (typed nil)
        (quick nil))
    (unwind-protect
        (progn
          (s3-manager-test--with-upload-source source
            (s3-manager-test--in-object-buffer
              (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) source))
                        ((symbol-function 'y-or-n-p) (lambda (p) (push p quick) t))
                        ((symbol-function 'yes-or-no-p) (lambda (p) (setq typed p) nil))
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "" :argv-file argv-file :head-exit 0
                     :head-stdout (json-serialize
                                   '((ContentLength . 10)
                                     (LastModified . "2026-09-01T00:00:00+00:00"))))
                  (s3-manager-upload)
                  (should (s3-manager-test--wait (lambda () typed)))
                  (s3-manager-test--wait #'ignore 0.3)))))
          (should (string-match-p "Overwrite\\?" typed))
          (should-not quick)
          (should-not (s3-manager-test--cp-records argv-file)))
      (delete-file argv-file))))


(ert-deftest s3-manager-test-confirm-overwrite-names-the-operation ()
  "Copy and move must not report themselves as an aborted upload."
  (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
    (should-error (s3-manager--confirm-overwrite
                   (s3-manager-test--json "head-object.json") "s3://b/k"
                   "Upload aborted")
                  :type 'user-error)
    ;; The message is the argument, so a caller can say which verb it was.
    (should (equal (cadr (should-error
                          (s3-manager--confirm-overwrite
                           (s3-manager-test--json "head-object.json")
                           "s3://b/k" "Move aborted")
                          :type 'user-error))
                   "Move aborted"))))

(ert-deftest s3-manager-test-s3-flags-cover-the-four-modes ()
  "Each mode adds exactly its own flags, and never one that hides progress."
  (should (equal (s3-manager--s3-flags nil nil) '("--progress-frequency" "1")))
  (should (equal (s3-manager--s3-flags t nil)
                 '("--recursive" "--progress-frequency" "1")))
  (should (equal (s3-manager--s3-flags nil t) '("--dryrun")))
  (should (equal (s3-manager--s3-flags t t) '("--recursive" "--dryrun")))
  (dolist (recursive '(nil t))
    (dolist (dry-run '(nil t))
      (let ((flags (s3-manager--s3-flags recursive dry-run)))
        (should-not (member "--quiet" flags))
        (should-not (member "--only-show-errors" flags))))))

(ert-deftest s3-manager-test-s3api-args-keep-order-and-ask-for-json ()
  "Arguments keep the order given, and JSON output always comes last."
  (let ((argv (s3-manager--s3api-args "put-object" '((Bucket . "b") (Key . "k/"))
                                      "--no-paginate")))
    (should (equal (seq-take argv 2) '("s3api" "put-object")))
    (should (equal (s3-manager-test--parameters argv)
                   '((Bucket . "b") (Key . "k/"))))
    (should (equal (last argv 3) '("--no-paginate" "--output" "json"))))
  (should (equal (s3-manager--s3api-args "list-buckets" nil)
                 '("s3api" "list-buckets" "--output" "json"))))

(defun s3-manager-test--literal-only-in-json-p (argv value)
  "Assert VALUE is in ARGV's JSON argument and in no other argument."
  (let ((json (cadr (member "--cli-input-json" argv))))
    (should (string-search value json))
    (dolist (arg argv)
      (unless (equal arg json)
        (should-not (string-search value arg))))))

(defmacro s3-manager-test--capturing-argv (var &rest body)
  "Run BODY with `s3-manager--aws-async' recording its argv, and return the last one."
  (declare (indent 1))
  `(let (,var)
     (cl-letf (((symbol-function 's3-manager--aws-async)
                (lambda (args &rest _) (push args ,var))))
       ,@body)
     (car ,var)))

(defun s3-manager-test--folder-argv (prefix name)
  "Return the put-object argv `s3-manager-create-directory' sends for NAME under PREFIX."
  (let ((argv-file (make-temp-file "s3-folder-argv")))
    (unwind-protect
        (s3-manager-test--with-fake-aws
            (:stdout "{}" :argv-file argv-file :head-exit 254
             :head-stderr "An error occurred (404) when calling the HeadObject operation")
          (with-temp-buffer
            (s3-manager-mode)
            (setq s3-manager--profile "p" s3-manager--bucket "media"
                  s3-manager--prefix prefix)
            (cl-letf (((symbol-function 'read-string) (lambda (&rest _) name))
                      ((symbol-function 's3-manager--after-create-directory) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-create-directory)
              (cadr (s3-manager-test--wait-for-argv argv-file 2)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-tricky-values-stay-literal-in-the-json ()
  "Keys, prefixes and tokens starting with \"-\" or \"file://\" reach the API unchanged, and only in the JSON."
  (dolist (value '("-foo" "file:///nonexistent"))
    (let* ((head (s3-manager-test--capturing-argv argv
                   (s3-manager--head-object "media" value "Copy"
                                            #'ignore #'ignore #'ignore)))
           (put (s3-manager-test--folder-argv (concat value "/") "sub"))
           (delete (s3-manager-test--capturing-argv argv
                     (with-temp-buffer
                       (s3-manager-mode)
                       (setq s3-manager--profile "p" s3-manager--bucket "media")
                       (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                                 ((symbol-function 'message) #'ignore))
                         (s3-manager--delete-object value)))))
           (batch (s3-manager--delete-args "media" (list value)))
           (listing (with-temp-buffer
                      (s3-manager-mode)
                      (setq s3-manager--bucket "media"
                            s3-manager--prefix (concat value "/"))
                      (cons (s3-manager--list-objects-args)
                            (s3-manager--list-objects-args value)))))
      (s3-manager-test--literal-only-in-json-p head value)
      (should (equal (alist-get 'Key (s3-manager-test--parameters head)) value))
      (s3-manager-test--literal-only-in-json-p put (concat value "/"))
      (should (equal (alist-get 'Key (s3-manager-test--parameters put))
                     (concat value "/sub/")))
      (s3-manager-test--literal-only-in-json-p delete value)
      (should (equal (alist-get 'Key (s3-manager-test--parameters delete)) value))
      (s3-manager-test--literal-only-in-json-p batch value)
      (should (equal (s3-manager-test--sent-keys batch) (list value)))
      (s3-manager-test--literal-only-in-json-p (cdr listing) value)
      (should (equal (alist-get 'ContinuationToken
                                (s3-manager-test--parameters (cdr listing)))
                     value))
      (s3-manager-test--literal-only-in-json-p (car listing) (concat value "/"))
      (should (equal (alist-get 'Prefix (s3-manager-test--parameters (car listing)))
                     (concat value "/"))))))

(ert-deftest s3-manager-test-accented-key-with-newline-round-trips ()
  (let* ((key "café/naïve\nkey.txt")
         (argv (s3-manager--s3api-args
                "head-object" `((Bucket . "media") (Key . ,key))))
         (json (cadr (member "--cli-input-json" argv))))
    (should (equal (alist-get 'Key (json-parse-string json :object-type 'alist))
                   key))))

(ert-deftest s3-manager-test-failed-call-reports-an-accented-key-readably ()
  (s3-manager-test--with-fresh-error-buffer
    (let ((result 'pending)
          (argv (s3-manager--s3api-args
                 "head-object" `((Bucket . "media") (Key . "café/naïve.txt")))))
      (s3-manager-test--with-fake-aws (:exit 254 :stderr "An error occurred (403)")
        (s3-manager-test--collect result
          (s3-manager--aws-async
           argv :profile "production" :parse nil
           :on-success (lambda (p) (setq result (list :ok p)))
           :on-error (lambda (e) (setq result (list :err e))))))
      (should (eq (car result) :err))
      (s3-manager--report-error (cadr result) "head-object")
      ;; The shell-quoted command keeps the characters, not their UTF-8 bytes.
      (let ((text (s3-manager-test--error-text)))
        (should (string-match-p "caf\\\\?é/na\\\\?ïve\\.txt" text))
        (should-not (string-search "\\303" text))))))

(ert-deftest s3-manager-test-head-object-args-name-the-bucket ()
  "A copy probes its destination, which need not be this buffer's bucket."
  (let ((argv (s3-manager--head-object-args "backup" "a/b.txt")))
    (should (equal (seq-take argv 2) '("s3api" "head-object")))
    (should (equal (s3-manager-test--parameters argv)
                   '((Bucket . "backup") (Key . "a/b.txt"))))
    (should (equal (last argv 2) '("--output" "json")))))

(ert-deftest s3-manager-test-head-object-probes-the-bucket-it-was-given ()
  "The whole point of the extraction: probe the destination, not the source.

Probing this buffer's bucket for a cross-bucket copy would report the
size and date of the *source* while describing the destination, and
would miss an existing destination entirely."
  (let ((argv-file (make-temp-file "s3-head-argv"))
        (branch nil))
    (unwind-protect
        (s3-manager-test--in-object-buffer      ; bucket is "media"
          (should (equal s3-manager--bucket "media"))
          (s3-manager-test--with-fake-aws
              (:head-exit 254 :head-stderr s3-manager-test--head-404
               :argv-file argv-file)
            (s3-manager--head-object
             "backup" "a.txt" "Copy"
             (lambda (_) (setq branch 'present))
             (lambda () (setq branch 'absent))
             (lambda () (setq branch 'unknown)))
            (should (s3-manager-test--wait (lambda () branch))))
          (should (eq branch 'absent))
          (let ((params (s3-manager-test--parameters
                         (car (s3-manager-test--argv-records argv-file)))))
            (should (equal (alist-get 'Bucket params) "backup"))
            (should (equal (alist-get 'Key params) "a.txt"))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-upload-refusal-transfers-nothing ()
  "Declining the overwrite must leave the object untouched."
  (let ((argv-file (make-temp-file "s3-upload-argv")))
    (unwind-protect
        (s3-manager-test--with-upload-source source
          (s3-manager-test--in-object-buffer
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (&rest _) source))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file
                   :head-exit 0
                   :head-stdout (json-serialize
                                 '((ContentLength . 10)
                                   (LastModified . "2026-09-01T00:00:00+00:00"))))
                (s3-manager-upload)
                ;; Let the probe land and the timer fire.
                (should (s3-manager-test--wait
                         (lambda ()
                           (= 1 (length (s3-manager-test--argv-records
                                         argv-file))))))
                (s3-manager-test--wait #'ignore 0.3))))
          ;; The probe ran; nothing else did.
          (should (= 1 (length (s3-manager-test--argv-records argv-file)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-head-object-403-is-not-absence ()
  "Only a 404 means absent.  Everything else is a failed check.
Reading a 403 as absence would silently overwrite an object the user was
merely forbidden to look at."
  (should (s3-manager--head-object-absent-p
           (list 's3-manager-cli-error "aws s3api head-object" 254
                 s3-manager-test--head-404)))
  (should-not (s3-manager--head-object-absent-p
               (list 's3-manager-cli-error "aws s3api head-object" 254
                     s3-manager-test--head-403)))
  ;; Unreachable endpoint, and a timeout, which carries no exit code at all.
  (should-not (s3-manager--head-object-absent-p
               (list 's3-manager-cli-error "aws s3api head-object" 255
                     "Could not connect to the endpoint URL")))
  (should-not (s3-manager--head-object-absent-p
               (list 's3-manager-timeout-error "aws s3api head-object" nil
                     "No response after 120 seconds")))
  (should-not (s3-manager--head-object-absent-p
               (list 's3-manager-cli-error "aws s3api head-object" 254 nil))))

(ert-deftest s3-manager-test-upload-asks-when-the-check-fails ()
  "A failed check is reported and asked about, never assumed either way.
Real AWS answers 403 rather than 404 for a missing key when the caller
lacks s3:ListBucket, so refusing outright would make upload useless
under a tight policy -- and proceeding silently would be an unannounced
overwrite."
  (let ((asked nil))
    (s3-manager-test--with-fresh-error-buffer
      (s3-manager-test--with-upload-source source
        (s3-manager-test--in-object-buffer
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) source))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (p) (setq asked p) nil))
                    ((symbol-function 'display-buffer) #'ignore)
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws
                (:stdout "" :head-exit 254
                 :head-stderr s3-manager-test--head-403)
              (s3-manager-upload)
              (should (s3-manager-test--wait (lambda () asked)))))))
      ;; Asked, and the service's own words were recorded.
      (should (string-match-p "Upload anyway" asked))
      (should (string-match-p "403" (s3-manager-test--error-text))))))

(ert-deftest s3-manager-test-upload-refuses-in-the-bucket-list ()
  "There is no prefix to upload into, and the user must not be asked first."
  (let ((asked nil))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--bucket nil)
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (&rest _) (setq asked t) "/tmp/x")))
        (should-error (s3-manager-upload) :type 'user-error)
        (should (null asked))))))

(ert-deftest s3-manager-test-upload-refuses-an-unusable-source ()
  "A missing path, a directory, and an irregular file are all refused."
  (s3-manager-test--in-object-buffer
    (cl-letf (((symbol-function 'read-file-name)
               (lambda (&rest _) "/tmp/s3-manager-definitely-absent-xyz")))
      (should-error (s3-manager-upload) :type 'user-error))
    (let ((directory (make-temp-file "s3-upload-dir" t)))
      (unwind-protect
          (cl-letf (((symbol-function 'read-file-name)
                     (lambda (&rest _) directory)))
            (should-error (s3-manager-upload) :type 'user-error))
        (delete-directory directory t)))))

(ert-deftest s3-manager-test-upload-refuses-a-fifo ()
  "A fifo is refused: `aws s3 cp' would read it until something writes to it."
  (skip-unless (executable-find "mkfifo"))
  (let* ((directory (make-temp-file "s3-fifo" t))
         (fifo (expand-file-name "pipe" directory)))
    (unwind-protect
        (progn
          (should (= 0 (call-process "mkfifo" nil nil nil fifo)))
          (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) fifo)))
            (let ((err (should-error (s3-manager--upload-source) :type 'user-error)))
              (should (string-match-p "not a regular file" (cadr err))))))
      (delete-directory directory t))))

(ert-deftest s3-manager-test-upload-refuses-an-unreadable-file ()
  "A file the user cannot read is refused before any transfer is attempted."
  (skip-unless (/= (user-uid) 0))
  (let ((path (make-temp-file "s3-unreadable" nil ".txt" "x\n")))
    (unwind-protect
        (progn
          (set-file-modes path #o000)
          (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) path)))
            (let ((err (should-error (s3-manager--upload-source) :type 'user-error)))
              (should (string-match-p "not readable" (cadr err))))))
      (set-file-modes path #o600)
      (delete-file path))))

(ert-deftest s3-manager-test-upload-refuses-a-source-that-vanished ()
  "The window between the prompt and the transfer is real: a probe round
trip and an unbounded confirmation sit inside it."
  (let ((source (make-temp-file "s3-upload" nil ".txt" "x\n")))
    (delete-file source)
    (s3-manager-test--in-object-buffer
      (should-error
       (s3-manager--upload-start source "s3://media/x.txt" "x.txt")
       :type 'user-error)
      (should (null s3-manager--operations)))))

(ert-deftest s3-manager-test-after-upload-invalidates-and-restores ()
  "The listing on screen has changed, so its cache entry must go first."
  (s3-manager-test--in-object-buffer
    (let ((s3-manager--cache (make-hash-table :test #'equal)))
      (s3-manager--cache-put (s3-manager--cache-key) s3-manager--entries nil)
      (s3-manager--cache-put (s3-manager--cache-key "other/") nil nil nil)
      (s3-manager--after-upload "media" '("README.md"))
      ;; This prefix was dropped; an unrelated one was not.
      (should (null (s3-manager--cache-get (s3-manager--cache-key))))
      (should (s3-manager--cache-get (s3-manager--cache-key "other/"))))))

(ert-deftest s3-manager-test-after-upload-does-not-reload-a-buffer-that-moved-on ()
  "A transfer outlives navigation, so the refresh must name its own
destination rather than whatever is on screen when it lands."
  (s3-manager-test--in-object-buffer
    (let ((s3-manager--cache (make-hash-table :test #'equal))
          (reloaded nil))
      (s3-manager--cache-put (s3-manager--cache-key "docs/") nil nil nil)
      (setq s3-manager--prefix "elsewhere/")
      (cl-letf (((symbol-function 's3-manager--reload)
                 (lambda (&rest _) (setq reloaded t))))
        (s3-manager--after-upload "media" '("docs/a.txt")))
      ;; Cache entry for the destination is gone, but the buffer showing
      ;; something else was left alone.
      (should (null (s3-manager--cache-get (s3-manager--cache-key "docs/"))))
      (should (null reloaded)))))

(defmacro s3-manager-test--with-upload-tree (var &rest body)
  "Bind VAR to a temporary directory holding a small tree, and run BODY."
  (declare (indent 1))
  `(let ((,var (make-temp-file "s3-upload-tree" t)))
     (unwind-protect
         (progn
           (write-region "a\n" nil (expand-file-name "a.txt" ,var) nil 'silent)
           (make-directory (expand-file-name "sub" ,var))
           (write-region "b\n" nil (expand-file-name "sub/b.txt" ,var)
                         nil 'silent)
           ,@body)
       (delete-directory ,var t))))

(ert-deftest s3-manager-test-upload-directory-key-keeps-the-leaf ()
  "A directory key must end in \"/\", or the tree is scattered flat.

`s3 cp DIR s3://B/PREFIX --recursive' maps DIR/a.txt onto PREFIX/a.txt
and drops the directory's own name -- measured against the CLI -- so
without the trailing leaf the contents land in the listing the user was
looking at rather than under a prefix of their own."
  (s3-manager-test--with-upload-tree tree
    (should (equal (s3-manager--upload-key tree "docs/")
                   (concat "docs/" (file-name-nondirectory tree) "/")))))

(ert-deftest s3-manager-test-upload-directory-argv ()
  "The recursive form: both paths end in a slash, and `--recursive'."
  (let ((argv-file (make-temp-file "s3-upload-argv")))
    (unwind-protect
        (s3-manager-test--with-upload-tree tree
          (s3-manager-test--in-object-buffer
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (&rest _) tree))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'y-or-n-p)
                       (lambda (&rest _)
                         (error "A directory upload must not use y-or-n-p")))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-upload)
                (should (s3-manager-test--wait
                         (lambda ()
                           (s3-manager-test--argv-records argv-file))))))
            (let* ((records (s3-manager-test--argv-records argv-file))
                   (leaf (file-name-nondirectory tree)))
              ;; No probe: one call, straight to the transfer.
              (should-not (member "head-object" (nth 0 records)))
              (should (equal (nth 0 records)
                             (list "--profile" "production"
                                   "--no-cli-pager" "--no-cli-auto-prompt"
                                   "s3" "cp"
                                   (file-name-as-directory tree)
                                   (concat "s3://media/" leaf "/")
                                   "--recursive"
                                   "--progress-frequency" "1"))))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-upload-directory-demands-a-typed-yes ()
  "An unbounded write must not ride on a single keystroke.
The same reasoning as a recursive delete: no per-key overwrite check is
made, because one probe per file is unbounded too."
  (let ((prompt nil))
    (s3-manager-test--with-upload-tree tree
      (s3-manager-test--in-object-buffer
        (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) tree))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (p) (setq prompt p) nil))
                  ((symbol-function 'message) #'ignore))
          (should-error (s3-manager-upload) :type 'user-error)
          (should (null s3-manager--operations)))))
    (should (string-match-p "Recursively upload everything under" prompt))))

(ert-deftest s3-manager-test-upload-directory-refuses-an-empty-one ()
  "S3 has no directories, so an empty one would report success and do
nothing -- which reads as the feature being broken."
  (let ((empty (make-temp-file "s3-upload-empty" t)))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) empty))
                    ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (should-error (s3-manager-upload) :type 'user-error)
            (should (null s3-manager--operations))))
      (delete-directory empty t))))

(ert-deftest s3-manager-test-upload-symlink-flag-is-configurable ()
  "The CLI follows symlinks by default; nil must pass the opposite flag."
  (let ((s3-manager-upload-follow-symlinks t))
    (should-not (member "--no-follow-symlinks"
                        (s3-manager--upload-args "/tmp/d" "s3://b/d/" t))))
  (let ((s3-manager-upload-follow-symlinks nil))
    (should (member "--no-follow-symlinks"
                    (s3-manager--upload-args "/tmp/d" "s3://b/d/" t)))
    ;; Only meaningful for a recursive upload.
    (should-not (member "--no-follow-symlinks"
                        (s3-manager--upload-args "/tmp/f" "s3://b/f" nil)))))

(ert-deftest s3-manager-test-after-upload-recursive-purges-beneath ()
  "A recursive upload creates keys under the new prefix, so a listing
cached from before describes a tree that no longer exists."
  (s3-manager-test--in-object-buffer
    (let ((s3-manager--cache (make-hash-table :test #'equal)))
      (s3-manager--cache-put (s3-manager--cache-key "") nil nil nil)
      (s3-manager--cache-put (s3-manager--cache-key "site/") nil nil nil)
      (s3-manager--cache-put (s3-manager--cache-key "site/img/") nil nil nil)
      (s3-manager--cache-put (s3-manager--cache-key "other/") nil nil nil)
      (cl-letf (((symbol-function 's3-manager--reload) #'ignore))
        (s3-manager--after-upload "media" '("site/")))
      (should (null (s3-manager--cache-get (s3-manager--cache-key ""))))
      (should (null (s3-manager--cache-get (s3-manager--cache-key "site/"))))
      (should (null (s3-manager--cache-get (s3-manager--cache-key "site/img/"))))
      ;; An unrelated sibling survives.
      (should (s3-manager--cache-get (s3-manager--cache-key "other/"))))))

(ert-deftest s3-manager-test-overwrite-prompt-is-deferred-off-the-sentinel ()
  "The prompt must not run inside the process sentinel.

A sentinel runs at whatever point in the command loop Emacs had reached
when the pipe became readable -- inside another command, inside an
unrelated minibuffer read, inside redisplay -- and `y-or-n-p' there
re-enters the minibuffer from that arbitrary point.
`s3-manager--profiles-resolved' hands its prompt to a zero-second timer
for exactly this reason; upload takes the same hop.

`s3-manager-timeout' is nil here so the transport schedules no timer of
its own and the only thing captured is the hop under test."
  (let ((thunks nil)
        (prompted nil))
    (s3-manager-test--with-upload-source source
      (s3-manager-test--in-object-buffer
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (&rest _) source))
                  ((symbol-function 'yes-or-no-p)
                   (lambda (&rest _) (setq prompted t) nil))
                  ((symbol-function 'run-at-time)
                   (lambda (delay _repeat fn &rest _)
                     (push (cons delay fn) thunks)
                     nil))
                  ((symbol-function 'message) #'ignore))
          (s3-manager-test--with-fake-aws
              (:stdout ""
               :head-exit 0
               :head-stdout (json-serialize
                             '((ContentLength . 10)
                               (LastModified . "2026-09-01T00:00:00+00:00"))))
            (let ((s3-manager-timeout nil))
              (s3-manager-upload)
              (should (s3-manager-test--wait (lambda () thunks)))))
          ;; The probe has answered and scheduled work, and has not prompted.
          (should (null prompted))
          (should (= 1 (length thunks)))
          (should (equal 0 (car (car thunks))))
          ;; The deferred thunk is what prompts.
          (funcall (cdr (car thunks)))
          (should prompted))))))

(ert-deftest s3-manager-test-upload-dry-run-argv ()
  "A preview transfers nothing: `--dryrun', and no progress to report on."
  (let ((argv-file (make-temp-file "s3-dryrun-argv")))
    (unwind-protect
        (s3-manager-test--with-upload-source source
          (s3-manager-test--with-fresh-dry-run-buffer
            (s3-manager-test--in-object-buffer
              (cl-letf (((symbol-function 'read-file-name)
                         (lambda (&rest _) source))
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "(dryrun) upload: ./x to s3://media/x\n"
                     :argv-file argv-file)
                  (s3-manager-upload-dry-run)
                  (should (s3-manager-test--wait
                           (lambda () (s3-manager-test--dry-run-text)))))))
            (let ((argv (car (s3-manager-test--argv-records argv-file)))
                  (name (file-name-nondirectory source)))
              (should (equal argv
                             (list "--profile" "production"
                                   "--no-cli-pager" "--no-cli-auto-prompt"
                                   "s3" "cp" source (concat "s3://media/" name)
                                   "--dryrun")))
              (should-not (member "--progress-frequency" argv))
              ;; A preview must not probe: it reports what would be sent,
              ;; not what would be replaced.
              (should-not (member "head-object" argv)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-upload-dry-run-directory-argv ()
  "The recursive preview must describe the recursive upload exactly."
  (let ((argv-file (make-temp-file "s3-dryrun-argv")))
    (unwind-protect
        (s3-manager-test--with-upload-tree tree
          (s3-manager-test--with-fresh-dry-run-buffer
            (s3-manager-test--in-object-buffer
              (cl-letf (((symbol-function 'read-file-name)
                         (lambda (&rest _) tree))
                        ((symbol-function 'yes-or-no-p)
                         (lambda (&rest _)
                           (error "A preview must not ask for confirmation")))
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "(dryrun) upload: ./a.txt to s3://media/t/a.txt\n"
                     :argv-file argv-file)
                  (s3-manager-upload-dry-run)
                  (should (s3-manager-test--wait
                           (lambda () (s3-manager-test--dry-run-text)))))))
            (let ((argv (car (s3-manager-test--argv-records argv-file)))
                  (leaf (file-name-nondirectory tree)))
              (should (equal argv
                             (list "--profile" "production"
                                   "--no-cli-pager" "--no-cli-auto-prompt"
                                   "s3" "cp"
                                   (file-name-as-directory tree)
                                   (concat "s3://media/" leaf "/")
                                   "--recursive" "--dryrun"))))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-dry-run-matches-the-upload-it-previews ()
  "Every argument deciding *what* is sent must be identical in both forms.

The symlink decision leans on the preview: following links is the CLI's
default and can pull in a large tree, and the dry run is what makes that
visible beforehand.  A preview that could resolve links differently from
the upload would be worse than no preview at all."
  (dolist (follow '(t nil))
    (let* ((s3-manager-upload-follow-symlinks follow)
           (real (s3-manager--upload-args "/tmp/d" "s3://b/d/" t))
           (preview (s3-manager--upload-args "/tmp/d" "s3://b/d/" t t))
           (decisive (lambda (args)
                       (seq-remove
                        (lambda (a)
                          (member a '("--dryrun" "--progress-frequency" "1")))
                        args))))
      (should (equal (funcall decisive real) (funcall decisive preview)))
      (should (member "--dryrun" preview))
      (should-not (member "--dryrun" real))
      (should-not (member "--progress-frequency" preview)))))

(ert-deftest s3-manager-test-recursive-previews-match-their-transfers ()
  "A recursive upload, copy and move differ from their previews only by flags.
The preview swaps `--progress-frequency 1' for `--dryrun' and nothing else."
  (let* ((s3-manager-upload-follow-symlinks nil)
         (decisive (lambda (args)
                     (seq-remove
                      (lambda (a) (member a '("--dryrun" "--progress-frequency" "1")))
                      args)))
         (check (lambda (real preview)
                  (should (equal (funcall decisive real) (funcall decisive preview)))
                  (should (equal (seq-difference real preview)
                                 '("--progress-frequency" "1")))
                  (should (equal (seq-difference preview real) '("--dryrun"))))))
    (funcall check
             (s3-manager--upload-args "/srv/photos" "s3://b/photos/" t)
             (s3-manager--upload-args "/srv/photos" "s3://b/photos/" t t))
    (dolist (move '(nil t))
      (let ((job (s3-manager-copy-job--create
                  :profile "p" :source-bucket "a" :source-key "k/"
                  :bucket "b" :key "k2/" :recursive t :move move)))
        (funcall check
                 (s3-manager--copy-args job)
                 (s3-manager--copy-args job t))))))

(ert-deftest s3-manager-test-upload-dry-run-renders-and-writes-nothing ()
  "The preview lands in the shared dry-run buffer, and no transfer starts."
  (s3-manager-test--with-upload-source source
    (s3-manager-test--with-fresh-dry-run-buffer
      (s3-manager-test--in-object-buffer
        (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) source))
                  ((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'message) #'ignore))
          (s3-manager-test--with-fake-aws
              (:stdout "(dryrun) upload: ./a to s3://media/a\n(dryrun) upload: ./b to s3://media/b\n")
            (s3-manager-upload-dry-run)
            (should (s3-manager-test--wait
                     (lambda () (s3-manager-test--dry-run-text))))))
        (should (null s3-manager--operations)))
      (let ((text (s3-manager-test--dry-run-text)))
        (should (string-match-p "Would upload" text))
        (should (string-match-p "s3://media/a" text))
        (should (string-match-p "s3://media/b" text)))
      (with-current-buffer "*S3 Manager Dry Run*"
        (should (derived-mode-p 'special-mode))))))

(ert-deftest s3-manager-test-upload-dry-run-refuses-in-the-bucket-list ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket nil)
    (should-error (s3-manager-upload-dry-run) :type 'user-error)))

(ert-deftest s3-manager-test-upload-key-is-bound ()
  (should (eq (keymap-lookup s3-manager-mode-map "P") #'s3-manager-upload)))


;;;; Point restoration by key

(defun s3-manager-test--row-key-at-point ()
  "Return the S3 key of the row point is on, or nil."
  (let ((id (tabulated-list-get-id)))
    (and (s3-manager-entry-p id) (s3-manager-entry-key id))))

(ert-deftest s3-manager-test-goto-key-finds-the-row ()
  "A key is enough to place point, without the whole entry.
An uploaded object's Size and LastModified belong to the server, so the
struct-identity match `s3-manager--goto-entry' uses cannot be built in
advance."
  (s3-manager-test--in-object-buffer
    (goto-char (point-min))
    (s3-manager--goto-key "README.md")
    (should (equal (s3-manager-test--row-key-at-point) "README.md"))
    ;; Directory rows are reachable the same way; a recursive upload
    ;; restores onto one.
    (s3-manager--goto-key "images/")
    (should (equal (s3-manager-test--row-key-at-point) "images/"))))

(ert-deftest s3-manager-test-goto-key-leaves-point-alone-when-absent ()
  "A key that is not in the listing must not move point to the top.
An object can legitimately sort past the end of a truncated page, and
jerking point to `point-min' then is worse than leaving it where the
reprint put it -- which is what `s3-manager--goto-entry' would do."
  (s3-manager-test--in-object-buffer
    (s3-manager--goto-key "images/")
    (let ((before (point)))
      (s3-manager--goto-key "not-in-this-listing.txt")
      (should (= before (point)))
      (should (equal (s3-manager-test--row-key-at-point) "images/")))))

(ert-deftest s3-manager-test-goto-key-tolerates-a-bucket-list ()
  "Bucket-list ids are bare strings; the search must not assume entries."
  (with-temp-buffer
    (s3-manager-mode)
    (setq tabulated-list-format s3-manager--bucket-list-format)
    (tabulated-list-init-header)
    (let ((s3-manager--cache (make-hash-table :test #'equal)))
      (s3-manager--render-buckets (s3-manager-test--json "list-buckets.json")))
    (goto-char (point-min))
    (forward-line 1)                    ; row one is the column-title line
    (should (equal (tabulated-list-get-id) "media"))
    ;; No entry carries this key, so the search must walk the string ids
    ;; without signalling and must leave point exactly where it was.
    (let ((before (point)))
      (s3-manager--goto-key "media")
      (should (= before (point))))))

(ert-deftest s3-manager-test-reload-restores-point-by-key ()
  "`s3-manager--reload' accepts a key, and consumes it exactly once."
  (s3-manager-test--in-object-buffer
    (let ((s3-manager--cache (make-hash-table :test #'equal)))
      ;; Serve from the cache, so the reload needs no process.
      (s3-manager--cache-put (s3-manager--cache-key) s3-manager--entries nil)
      (goto-char (point-min))
      (s3-manager--reload nil "README.md")
      (should (equal (s3-manager-test--row-key-at-point) "README.md"))
      ;; Consumed: a later reload must not resurrect it.
      (should (null s3-manager--restore-key))
      (s3-manager--goto-key "images/")
      (s3-manager--reload)
      (should-not (equal (s3-manager-test--row-key-at-point) "README.md")))))

(ert-deftest s3-manager-test-reload-clears-a-stale-key-request ()
  "A reload with no key must cancel a key left over from an earlier one.
Both slots are set unconditionally so the newest reload owns them;
otherwise a request from a transfer that finished late would fire on an
unrelated listing."
  (s3-manager-test--in-object-buffer
    (let ((s3-manager--cache (make-hash-table :test #'equal)))
      (s3-manager--cache-put (s3-manager--cache-key) s3-manager--entries nil)
      (setq s3-manager--restore-key "README.md")
      (s3-manager--reload)
      (should (null s3-manager--restore-key)))))

(ert-deftest s3-manager-test-restore-target-wins-over-key ()
  "The exact entry is the stronger request when both are given."
  (s3-manager-test--in-object-buffer
    (let ((s3-manager--cache (make-hash-table :test #'equal))
          (target (s3-manager--directory-entry "images/" "")))
      (s3-manager--cache-put (s3-manager--cache-key) s3-manager--entries nil)
      (s3-manager--reload target "README.md")
      (should (equal (s3-manager-test--row-key-at-point) "images/")))))


;;;; Pages, point and listings held by hand
;;
;; `s3-manager--aws-async' is replaced by a recorder: each request is kept
;; with its callbacks, and the test answers it, in order, through the same
;; generation check the transport applies.  No process starts.

(defvar s3-manager-test--requests nil
  "Requests the stubbed `s3-manager--aws-async' has received, oldest first.
Each is (ARGS . KEYWORDS), KEYWORDS being the call's keyword plist.")

(defun s3-manager-test--record-request (args &rest keys)
  "Stand in for `s3-manager--aws-async': keep ARGS and KEYS, run nothing."
  (setq s3-manager-test--requests
        (append s3-manager-test--requests (list (cons args keys))))
  nil)

(defmacro s3-manager-test--with-manual-listing (&rest body)
  "Run BODY with listing requests recorded in `s3-manager-test--requests'."
  (declare (indent 0))
  `(let ((s3-manager--cache (make-hash-table :test #'equal))
         (s3-manager-cache-max-entries 200)
         (s3-manager-cache-max-rows 100000)
         (s3-manager-endpoint-url nil)
         (s3-manager-endpoint-alist nil)
         (s3-manager-test--requests nil))
     (cl-letf (((symbol-function 's3-manager--aws-async)
                #'s3-manager-test--record-request))
       ,@body)))

(defmacro s3-manager-test--in-manual-listing (buffer &rest body)
  "Run BODY in BUFFER, a fresh root listing of media whose first request is pending.
BUFFER is killed afterwards."
  (declare (indent 1))
  `(s3-manager-test--with-manual-listing
     (let ((,buffer (s3-manager--object-buffer "production" "media" "")))
       (unwind-protect
           (with-current-buffer ,buffer ,@body)
         (kill-buffer ,buffer)))))

(defmacro s3-manager-test--messages (&rest body)
  "Run BODY and return the messages it gives, oldest first."
  (declare (indent 0))
  `(let ((messages nil))
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args)
                  (push (apply #'format fmt args) messages))))
       ,@body)
     (nreverse messages)))

(defmacro s3-manager-test--with-two-windows (buffer &rest body)
  "Run BODY with win-a and win-b showing BUFFER and win-c selected.
Window configuration is restored afterwards."
  (declare (indent 1))
  `(let ((other (generate-new-buffer " *s3-test-other*")))
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (let* ((win-a (selected-window))
                  (win-b (split-window win-a nil 'below))
                  (win-c (split-window win-b nil 'below)))
             (set-window-buffer win-a ,buffer)
             (set-window-buffer win-b ,buffer)
             (set-window-buffer win-c other)
             (select-window win-c)
             ,@body))
       (kill-buffer other))))

(defun s3-manager-test--deliver (index callback &rest args)
  "Call request INDEX's CALLBACK with ARGS in its origin buffer, as the transport would.
Like the transport, drop the call once the origin has moved on.  Return
non-nil when it was made."
  (let* ((keys (cdr (nth index s3-manager-test--requests)))
         (buffer (plist-get keys :buffer)))
    (when (s3-manager--current-p buffer (plist-get keys :generation))
      (with-current-buffer buffer
        (apply (plist-get keys callback) args))
      t)))

(defun s3-manager-test--answer (index response)
  "Answer request INDEX with RESPONSE; return non-nil when it was delivered."
  (s3-manager-test--deliver index :on-success response))

(defun s3-manager-test--answer-last (response)
  "Answer the most recent request with RESPONSE."
  (s3-manager-test--answer (1- (length s3-manager-test--requests)) response))

(defun s3-manager-test--fail (index)
  "Fail request INDEX; return non-nil when the failure was delivered."
  (s3-manager-test--deliver index :on-error '(error "boom")))

(defun s3-manager-test--token (index)
  "Return the continuation token sent with request INDEX, or nil."
  (let ((json (cadr (member "--cli-input-json"
                            (car (nth index s3-manager-test--requests))))))
    (and json
         (alist-get 'ContinuationToken
                    (json-parse-string json :object-type 'alist)))))

(defun s3-manager-test--page (objects &optional next)
  "Return a `list-objects-v2' response of OBJECTS, (KEY . SIZE) pairs.
NEXT is the continuation token, nil when the listing is complete."
  `((Contents . ,(mapcar (lambda (object)
                           `((Key . ,(car object))
                             (Size . ,(cdr object))
                             (LastModified . "2026-09-01T00:00:00+00:00")))
                         objects))
    (NextContinuationToken . ,next)))

(defun s3-manager-test--keys-page (keys &optional next)
  "Return a `list-objects-v2' response of objects KEYS, continuing at NEXT."
  (s3-manager-test--page (mapcar (lambda (key) (cons key 10)) keys) next))

(defun s3-manager-test--abc-page ()
  "Return a response holding a.txt, b.txt and c.txt, sized 10, 20 and 30."
  (s3-manager-test--page '(("a.txt" . 10) ("b.txt" . 20) ("c.txt" . 30))))

(defun s3-manager-test--load-three-pages ()
  "Load three pages into the current listing, one request each, as `+' does."
  (s3-manager-test--answer 0 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
  (s3-manager-load-more)
  (s3-manager-test--answer 1 (s3-manager-test--keys-page '("c.txt") "t2"))
  (s3-manager-load-more)
  (s3-manager-test--answer 2 (s3-manager-test--keys-page '("d.txt") "t3")))

(defun s3-manager-test--position-of (key)
  "Return the position of the row for KEY in the current buffer."
  (save-excursion (s3-manager--goto-key key) (point)))

(defun s3-manager-test--key-at (position)
  "Return the S3 key of the row at POSITION in the current buffer."
  (save-excursion (goto-char position) (s3-manager-test--row-key-at-point)))

(defun s3-manager-test--key-in-window (window)
  "Return the S3 key of the row WINDOW shows its point on."
  (with-current-buffer (window-buffer window)
    (s3-manager-test--key-at (window-point window))))

(ert-deftest s3-manager-test-refresh-refetches-every-loaded-page ()
  "A refresh chains through all three pages and renders them once, at the end."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--load-three-pages)
    (should (= 3 s3-manager--pages))
    (s3-manager-refresh)
    (should (= 4 (length s3-manager-test--requests)))
    (should (null (s3-manager-test--token 3)))
    (let ((shown (buffer-string)))
      (s3-manager-test--answer 3 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
      (should (= 5 (length s3-manager-test--requests)))
      (should (equal (s3-manager-test--token 4) "t1"))
      (s3-manager-test--answer 4 (s3-manager-test--keys-page '("c.txt") "t2"))
      (should (= 6 (length s3-manager-test--requests)))
      (should (equal (s3-manager-test--token 5) "t2"))
      (should (equal (buffer-string) shown))
      (s3-manager-test--answer 5 (s3-manager-test--keys-page '("d.txt") "t3"))
      (should (equal (s3-manager-test--printed-keys)
                     '("a.txt" "b.txt" "c.txt" "d.txt")))
      (should (= 3 s3-manager--pages)))))

(ert-deftest s3-manager-test-refresh-stops-where-the-listing-now-ends ()
  "A refresh whose listing ends at the second page makes two requests and no third."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--load-three-pages)
    (s3-manager-refresh)
    (s3-manager-test--answer 3 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
    (s3-manager-test--answer 4 (s3-manager-test--keys-page '("c.txt")))
    (should (= 5 (length s3-manager-test--requests)))
    (should (null s3-manager--next-token))
    (should (= 2 s3-manager--pages))
    (should (equal (s3-manager-test--printed-keys) '("a.txt" "b.txt" "c.txt")))))

(ert-deftest s3-manager-test-prefix-count-loads-that-many-pages-in-one-render ()
  "`C-u 3 +' chains three requests, appends in order and reports each page."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
    (let ((messages
           (s3-manager-test--messages
            (s3-manager-load-more 3)
            (s3-manager-test--answer 1 (s3-manager-test--keys-page '("c.txt") "t2"))
            (s3-manager-test--answer 2 (s3-manager-test--keys-page '("d.txt") "t3"))
            (s3-manager-test--answer 3 (s3-manager-test--keys-page '("e.txt"))))))
      (should (= 4 (length s3-manager-test--requests)))
      (should (equal (mapcar (lambda (index) (s3-manager-test--token index))
                             '(1 2 3))
                     '("t1" "t2" "t3")))
      (should (equal (s3-manager-test--printed-keys)
                     '("a.txt" "b.txt" "c.txt" "d.txt" "e.txt")))
      (should (equal messages '("S3: loaded 1 of 3 pages"
                                "S3: loaded 2 of 3 pages"
                                "S3: loaded 3 of 3 pages")))
      (should (= 4 s3-manager--pages)))))

(ert-deftest s3-manager-test-one-page-unless-the-prefix-asks-for-more ()
  "A plain `+', a count of 0 and a negative count each send one request, silently."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--keys-page '("a.txt") "t1"))
    (let ((messages
           (s3-manager-test--messages
            (s3-manager-load-more)
            (s3-manager-test--answer 1 (s3-manager-test--keys-page '("b.txt") "t2"))
            (s3-manager-load-more 0)
            (s3-manager-test--answer 2 (s3-manager-test--keys-page '("c.txt") "t3"))
            (s3-manager-load-more -2)
            (s3-manager-test--answer 3 (s3-manager-test--keys-page '("d.txt") "t4")))))
      (should (= 4 (length s3-manager-test--requests)))
      (should (null messages))
      (should (equal (s3-manager-test--printed-keys)
                     '("a.txt" "b.txt" "c.txt" "d.txt"))))))

(ert-deftest s3-manager-test-refresh-of-several-pages-says-nothing-of-progress ()
  "A refresh of three pages reports no page count."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--load-three-pages)
    (let ((messages
           (s3-manager-test--messages
            (s3-manager-refresh)
            (s3-manager-test--answer 3 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
            (s3-manager-test--answer 4 (s3-manager-test--keys-page '("c.txt") "t2"))
            (s3-manager-test--answer 5 (s3-manager-test--keys-page '("d.txt") "t3")))))
      (should-not (seq-some (lambda (message) (string-match-p "loaded" message))
                            messages)))))

(ert-deftest s3-manager-test-refresh-keeps-only-the-pages-that-arrived ()
  "When the second page of a refresh fails, the first is shown and its token is kept."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--load-three-pages)
    (let ((reported nil))
      (cl-letf (((symbol-function 's3-manager--report-error)
                 (lambda (_err &optional context) (push context reported))))
        (s3-manager-refresh)
        (s3-manager-test--answer 3 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
        (should (s3-manager-test--fail 4)))
      (should (equal (s3-manager-test--printed-keys) '("a.txt" "b.txt")))
      (should (equal s3-manager--next-token "t1"))
      (should (eq s3-manager--status 'error))
      (should (equal reported '("list-objects-v2"))))))

(ert-deftest s3-manager-test-failed-page-of-load-more-keeps-rows-and-the-good-pages ()
  "A failed page of `C-u 3 +' keeps the rows shown and the pages that arrived."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
    (let ((reported nil))
      (cl-letf (((symbol-function 's3-manager--report-error)
                 (lambda (_err &optional context) (push context reported))))
        (s3-manager-load-more 3)
        (s3-manager-test--answer 1 (s3-manager-test--keys-page '("c.txt") "t2"))
        (should (s3-manager-test--fail 2)))
      (should (equal (s3-manager-test--printed-keys) '("a.txt" "b.txt" "c.txt")))
      (should (equal s3-manager--next-token "t2"))
      (should (eq s3-manager--status 'error))
      (should (equal reported '("list-objects-v2"))))))

(ert-deftest s3-manager-test-failed-first-page-of-refresh-keeps-old-rows-and-token ()
  "A refresh whose first page fails leaves the rows, the token and the count alone."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
    (s3-manager-load-more)
    (s3-manager-test--answer 1 (s3-manager-test--keys-page '("c.txt") "t2"))
    (let ((shown (buffer-string)))
      (cl-letf (((symbol-function 's3-manager--report-error) #'ignore))
        (s3-manager-refresh)
        (should (s3-manager-test--fail 2)))
      (should (equal (buffer-string) shown))
      (should (equal s3-manager--next-token "t2"))
      (should (= 2 s3-manager--pages))
      (should (eq s3-manager--status 'error)))))

(ert-deftest s3-manager-test-prefix-change-mid-chain-drops-the-old-chain ()
  "Once the prefix moves on, a page of the old chain is neither requested nor shown."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
    (s3-manager-load-more 3)
    (s3-manager--set-prefix "videos/")
    (s3-manager--reload)
    (should (= 3 (length s3-manager-test--requests)))
    (should-not (s3-manager-test--answer 1 (s3-manager-test--keys-page '("c.txt") "t2")))
    (should (= 3 (length s3-manager-test--requests)))
    (should (s3-manager-test--answer 2 (s3-manager-test--keys-page '("videos/v.mp4"))))
    (should (equal (s3-manager-test--printed-keys) '("videos/v.mp4")))
    (should (= 1 s3-manager--pages))))

(ert-deftest s3-manager-test-returning-to-a-prefix-restores-its-count-rows-and-token ()
  "A prefix left and returned to comes back from the cache as it was."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--keys-page '("a.txt" "b.txt") "t1"))
    (s3-manager-load-more)
    (s3-manager-test--answer 1 (s3-manager-test--keys-page '("c.txt") "t2"))
    (should (= 2 s3-manager--pages))
    (s3-manager--object-buffer "production" "media" "videos/")
    (s3-manager-test--answer 2 (s3-manager-test--keys-page '("videos/v.mp4")))
    (should (= 1 s3-manager--pages))
    (s3-manager--object-buffer "production" "media" "")
    (should (= 3 (length s3-manager-test--requests)))
    (should (= 2 s3-manager--pages))
    (should (equal s3-manager--next-token "t2"))
    (should (equal (s3-manager-test--printed-keys) '("a.txt" "b.txt" "c.txt")))))

(ert-deftest s3-manager-test-refresh-keeps-point-on-its-row-and-column ()
  "A row that survives a refresh keeps point, in the same column."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (s3-manager--goto-key "b.txt")
    (move-to-column 34)
    (let ((column (current-column)))
      (s3-manager-refresh)
      (s3-manager-test--answer-last
       (s3-manager-test--page '(("a.txt" . 10) ("b.txt" . 99) ("c.txt" . 30))))
      (should (equal (s3-manager-test--row-key-at-point) "b.txt"))
      (should (= column (current-column))))))

(ert-deftest s3-manager-test-point-moves-to-the-row-below-a-deleted-one ()
  "When the row at point is gone, point goes to the row below it."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (s3-manager--goto-key "b.txt")
    (s3-manager-refresh)
    (s3-manager-test--answer-last
     (s3-manager-test--page '(("a.txt" . 10) ("c.txt" . 30))))
    (should (equal (s3-manager-test--row-key-at-point) "c.txt"))))

(ert-deftest s3-manager-test-point-moves-to-the-nearest-row-above-when-none-below ()
  "When the row at point and all below it are gone, point goes to the row above."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (s3-manager--goto-key "b.txt")
    (s3-manager-refresh)
    (s3-manager-test--answer-last (s3-manager-test--page '(("a.txt" . 10))))
    (should (equal (s3-manager-test--row-key-at-point) "a.txt"))))

(ert-deftest s3-manager-test-point-on-column-titles-goes-to-the-first-entry ()
  "Point on the column titles has no row to follow, so a refresh takes it to the first entry."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (goto-char (point-min))
    (s3-manager-refresh)
    (s3-manager-test--answer-last (s3-manager-test--abc-page))
    (should (equal (s3-manager-test--row-key-at-point) "a.txt"))))

(ert-deftest s3-manager-test-new-prefix-puts-point-on-the-first-entry ()
  "Showing another prefix puts point on its first entry, not on an old row."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (s3-manager--goto-key "b.txt")
    (s3-manager--object-buffer "production" "media" "videos/")
    (s3-manager-test--answer-last
     (s3-manager-test--keys-page '("videos/x.mp4" "videos/y.mp4")))
    (should (equal (s3-manager-test--row-key-at-point) "videos/x.mp4"))))

(ert-deftest s3-manager-test-empty-listing-puts-point-at-point-min ()
  "A refresh that empties the listing leaves point at `point-min'."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (s3-manager--goto-key "b.txt")
    (s3-manager-refresh)
    (s3-manager-test--answer-last (s3-manager-test--page nil))
    (should (= (point-min) (point)))))

(ert-deftest s3-manager-test-forgotten-mark-leaves-point-on-a-markable-row ()
  "Deleting the last object, marked and at point, leaves point on a row a mark can use.
Point must not fall past the rows onto the blank line below them."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (s3-manager--goto-key "c.txt")
    (s3-manager-mark)
    (should (eql (gethash "c.txt" s3-manager--marks) s3-manager--mark-char))
    (s3-manager--forget-marks "production" "media" "" '("c.txt"))
    (should-not (gethash "c.txt" s3-manager--marks))
    (s3-manager-refresh)
    (s3-manager-test--answer-last
     (s3-manager-test--page '(("a.txt" . 10) ("b.txt" . 20))))
    (should (equal (s3-manager-test--row-key-at-point) "b.txt"))
    (s3-manager-mark)
    (should (eql (gethash "b.txt" s3-manager--marks) s3-manager--mark-char))))

(ert-deftest s3-manager-test-each-window-keeps-its-own-row-on-refresh ()
  "Two windows on one listing each keep the row their own point was on."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (let ((b-point (s3-manager-test--position-of "b.txt"))
          (c-point (s3-manager-test--position-of "c.txt")))
      (s3-manager-test--with-two-windows buffer
        (set-window-point win-a b-point)
        (set-window-point win-b c-point)
        (with-current-buffer buffer
          (s3-manager-refresh))
        (s3-manager-test--answer-last
         (s3-manager-test--page '(("a.txt" . 10) ("b.txt" . 99) ("c.txt" . 30))))
        (should (equal (s3-manager-test--key-in-window win-a) "b.txt"))
        (should (equal (s3-manager-test--key-in-window win-b) "c.txt"))))))

(ert-deftest s3-manager-test-explicit-key-moves-every-window-to-it ()
  "A reload asking for a key puts every window showing the listing on that row."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (let ((b-point (s3-manager-test--position-of "b.txt"))
          (c-point (s3-manager-test--position-of "c.txt")))
      (s3-manager-test--with-two-windows buffer
        (set-window-point win-a b-point)
        (set-window-point win-b c-point)
        (with-current-buffer buffer
          (s3-manager--reload nil "c.txt"))
        (should (= 1 (length s3-manager-test--requests)))
        (should (equal (s3-manager-test--key-in-window win-a) "c.txt"))
        (should (equal (s3-manager-test--key-in-window win-b) "c.txt"))))))

(ert-deftest s3-manager-test-missing-key-leaves-each-window-on-its-row ()
  "A key absent from the listing does not pull any window away from its row."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer 0 (s3-manager-test--abc-page))
    (let ((b-point (s3-manager-test--position-of "b.txt"))
          (c-point (s3-manager-test--position-of "c.txt")))
      (s3-manager-test--with-two-windows buffer
        (set-window-point win-a b-point)
        (set-window-point win-b c-point)
        (with-current-buffer buffer
          (s3-manager--reload nil "gone.txt"))
        (should (equal (s3-manager-test--key-in-window win-a) "b.txt"))
        (should (equal (s3-manager-test--key-in-window win-b) "c.txt"))))))

(ert-deftest s3-manager-test-row-cap-drops-only-the-oldest-listing ()
  "Storing listings of 3, 3 and 2 rows under a cap of 5 drops only the first."
  (let ((s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-cache-max-entries 200)
        (s3-manager-cache-max-rows 5)
        (clock 0))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) (cl-incf clock))))
      (s3-manager--cache-put '("p" nil "m" "one/") (make-list 3 'row) nil)
      (s3-manager--cache-put '("p" nil "m" "two/") (make-list 3 'row) nil)
      (s3-manager--cache-put '("p" nil "m" "three/") (make-list 2 'row) nil))
    (should-not (s3-manager--cache-get '("p" nil "m" "one/")))
    (should (s3-manager--cache-get '("p" nil "m" "two/")))
    (should (s3-manager--cache-get '("p" nil "m" "three/")))
    (should (= 2 (hash-table-count s3-manager--cache)))))

(ert-deftest s3-manager-test-newest-listing-is-kept-even-over-the-row-cap ()
  "One listing above the row cap is kept, and nothing else with it."
  (let ((s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-cache-max-entries 200)
        (s3-manager-cache-max-rows 5)
        (clock 0))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) (cl-incf clock))))
      (s3-manager--cache-put '("p" nil "m" "one/") (make-list 2 'row) nil)
      (s3-manager--cache-put '("p" nil "m" "two/") (make-list 9 'row) nil))
    (should-not (s3-manager--cache-get '("p" nil "m" "one/")))
    (should (s3-manager--cache-get '("p" nil "m" "two/")))
    (should (= 1 (hash-table-count s3-manager--cache)))))

(ert-deftest s3-manager-test-entry-cap-still-applies-beside-the-row-cap ()
  "The listing-count cap still evicts, and neither option is changed by it."
  (let ((s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-cache-max-entries 2)
        (s3-manager-cache-max-rows 100000)
        (clock 0))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) (cl-incf clock))))
      (s3-manager--cache-put '("p" nil "m" "one/") (list 'row) nil)
      (s3-manager--cache-put '("p" nil "m" "two/") (list 'row) nil)
      (s3-manager--cache-put '("p" nil "m" "three/") (list 'row) nil))
    (should-not (s3-manager--cache-get '("p" nil "m" "one/")))
    (should (s3-manager--cache-get '("p" nil "m" "two/")))
    (should (s3-manager--cache-get '("p" nil "m" "three/")))
    (should (= 2 (hash-table-count s3-manager--cache)))
    (should (= 2 s3-manager-cache-max-entries))
    (should (= 100000 s3-manager-cache-max-rows))))

(ert-deftest s3-manager-test-cached-bucket-list-comes-back-with-its-rows ()
  "A bucket list served from the cache shows its buckets and no objects."
  (s3-manager-test--with-manual-listing
    (let ((buffer (s3-manager--bucket-buffer "production")))
      (unwind-protect
          (with-current-buffer buffer
            (s3-manager-test--answer 0 (s3-manager-test--json "list-buckets.json"))
            (s3-manager--reload)
            (should (= 1 (length s3-manager-test--requests)))
            (should (equal (sort (mapcar #'car tabulated-list-entries) #'string<)
                           '("backups" "media")))
            (should (null s3-manager--entries)))
        (kill-buffer buffer)))))

(ert-deftest s3-manager-test-bucket-list-keeps-its-sort-across-a-visit ()
  "A bucket list re-sorted by the user keeps that sort after a visit to a bucket."
  (s3-manager-test--with-manual-listing
    (let ((buckets (s3-manager--bucket-buffer "production"))
          (opened nil))
      (unwind-protect
          (cl-letf (((symbol-function 'pop-to-buffer-same-window)
                     (lambda (buffer &rest _) (set-buffer buffer))))
            (with-current-buffer buckets
              (s3-manager-test--answer 0 (s3-manager-test--json "list-buckets.json"))
              (setq tabulated-list-sort-key '("Created" . t))
              (s3-manager--goto-entry "media")
              (s3-manager-open))
            (setq opened (get-buffer (s3-manager--buffer-name "production" "media")))
            (with-current-buffer opened
              (s3-manager-test--answer 1 (s3-manager-test--keys-page '("a.txt")))
              (s3-manager-up))
            (with-current-buffer buckets
              (should (equal tabulated-list-sort-key '("Created" . t)))
              (should (equal (mapcar #'car tabulated-list-entries)
                             '("media" "backups")))))
        (when (buffer-live-p opened) (kill-buffer opened))
        (kill-buffer buckets)))))


;;;; Dry runs
;;
;; Characterisation tests, written against the behaviour as it stood before
;; the rendering was shared with the upload dry run.  They assert the
;; contract, not the implementation, so the extraction is provably a refactor
;; rather than an assertion that it was one.

(defun s3-manager-test--dry-run-text ()
  "Return the dry-run buffer's contents, or nil if it does not exist."
  (when-let* ((buffer (get-buffer "*S3 Manager Dry Run*")))
    (with-current-buffer buffer (buffer-string))))

(defmacro s3-manager-test--with-fresh-dry-run-buffer (&rest body)
  "Run BODY with no dry-run buffer present, and clean up afterwards."
  (declare (indent 0))
  `(progn
     (when (get-buffer "*S3 Manager Dry Run*")
       (kill-buffer "*S3 Manager Dry Run*"))
     (unwind-protect (progn ,@body)
       (when (get-buffer "*S3 Manager Dry Run*")
         (kill-buffer "*S3 Manager Dry Run*")))))

(ert-deftest s3-manager-test-delete-dry-run-argv ()
  "The preview must carry `--dryrun', or it is a recursive delete."
  (let ((argv-file (make-temp-file "s3-dryrun-argv")))
    (unwind-protect
        (s3-manager-test--with-fresh-dry-run-buffer
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "(dryrun) delete: s3://media/images/a.png\n"
                   :argv-file argv-file)
                (s3-manager-delete-recursive-dry-run)
                (should (s3-manager-test--wait
                         (lambda () (s3-manager-test--dry-run-text)))))))
          (should (equal (car (s3-manager-test--argv-records argv-file))
                         (list "--profile" "production"
                               "--no-cli-pager" "--no-cli-auto-prompt"
                               "s3" "rm" "s3://media/images/"
                               "--recursive" "--dryrun"))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-delete-dry-run-renders-the-output ()
  "The CLI's own lines are shown, under a heading naming the target."
  (s3-manager-test--with-fresh-dry-run-buffer
    (s3-manager-test--in-object-buffer
      (s3-manager-test--goto-directory)
      (cl-letf (((symbol-function 'display-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (s3-manager-test--with-fake-aws
            (:stdout "(dryrun) delete: s3://media/images/a.png\n(dryrun) delete: s3://media/images/b.png\n")
          (s3-manager-delete-recursive-dry-run)
          (should (s3-manager-test--wait
                   (lambda () (s3-manager-test--dry-run-text)))))))
    (let ((text (s3-manager-test--dry-run-text)))
      (should (string-match-p "Would delete under s3://media/images/" text))
      (should (string-match-p "a\\.png" text))
      (should (string-match-p "b\\.png" text)))
    (with-current-buffer "*S3 Manager Dry Run*"
      (should (derived-mode-p 'special-mode))
      (should (= (point) (point-min))))))

(ert-deftest s3-manager-test-delete-dry-run-empty-is-explicit ()
  "An empty result must say so rather than showing a blank buffer.
A blank buffer reads as a failure, and the difference matters when the
next keystroke would delete whatever this listed."
  (s3-manager-test--with-fresh-dry-run-buffer
    (s3-manager-test--in-object-buffer
      (s3-manager-test--goto-directory)
      (cl-letf (((symbol-function 'display-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (s3-manager-test--with-fake-aws (:stdout "   \n  ")
          (s3-manager-delete-recursive-dry-run)
          (should (s3-manager-test--wait
                   (lambda () (s3-manager-test--dry-run-text)))))))
    (should (string-match-p "(nothing)" (s3-manager-test--dry-run-text)))))

(ert-deftest s3-manager-test-delete-dry-run-replaces-previous-output ()
  "Two runs must not accumulate: a dry run has one current answer."
  (s3-manager-test--with-fresh-dry-run-buffer
    (s3-manager-test--in-object-buffer
      (cl-letf (((symbol-function 'display-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (s3-manager-test--goto-directory)
        (s3-manager-test--with-fake-aws (:stdout "first-answer\n")
          (s3-manager-delete-recursive-dry-run)
          (should (s3-manager-test--wait
                   (lambda () (s3-manager-test--dry-run-text)))))
        (s3-manager-test--with-fake-aws (:stdout "second-answer\n")
          (s3-manager-delete-recursive-dry-run)
          (should (s3-manager-test--wait
                   (lambda ()
                     (string-match-p "second-answer"
                                     (s3-manager-test--dry-run-text))))))))
    (let ((text (s3-manager-test--dry-run-text)))
      (should (string-match-p "second-answer" text))
      (should-not (string-match-p "first-answer" text)))))

(ert-deftest s3-manager-test-delete-dry-run-refuses-a-non-prefix ()
  "Only a prefix has anything to preview."
  (s3-manager-test--in-object-buffer
    (s3-manager-test--goto-object)
    (should-error (s3-manager-delete-recursive-dry-run) :type 'user-error))
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket nil)
    (should-error (s3-manager-delete-recursive-dry-run) :type 'user-error)))

(ert-deftest s3-manager-test-delete-dry-run-failure-is-reported ()
  "A failed preview reports rather than leaving a stale buffer on screen."
  (s3-manager-test--with-fresh-dry-run-buffer
    (s3-manager-test--with-fresh-error-buffer
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-directory)
        (cl-letf (((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'message) #'ignore))
          (s3-manager-test--with-fake-aws
              (:stderr "An error occurred (AccessDenied) when calling the ListObjectsV2 operation"
               :exit 254)
            (s3-manager-delete-recursive-dry-run)
            (should (s3-manager-test--wait
                     (lambda () (s3-manager-test--error-text)) 5)))))
      (should (string-match-p "AccessDenied" (s3-manager-test--error-text)))
      (should (string-match-p "s3 rm --dryrun" (s3-manager-test--error-text)))
      (should (null (s3-manager-test--dry-run-text))))))


(defun s3-manager-test--dry-run-failure (run)
  "Call RUN in an object buffer, where its dry run fails; return the error report.
Asserts that no preview was shown for the failure."
  (s3-manager-test--with-fresh-dry-run-buffer
    (s3-manager-test--with-fresh-error-buffer
      (cl-letf (((symbol-function 'display-buffer) #'ignore)
                ((symbol-function 'message) #'ignore))
        (s3-manager-test--with-fake-aws
            (:stderr "An error occurred (AccessDenied) when calling the ListObjectsV2 operation"
             :exit 254)
          (s3-manager-test--in-object-buffer
            (funcall run)
            (should (s3-manager-test--wait
                     (lambda () (s3-manager-test--error-text)) 5)))))
      (should (null (s3-manager-test--dry-run-text)))
      (s3-manager-test--error-text))))

(ert-deftest s3-manager-test-dry-run-failures-name-their-command ()
  "A failed preview is reported under its own command, never another one."
  (s3-manager-test--with-upload-source source
    (should (string-match-p
             "s3 cp --dryrun"
             (s3-manager-test--dry-run-failure
              (lambda ()
                (cl-letf (((symbol-function 'read-file-name)
                           (lambda (&rest _) source)))
                  (s3-manager-upload-dry-run)))))))
  (should (string-match-p
           "s3 rm --dryrun"
           (s3-manager-test--dry-run-failure
            (lambda ()
              (s3-manager-test--goto-directory)
              (s3-manager-delete-recursive-dry-run)))))
  (should (string-match-p
           "s3 mv --dryrun"
           (s3-manager-test--dry-run-failure
            (lambda ()
              (s3-manager-test--goto-object)
              (s3-manager-test--copying-to "s3://backup/README.md"
                (s3-manager-copy-dry-run t)))))))

;;;; Viewing

(ert-deftest s3-manager-test-view-file-name-cannot-escape ()
  "S3 keys may be or contain \"..\", which must not name a parent directory.

Building a temporary path from a key directly lets one escape the
directory it is meant to live in: `(expand-file-name \"../../etc/passwd\"
\"/tmp/root/\")' is \"/etc/passwd\"."
  (dolist (case '(("README.md" . "README.md")
                  ("a.tar.gz" . "a.tar.gz")
                  (".." . "s3-object")
                  ("." . "s3-object")
                  ("" . "s3-object")
                  ;; `expand-file-name' expands a leading tilde, so these
                  ;; would resolve to the user's home directory and to
                  ;; root's.  An object keyed "backups/~" is legal in S3.
                  ("~" . "s3-object")
                  ("~root" . "s3-object")
                  ;; Only the leaf is taken, so this reduces to "x", which
                  ;; is a plain name inside the view directory.
                  ("~/x" . "x")))
    (let ((path (s3-manager--local-path (car case) "/tmp/root/")))
      (should (equal path (file-name-concat "/tmp/root/" (cdr case))))
      (should (equal (file-name-directory path) "/tmp/root/"))))
  ;; Only the leaf is taken, so a separator in the name cannot reach past
  ;; the directory: "a/../b" becomes the plain name "b".
  (should (equal (s3-manager--local-path "a/../b" "/tmp/root/")
                 "/tmp/root/b")))

(ert-deftest s3-manager-test-view-destination-is-inside-its-own-directory ()
  (s3-manager-test--with-view-root root
    (let* ((entry (s3-manager-entry--create
                   :type 'object :key "x/README.md" :display-name "README.md"))
           (path (s3-manager--view-destination entry))
           (directory (file-name-directory path)))
      (should (equal (file-name-nondirectory path) "README.md"))
      (should (file-directory-p directory))
      (should (string-prefix-p root directory))
      (should-not (equal root directory))
      ;; Registered for cleanup until a buffer takes it over.
      (should (member directory s3-manager--view-pending)))))

(ert-deftest s3-manager-test-view-destination-stays-inside-for-tilde-names ()
  "Even if the name guard were weakened, the path must not escape."
  (s3-manager-test--with-view-root root
    (let ((path (s3-manager--view-destination
                 (s3-manager-entry--create
                  :type 'object :key "backups/~" :display-name "~"))))
      (should (string-prefix-p root path))
      (should (member (file-name-directory path) s3-manager--view-pending)))))

(ert-deftest s3-manager-test-percent-in-a-key-is-not-a-mode-line-spec ()
  "Header lines are format constructs, so a `%' in a key is interpreted."
  (should (equal (s3-manager--quote-percent "sale-50%-off.png")
                 "sale-50%%-off.png"))
  (should (equal (s3-manager--quote-percent "a%b.txt") "a%%b.txt"))
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--profile "p" s3-manager--bucket "b"
          s3-manager--prefix "50%-off/")
    (s3-manager--update-header-line)
    (should (string-match-p "50%%-off/" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-failed-view-releases-its-directory ()
  "A transfer that fails must not leave an empty view directory behind."
  (let ((s3-manager--view-pending nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-object)
      (cl-letf (((symbol-function 'message) #'ignore))
        (s3-manager-test--with-fake-aws (:stderr "fatal error: nope\\n" :exit 1)
          (s3-manager-view)
          (should (s3-manager-test--wait
                   (lambda () (null s3-manager--operations))))))
      (should (null s3-manager--view-pending)))))

(ert-deftest s3-manager-test-pending-view-directories-are-swept ()
  "Killing the origin buffer mid-download suppresses both callbacks.
The sweep on `kill-emacs-hook' is the only thing left to recover it."
  (let* ((s3-manager--view-pending nil)
         (entry (s3-manager-entry--create
                 :type 'object :key "a.txt" :display-name "a.txt"))
         (path (s3-manager--view-destination entry))
         (directory (file-name-directory path)))
    (write-region "leaked object bytes\n" nil path nil 'silent)
    (should (file-exists-p path))
    (s3-manager--view-discard-all)
    (should-not (file-exists-p path))
    (should-not (file-directory-p directory))
    (should (null s3-manager--view-pending))))

(ert-deftest s3-manager-test-view-refuses-large-objects ()
  "RET is the most-pressed key and must never be unbounded."
  (s3-manager-test--in-many-buffer
    (let ((s3-manager-view-max-size 5))
      (s3-manager--goto-entry
       (car (seq-filter (lambda (e) (eq (s3-manager-entry-type e) 'object))
                        s3-manager--entries)))
      ;; a.txt is 10 bytes in the fixture, over the 5-byte limit here.
      (should-error (s3-manager-view) :type 'user-error)
      (should (null s3-manager--operations)))))

(ert-deftest s3-manager-test-view-refuses-a-prefix ()
  (s3-manager-test--in-many-buffer
    (s3-manager--goto-entry (s3-manager--directory-entry "sub/" ""))
    (should-error (s3-manager-view) :type 'user-error)))

(ert-deftest s3-manager-test-view-refuses-in-the-bucket-list ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket nil)
    (should-error (s3-manager-view) :type 'user-error)))

(ert-deftest s3-manager-test-view-downloads-and-opens-read-only ()
  "The object is fetched to a private copy and shown read-only."
  (let ((argv-file (make-temp-file "s3-view-argv"))
        (view-buffer nil))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-object)
          ;; The view takes over only the window that still shows the listing.
          (set-window-buffer (selected-window) (current-buffer))
          (cl-letf (((symbol-function 'pop-to-buffer-same-window)
                     (lambda (buffer &rest _) (setq view-buffer buffer)))
                    ((symbol-function 'message) #'ignore))
            ;; The double writes the object's contents to the destination
            ;; path, which is the last positional argument.
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (cl-letf* ((original (symbol-function 's3-manager--transfer))
                         ((symbol-function 's3-manager--transfer)
                          (lambda (args description &optional on-done on-failure
                                        on-cancel)
                            ;; Create the file the real CLI would have made.
                            (write-region "hello from s3\n" nil (nth 3 args)
                                          nil 'silent)
                            (funcall original args description
                                     on-done on-failure on-cancel))))
                (s3-manager-view)
                (should (s3-manager-test--wait
                         (lambda () (buffer-live-p view-buffer)))))))
          (let ((argv (car (s3-manager-test--argv-records argv-file))))
            (should (member "s3://media/a.txt" argv))
            (should (member "cp" argv)))
          (with-current-buffer view-buffer
            (should buffer-read-only)
            (should (equal (buffer-string) "hello from s3\n"))
            (should (equal (buffer-name) "a.txt"))
            (should (string-match-p "s3://media/a\\.txt" header-line-format))
            (should s3-manager--view-directory)))
      (when (buffer-live-p view-buffer) (kill-buffer view-buffer))
      (delete-file argv-file))))

(defvar s3-manager-test--pwned nil
  "Set by a file-local `eval:' in a viewed object, which must never run.")

(ert-deftest s3-manager-test-view-applies-no-file-local-settings ()
  "Object bytes are data: a `-*-' line or a Local Variables block is ignored."
  ;; Batch Emacs drops a whole cookie that carries an `eval:', so the
  ;; variables-only cases are the ones that show the file-local settings
  ;; being applied at all.
  (dolist (contents
           (list (concat "-*- fill-column: 33; eval: (setq s3-manager-test--pwned t) -*-\n"
                         "hello\n")
                 (concat "hello\n\nLocal Variables:\nfill-column: 33\n"
                         "eval: (setq s3-manager-test--pwned t)\nEnd:\n")
                 "-*- fill-column: 33 -*-\nhello\n"
                 "hello\n\nLocal Variables:\nfill-column: 33\nEnd:\n"))
    (let* ((s3-manager-test--pwned nil)
           (directory (file-name-as-directory (make-temp-file "s3-view-test-" t)))
           (file (expand-file-name "a.txt" directory))
           (asked nil))
      (unwind-protect
          (progn
            (write-region contents nil file nil 'silent)
            (cl-letf (((symbol-function 'pop-to-buffer-same-window) #'ignore)
                      ((symbol-function 'y-or-n-p)
                       (lambda (&rest _) (setq asked t) nil))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (&rest _) (setq asked t) nil)))
              (s3-manager--display-view file "s3://media/a.txt"))
            (with-current-buffer (find-buffer-visiting file)
              (should-not (eql fill-column 33)))
            (should-not asked)
            (should-not s3-manager-test--pwned))
        (when-let* ((buffer (find-buffer-visiting file)))
          (kill-buffer buffer))
        (delete-directory directory t)))))

(ert-deftest s3-manager-test-view-discard-all-runs-at-exit ()
  "Downloads still pending when Emacs exits are swept by the exit hook."
  (should (memq #'s3-manager--view-discard-all kill-emacs-hook)))

(ert-deftest s3-manager-test-view-picks-a-major-mode-from-the-name ()
  "Visiting a real file is what buys normal mode detection.
The object keeps its own name, so `auto-mode-alist' applies as usual."
  (s3-manager-test--with-view-root root
    (let* ((entry (s3-manager-entry--create
                   :type 'object :key "lib/thing.el" :display-name "thing.el"))
           (path (s3-manager--view-destination entry))
           (buffer nil))
      (should (string-prefix-p root path))
      (unwind-protect
          (progn
            (write-region ";;; thing.el --- x\n(defun thing () nil)\n"
                          nil path nil 'silent)
            (cl-letf (((symbol-function 'pop-to-buffer-same-window)
                       (lambda (b &rest _) (setq buffer b))))
              (s3-manager--display-view path "s3://media/lib/thing.el"))
            (with-current-buffer buffer
              (should (eq major-mode 'emacs-lisp-mode))
              (should buffer-read-only)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest s3-manager-test-view-copy-is-removed-with-the-buffer ()
  "Downloaded object data must not be left lying in the temp directory.

Drives `s3-manager--display-view' rather than re-creating what it does:
setting the variable and adding the hook by hand would make the test
pass even if the production path stopped doing either -- which is the
regression it exists to catch."
  (let* ((s3-manager--view-pending nil)
         (entry (s3-manager-entry--create
                 :type 'object :key "a.txt" :display-name "a.txt"))
         (path (s3-manager--view-destination entry))
         (directory (file-name-directory path))
         (buffer nil))
    (write-region "data\n" nil path nil 'silent)
    (should (file-exists-p path))
    (cl-letf (((symbol-function 'pop-to-buffer-same-window)
               (lambda (b &rest _) (setq buffer b))))
      (s3-manager--display-view path "s3://media/a.txt"))
    ;; Ownership moved from the pending set to the buffer.
    (should (null s3-manager--view-pending))
    (kill-buffer buffer)
    (should-not (file-exists-p path))
    (should-not (file-directory-p directory))))

(ert-deftest s3-manager-test-view-deletes-only-directories-it-created ()
  "A path that escaped its view directory must not take its parent with it."
  (s3-manager-test--with-view-root root
    (let* ((victim (file-name-as-directory (expand-file-name "victim" root)))
           (file (expand-file-name "a.txt" victim))
           (buffer nil)
           (created nil))
      (make-directory victim)
      (write-region "not ours\n" nil file nil 'silent)
      (cl-letf (((symbol-function 's3-manager--local-path)
                 (lambda (_name directory) (setq created directory) file))
                ((symbol-function 'pop-to-buffer-same-window)
                 (lambda (b &rest _) (setq buffer b))))
        (s3-manager--view-destination
         (s3-manager-entry--create :type 'object :key "~" :display-name "~"))
        ;; What a failed transfer does.
        (s3-manager--view-discard (file-name-directory file))
        (should (file-exists-p file))
        (s3-manager--display-view file "s3://media/~")
        (kill-buffer buffer))
      (should (file-exists-p file))
      ;; The directory that was created is still known, so it is swept at exit.
      (should (file-directory-p created))
      (s3-manager--view-discard-all)
      (should-not (file-directory-p created)))))

(ert-deftest s3-manager-test-ret-on-an-object-views-it ()
  "RET dispatches to viewing rather than reporting it unimplemented."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-object)
    (let ((called nil))
      (cl-letf (((symbol-function 's3-manager-view)
                 (lambda () (setq called t))))
        (s3-manager-open))
      (should called))))


;;;; Switching profile

(ert-deftest s3-manager-test-cache-purge-profile ()
  "Only the named profile's listings go."
  (s3-manager-test--with-clean-cache
    (dolist (key '(("a" nil "one" "") ("a" nil "two" "x/")
                   ("b" nil "one" "") ("b" nil "one" "y/")))
      (s3-manager--cache-put key nil nil nil))
    (should (= 2 (s3-manager--cache-purge-profile "a")))
    (should (null (s3-manager--cache-get '("a" nil "one" ""))))
    (should (s3-manager--cache-get '("b" nil "one" "")))
    (should (s3-manager--cache-get '("b" nil "one" "y/")))))

(ert-deftest s3-manager-test-switch-profile-opens-the-new-bucket-list ()
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles '("alpha" "beta"))
    (s3-manager-test--with-fake-aws (:stdout s3-manager-test--no-buckets-json)
      (let ((shown nil))
        (with-temp-buffer
          (s3-manager-mode)
          (setq s3-manager--profile "alpha")
          (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "beta"))
                    ((symbol-function 'pop-to-buffer-same-window)
                     (lambda (b &rest _) (setq shown b)))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-switch-profile)))
        (should (bufferp shown))
        (should (equal (buffer-name shown) "*s3: beta*"))
        (with-current-buffer shown
          (should (equal s3-manager--profile "beta"))
          (should (null s3-manager--bucket))
          (should (s3-manager-test--wait
                   (lambda () (null s3-manager--status)))))
        (kill-buffer shown)))))

(ert-deftest s3-manager-test-switch-profile-purges-the-old-profile ()
  "Section 5.4's invalidation table promises this."
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles '("alpha" "beta"))
    (let ((s3-manager--cache (make-hash-table :test #'equal))
          (s3-manager-cache-max-entries 200)
          (shown nil))
      (dolist (key '(("alpha" nil "one" "") ("alpha" nil "one" "p/")
                     ("beta" nil "one" "")))
        (s3-manager--cache-put key nil nil nil))
      (with-temp-buffer
        (s3-manager-mode)
        (setq s3-manager--profile "alpha")
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "beta"))
                  ((symbol-function 's3-manager--bucket-buffer)
                   (lambda (&rest _) (current-buffer)))
                  ((symbol-function 'pop-to-buffer-same-window)
                   (lambda (b &rest _) (setq shown b)))
                  ((symbol-function 'message) #'ignore))
          (s3-manager-switch-profile)))
      (should (null (s3-manager--cache-get '("alpha" nil "one" ""))))
      (should (null (s3-manager--cache-get '("alpha" nil "one" "p/"))))
      ;; The profile switched to keeps whatever it had.
      (should (s3-manager--cache-get '("beta" nil "one" ""))))))

(ert-deftest s3-manager-test-switch-profile-to-the-same-one-keeps-the-cache ()
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles '("alpha"))
    (let ((s3-manager--cache (make-hash-table :test #'equal))
          (s3-manager-cache-max-entries 200))
      (s3-manager--cache-put '("alpha" nil "one" "") nil nil nil)
      (with-temp-buffer
        (s3-manager-mode)
        (setq s3-manager--profile "alpha")
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "alpha"))
                  ((symbol-function 's3-manager--bucket-buffer)
                   (lambda (&rest _) (current-buffer)))
                  ((symbol-function 'pop-to-buffer-same-window) #'ignore)
                  ((symbol-function 'message) #'ignore))
          (s3-manager-switch-profile)))
      (should (s3-manager--cache-get '("alpha" nil "one" ""))))))

(ert-deftest s3-manager-test-switch-profile-prefix-arg-rereads ()
  (s3-manager-test--with-clean-profiles
    (setq s3-manager--profiles '("stale"))
    (with-temp-buffer
      (s3-manager-mode)
      (cl-letf (((symbol-function 's3-manager-read-profile) #'ignore)
                ((symbol-function 's3-manager--check-version) #'ignore))
        (s3-manager-switch-profile t))
      (should (null s3-manager--profiles)))))

;;;; Source hygiene across the split

(defun s3-manager-test--source-files ()
  "Return the package's source files, or nil if they cannot be located."
  (when-let* ((dir (file-name-directory
                    (or (locate-library "s3-manager") ""))))
    (directory-files dir t "\\`s3-manager\\(-[a-z]+\\)?\\.el\\'")))

(ert-deftest s3-manager-test-no-broken-docstring-escapes ()
  "No source file may write \\= in a string literal.

`\\=' is a docstring escape but not a string-literal one: the reader
drops the backslash, so `foo\\=' in the source becomes `foo=' in the
string and renders as ‘foo=’.  Writing it takes a doubled backslash,
which is easy to forget and impossible to see when reading the source --
this has been introduced and fixed four separate times here.

The convention is a plain apostrophe, so the sequence should never
appear at all."
  (let ((files (s3-manager-test--source-files)))
    (should files)
    (dolist (file files)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        ;; Compared as a pair so a failure names the file, rather than
        ;; reporting a bare nil for whichever of nine it was.
        (should (equal (list (file-name-nondirectory file) nil)
                       (list (file-name-nondirectory file)
                             (and (search-forward "\\=" nil t)
                                  (line-number-at-pos)))))))))

(ert-deftest s3-manager-test-no-accidental-file-local-variables ()
  "No source file may mention the file-local variables marker near its end.

Emacs scans the last 3000 characters of a file for that phrase, so a
comment about *disabling* it becomes a malformed declaration of it -- and
that is not hypothetical: splitting the package into smaller files moved
such a comment from the middle of a 2500-line file into the window, and
loading the result printed \"Local variables list is not properly
terminated\".  A test rather than a fixed comment, because the next split
would reintroduce it."
  (let ((files (s3-manager-test--source-files)))
    (skip-unless files)
    (dolist (file files)
      (let* ((text (with-temp-buffer
                     (insert-file-contents file)
                     (buffer-string)))
             (tail (substring text (max 0 (- (length text) 3000)))))
        (should-not
         (string-match-p (concat "[Ll]ocal " "[Vv]ariables:") tail))))))

(ert-deftest s3-manager-test-every-file-declares-lexical-binding ()
  "A missing cookie makes a file dynamically bound, silently."
  (let ((files (s3-manager-test--source-files)))
    (skip-unless files)
    (dolist (file files)
      (with-temp-buffer
        (insert-file-contents file nil 0 200)
        (should (string-match-p "lexical-binding: t" (buffer-string)))))))


;;;; Evil interoperability

;; Evil is not a dependency of the package -- these tests skip themselves when
;; it is absent, and are tagged so a hermetic run can exclude them.  The Eask
;; manifest lists it as a development dependency so CI does exercise them.

(defmacro s3-manager-test--with-evil-buffer (state &rest body)
  "Run BODY in an `s3-manager-mode' buffer under Evil in STATE.
Enables `evil-local-mode' rather than the global `evil-mode', so the rest
of the suite is unaffected by having run this one."
  (declare (indent 1))
  `(with-temp-buffer
     (s3-manager-mode)
     (evil-local-mode 1)
     (evil-change-state ,state)
     (evil-normalize-keymaps)
     ,@body))

(defun s3-manager-test--evil-shadowed-keys (state)
  "Return the keys of `s3-manager-mode-map' Evil steals in STATE."
  (s3-manager-test--with-evil-buffer state
    (seq-remove
     (lambda (key)
       (let ((command (key-binding (kbd key))))
         (and command
              (symbolp command)
              (string-prefix-p "s3-manager-" (symbol-name command)))))
     '("RET" "^" "g r" "g g" "+" "M-+" "C" "c" "r" "d" "u" "U" "x" "D"))))

(ert-deftest s3-manager-test-evil-does-not-shadow-the-keymap ()
  "Every key this mode binds must survive Evil, in every state.

Evil installs its state keymaps through `emulation-mode-map-alists', which
outranks a major-mode map, and this mode appears in none of Evil's state
lists -- so it gets normal state, where `RET' is `evil-ret', `d' is
`evil-delete' and `g' is a prefix keymap.  Without the overriding-map
registration in the package, this test reports nine of the eleven keys as
shadowed and the browser is unusable under Evil."
  :tags '(evil)
  (skip-unless (ignore-errors (require 'evil nil t)))
  (dolist (state '(normal motion visual))
    (should (equal nil (s3-manager-test--evil-shadowed-keys state)))))

(ert-deftest s3-manager-test-evil-keeps-its-own-unbound-keys ()
  "Registering the map as overriding must not disable Evil wholesale.
Only the keys this mode actually binds may be taken; motion and `:' are
Evil's and must still reach it, or the fix trades one broken keymap for
another."
  :tags '(evil)
  (skip-unless (ignore-errors (require 'evil nil t)))
  (s3-manager-test--with-evil-buffer 'normal
    (should (eq (key-binding (kbd "j")) #'evil-next-line))
    (should (eq (key-binding (kbd "k")) #'evil-previous-line))
    (should (eq (key-binding (kbd ":")) #'evil-ex))
    ;; `G' was ours until the map stopped binding it; Evil gets it back, which
    ;; is half the reason for unbinding it.
    (should (eq (key-binding (kbd "G")) #'evil-goto-line))
    (should (eq (key-binding (kbd "h")) #'evil-backward-char))
    (should (eq (key-binding (kbd "0")) #'evil-beginning-of-line))
    (should (eq (key-binding (kbd "?")) #'evil-search-backward))
    (should (eq (key-binding (kbd "SPC")) #'evil-forward-char))
    (should (eq (key-binding (kbd "w")) #'evil-forward-word-begin))
    ;; Bound in the parent maps, which the overriding map leaves out.
    (should (eq (key-binding (kbd "n")) #'evil-search-next))
    (should (eq (key-binding (kbd "p")) #'evil-paste-after))
    ;; Also inherited, but kept on purpose.
    (should (eq (key-binding (kbd "q")) #'quit-window))))

(ert-deftest s3-manager-test-evil-user-bindings-still-win ()
  "A user's own Evil binding must outrank the package's override.
`evil-make-overriding-map' ranks below custom state bindings; if that ever
changed, personal configuration would silently stop taking effect."
  :tags '(evil)
  (skip-unless (ignore-errors (require 'evil nil t)))
  (let ((s3-manager-mode-map (copy-keymap s3-manager-mode-map)))
    (unwind-protect
        (progn
          (evil-define-key 'normal s3-manager-mode-map (kbd "RET") #'ignore)
          (s3-manager-test--with-evil-buffer 'normal
            (should (eq (key-binding (kbd "RET")) #'ignore))))
      ;; `evil-define-key' caches an auxiliary keymap inside the map it was
      ;; given; drop Evil's copy of it too so later tests see a clean map.
      (evil-normalize-keymaps))))

(ert-deftest s3-manager-test-evil-keeps-the-package-keys-in-each-state ()
  "The package's keys, and `q' and `S', win in normal, motion and visual state."
  :tags '(evil)
  (skip-unless (ignore-errors (require 'evil nil t)))
  (dolist (state '(normal motion visual))
    (s3-manager-test--with-evil-buffer state
      (should (eq (key-binding (kbd "m")) #'s3-manager-mark))
      (should (eq (key-binding (kbd "d")) #'s3-manager-mark-delete))
      (should (eq (key-binding (kbd "x")) #'s3-manager-execute))
      (should (eq (key-binding (kbd "R")) #'s3-manager-rename))
      (should (eq (key-binding (kbd "q")) #'quit-window))
      (should (eq (key-binding (kbd "S")) (keymap-lookup s3-manager-mode-map "S"))))))

(ert-deftest s3-manager-test-evil-takes-a-key-added-after-load ()
  "A key added to the mode map after loading reaches Evil in a new listing."
  :tags '(evil)
  (skip-unless (ignore-errors (require 'evil nil t)))
  (unwind-protect
      (progn
        (keymap-set s3-manager-mode-map "K" #'s3-manager-refresh)
        (s3-manager-test--with-evil-buffer 'normal
          (should (eq (key-binding (kbd "K")) #'s3-manager-refresh))))
    (keymap-unset s3-manager-mode-map "K" t)))

(ert-deftest s3-manager-test-evil-honours-a-user-key-and-remap-for-copy-uri ()
  "`w' is Evil's only while it holds the default; a remapped command follows."
  :tags '(evil)
  (skip-unless (ignore-errors (require 'evil nil t)))
  (let ((s3-manager-mode-map (copy-keymap s3-manager-mode-map)))
    (keymap-set s3-manager-mode-map "w" #'s3-manager-refresh)
    (keymap-set s3-manager-mode-map "<remap> <list-buffers>" #'s3-manager-copy-uri)
    (s3-manager-test--with-evil-buffer 'normal
      (should (eq (key-binding (kbd "w")) #'s3-manager-refresh))
      (should (eq (command-remapping 'list-buffers) #'s3-manager-copy-uri)))
    (evil-normalize-keymaps)))


;;;; Copy between S3 locations

(defmacro s3-manager-test--copying-to (uri &rest body)
  "Run BODY with the destination prompt answered with URI."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'read-string) (lambda (&rest _) ,uri)))
     ,@body))

(ert-deftest s3-manager-test-copy-to-key-is-bound ()
  (should (eq (keymap-lookup s3-manager-mode-map "c") #'s3-manager-copy-to))
  ;; `C' still means "copy to the other window"; the two are different keys.
  (should (eq (keymap-lookup s3-manager-mode-map "C") #'s3-manager-copy)))

(ert-deftest s3-manager-test-copy-to-argv ()
  "A server-side copy is `s3 cp' between two URIs; no bytes come here."
  (let ((argv-file (make-temp-file "s3-copy-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--copying-to "s3://media/backup/README.md"
            (s3-manager-test--with-fake-aws
                (:stdout "" :argv-file argv-file
                 :head-exit 254 :head-stderr s3-manager-test--head-404)
              (s3-manager-copy-to)
              ;; Not `(null s3-manager--operations)': the probe and its timer
              ;; hop run first, so that is already true before anything has
              ;; started.  Wait for the two invocations themselves.
              (s3-manager-test--wait-for-argv argv-file 2)))
          (let ((transfer (nth 1 (s3-manager-test--argv-records argv-file))))
            (should (equal transfer
                           (list "--profile" "production"
                                 "--no-cli-pager" "--no-cli-auto-prompt"
                                 "s3" "cp"
                                 "s3://media/README.md"
                                 "s3://media/backup/README.md"
                                 "--progress-frequency" "1")))
            ;; Both suppress the progress the mode line needs.
            (should-not (member "--quiet" transfer))
            (should-not (member "--only-show-errors" transfer))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-to-probes-the-destination ()
  "The probe must ask the destination's bucket, not the source's."
  (let ((argv-file (make-temp-file "s3-copy-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--copying-to "s3://backup/README.md"
            (s3-manager-test--with-fake-aws
                (:stdout "" :argv-file argv-file
                 :head-exit 254 :head-stderr s3-manager-test--head-404)
              (s3-manager-copy-to)
              (s3-manager-test--wait-for-argv argv-file 2)))
          (let ((records (s3-manager-test--argv-records argv-file)))
            (should (= 2 (length records)))
            (let ((probe (nth 0 records)))
              (should (member "head-object" probe))
              (should (equal (alist-get 'Bucket (s3-manager-test--parameters probe))
                             "backup")))
            (should (member "s3://backup/README.md" (nth 1 records)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-to-declining-the-overwrite-copies-nothing ()
  "The existing object must survive a declined confirmation."
  (let ((argv-file (make-temp-file "s3-copy-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--copying-to "s3://media/backup/README.md"
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file
                   :head-exit 0
                   :head-stdout (json-serialize
                                 '((ContentLength . 10)
                                   (LastModified . "2026-09-01T00:00:00+00:00"))))
                (s3-manager-copy-to)
                (s3-manager-test--wait #'ignore 0.3))))
          ;; The probe ran and the transfer did not.  Counting records is
          ;; not enough: skipping the probe altogether also leaves exactly
          ;; one, so name which invocation it has to be.
          (let ((records (s3-manager-test--argv-records argv-file)))
            (should (= 1 (length records)))
            (should (member "head-object" (car records)))
            (should-not (member "cp" (car records)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-to-refuses-a-self-copy ()
  "`s3 cp SRC SRC' exits 0 having done nothing visible, so we refuse first."
  (let ((argv-file (make-temp-file "s3-copy-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--copying-to "s3://media/README.md"
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (should-error (s3-manager-copy-to) :type 'user-error)))
          ;; Not even the probe ran.
          (should (equal "" (with-temp-buffer
                              (insert-file-contents argv-file)
                              (buffer-string)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-to-refuses-in-the-bucket-list ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--profile "production" s3-manager--bucket nil)
    (should-error (s3-manager-copy-to) :type 'user-error)))

(ert-deftest s3-manager-test-single-copy-unverified-asks-a-typed-question ()
  "When the existence check is refused, a copy is confirmed by a typed answer only."
  (dolist (answer '(nil t))
    (let ((argv-file (make-temp-file "s3-copy-argv"))
          (asked nil)
          (quick nil))
      (unwind-protect
          (progn
            (s3-manager-test--in-object-buffer
              (s3-manager-test--goto-object)
              (s3-manager-test--copying-to "s3://backup/README.md"
                (cl-letf (((symbol-function 'yes-or-no-p)
                           (lambda (p) (push p asked) answer))
                          ((symbol-function 'y-or-n-p)
                           (lambda (p) (push p quick) t))
                          ((symbol-function 'message) #'ignore))
                  (s3-manager-test--with-fake-aws
                      (:stdout "" :argv-file argv-file
                       :head-exit 254 :head-stderr s3-manager-test--head-403)
                    (s3-manager-copy-to)
                    (should (s3-manager-test--wait (lambda () asked)))
                    (when answer
                      (should (s3-manager-test--wait
                               (lambda () (s3-manager-test--cp-records argv-file)))))
                    (s3-manager-test--wait #'ignore 0.3)))))
            (should (string-match-p "anyway" (car asked)))
            (should-not quick)
            (should (= (if answer 1 0)
                       (length (s3-manager-test--cp-records argv-file)))))
        (delete-file argv-file)))))


(ert-deftest s3-manager-test-single-move-unverified-asks-a-typed-question ()
  "A move whose existence check is refused is confirmed by a typed answer, as a copy is."
  (dolist (answer '(nil t))
    (let ((argv-file (make-temp-file "s3-mv-argv"))
          (asked nil)
          (quick nil))
      (unwind-protect
          (progn
            (s3-manager-test--in-object-buffer
              (s3-manager-test--goto-object)
              (s3-manager-test--copying-to "s3://backup/renamed.md"
                (cl-letf (((symbol-function 'yes-or-no-p)
                           (lambda (p) (push p asked) answer))
                          ((symbol-function 'y-or-n-p)
                           (lambda (p) (push p quick) t))
                          ((symbol-function 'message) #'ignore))
                  (s3-manager-test--with-fake-aws
                      (:stdout "" :argv-file argv-file
                       :head-exit 254 :head-stderr s3-manager-test--head-403)
                    (s3-manager-rename)
                    (should (s3-manager-test--wait (lambda () asked)))
                    (when answer
                      (should (s3-manager-test--wait
                               (lambda () (s3-manager-test--mv-records argv-file)))))
                    (s3-manager-test--wait #'ignore 0.3)))))
            (should (string-match-p "anyway" (car asked)))
            (should-not quick)
            (should (= (if answer 1 0)
                       (length (s3-manager-test--mv-records argv-file)))))
        (delete-file argv-file)))))

(ert-deftest s3-manager-test-recursive-questions-say-what-is-unchecked ()
  "Each unbounded form says it does not check overwrites; a move also says it deletes."
  (let ((questions nil))
    (cl-letf (((symbol-function 'yes-or-no-p)
               (lambda (p) (push p questions) nil))
              ((symbol-function 'y-or-n-p)
               (lambda (_) (error "A recursive question must be typed")))
              ((symbol-function 'message) #'ignore))
      (s3-manager-test--with-upload-tree tree
        (s3-manager-test--in-object-buffer
          (cl-letf (((symbol-function 'read-file-name) (lambda (&rest _) tree)))
            (should-error (s3-manager-upload) :type 'user-error))))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-directory)
        (s3-manager-test--copying-to "s3://media/backup/images/"
          (should-error (s3-manager-copy-to) :type 'user-error)))
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-directory)
        (s3-manager-test--copying-to "s3://media/archive/"
          (should-error (s3-manager-rename) :type 'user-error))))
    (should (= 3 (seq-count (lambda (q)
                              (string-match-p "replacing existing objects unchecked" q))
                            questions)))
    (should (= 1 (seq-count (lambda (q) (string-match-p "deleting the originals" q))
                            questions)))))


(ert-deftest s3-manager-test-after-copy-refreshes-every-ancestor ()
  "A new key can bring several prefix rows into existence at once."
  (let ((s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (dolist (prefix '("" "a/" "a/b/" "untouched/"))
      (s3-manager--cache-put (s3-manager--cache-key-for "p" "bk" prefix)
                             nil nil nil))
    (s3-manager--after-copy
     (s3-manager-copy-job--create
      :profile "p" :source-bucket "src" :source-key "x.txt"
      :bucket "bk" :key "a/b/c.txt" :recursive nil))
    (dolist (prefix '("" "a/" "a/b/"))
      (should-not (s3-manager--cache-get
                   (s3-manager--cache-key-for "p" "bk" prefix))))
    ;; A sibling prefix is not touched.
    (should (s3-manager--cache-get
             (s3-manager--cache-key-for "p" "bk" "untouched/")))))

(ert-deftest s3-manager-test-refresh-listing-matches-what-a-buffer-shows ()
  "Matched by content, not by `s3-manager--buffer-name'.

A name lookup is right for every buffer this package creates and wrong
for any other -- including the one that started the copy.  Caught live:
the destination never refreshed, because the buffer holding the listing
was not the one the derived name pointed at."
  (let ((reloaded nil))
    (with-temp-buffer                   ; deliberately not the canonical name
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "bk"
            s3-manager--prefix "a/")
      (cl-letf (((symbol-function 's3-manager--reload)
                 (lambda (&optional _target key) (setq reloaded (or key t)))))
        (s3-manager--refresh-listing "p" "bk" "a/" "a/new.txt")
        (should (equal reloaded "a/new.txt"))
        ;; A different prefix, bucket or profile is left alone.
        (setq reloaded nil)
        (s3-manager--refresh-listing "p" "bk" "other/" "other/x")
        (s3-manager--refresh-listing "p" "elsewhere" "a/" "a/x")
        (s3-manager--refresh-listing "other" "bk" "a/" "a/x")
        (should-not reloaded)))))

(ert-deftest s3-manager-test-copy-to-a-prefix-is-recursive ()
  "A prefix copies with --recursive, after a typed `yes', without probing."
  (let ((argv-file (make-temp-file "s3-copy-argv"))
        (asked nil))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-directory)   ; images/
          (s3-manager-test--copying-to "s3://media/backup/images/"
            (cl-letf (((symbol-function 'yes-or-no-p)
                       (lambda (p) (setq asked p) t))
                      ((symbol-function 'y-or-n-p)
                       (lambda (_) (error "A prefix must not be probed"))))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file)
                (s3-manager-copy-to)
                (s3-manager-test--wait-for-argv argv-file 1))))
          (let ((records (s3-manager-test--argv-records argv-file)))
            ;; No `head-object' anywhere: one probe per key under the prefix
            ;; would be unbounded.  Counting records would be wrong -- the
            ;; refresh afterwards re-lists the prefix on screen, so how many
            ;; there are depends on timing.
            (should-not (seq-find (lambda (r) (member "head-object" r)) records))
            (should (equal (seq-find (lambda (r) (member "cp" r)) records)
                           (list "--profile" "production"
                                 "--no-cli-pager" "--no-cli-auto-prompt"
                                 "s3" "cp"
                                 "s3://media/images/"
                                 "s3://media/backup/images/"
                                 "--recursive"
                                 "--progress-frequency" "1"))))
          ;; `yes-or-no-p', not `y-or-n-p': the same bar as a recursive
          ;; delete, and the question names both URIs in full.
          (should (string-match-p "s3://media/images/" asked))
          (should (string-match-p "s3://media/backup/images/" asked)))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-to-a-prefix-declined-copies-nothing ()
  (let ((argv-file (make-temp-file "s3-copy-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-directory)
          (s3-manager-test--copying-to "s3://media/backup/images/"
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil)))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (should-error (s3-manager-copy-to) :type 'user-error))))
          (should (equal "" (with-temp-buffer
                              (insert-file-contents argv-file)
                              (buffer-string)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-to-a-prefix-keeps-the-destination-literal ()
  "The destination is not given the source's own name; the prompt is truth.

`s3 cp' flattens a prefix into whatever it is given -- measured, the
same trap `s3-manager--upload-key' compensates for on upload -- so the
confirmation names both URIs and the user decides."
  (should (equal (s3-manager--copy-key "backup/" "images/" t) "backup/"))
  ;; Putting them under backup/images/ means saying so, which
  ;; `s3-manager--key-into' is what `C' uses to say it automatically.
  (should (equal (s3-manager--key-into "backup/" "images/") "backup/images/")))

(ert-deftest s3-manager-test-after-copy-purges-the-destination-subtree ()
  "A recursive copy writes below the destination, not only at it."
  (let ((s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (dolist (prefix '("backup/images/" "backup/images/raw/" "backup/other/"))
      (s3-manager--cache-put (s3-manager--cache-key-for "p" "bk" prefix)
                             nil nil nil))
    (s3-manager--after-copy
     (s3-manager-copy-job--create
      :profile "p" :source-bucket "bk" :source-key "images/"
      :bucket "bk" :key "backup/images/" :recursive t))
    (should-not (s3-manager--cache-get
                 (s3-manager--cache-key-for "p" "bk" "backup/images/")))
    (should-not (s3-manager--cache-get
                 (s3-manager--cache-key-for "p" "bk" "backup/images/raw/")))
    ;; A sibling under the same parent survives.
    (should (s3-manager--cache-get
             (s3-manager--cache-key-for "p" "bk" "backup/other/")))))

(ert-deftest s3-manager-test-after-copy-refreshes-a-grandparent-listing ()
  "A new key adds a row at every level above it, not only its parent.

Caught live: a recursive copy into backup/src/ left the listing that was
actually on screen -- the prefix above backup/ -- showing no `backup/'
at all, because only backup/'s own listing was re-read."
  (let ((reloaded nil)
        (s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "bk"
            s3-manager--prefix "self/")     ; two levels above the new key
      (cl-letf (((symbol-function 's3-manager--reload)
                 (lambda (&optional _t key) (push key reloaded))))
        (s3-manager--after-copy
         (s3-manager-copy-job--create
          :profile "p" :source-bucket "bk" :source-key "self/src/"
          :bucket "bk" :key "self/backup/src/" :recursive t))
        ;; Point lands on what appeared at this level: `self/backup/', the
        ;; child on the path, not the full destination key.
        (should (equal reloaded '("self/backup/")))))))

;;;; Rename and move

(defun s3-manager-test--mv-records (file)
  "Return the `s3 mv' invocations the double recorded in FILE."
  (seq-filter (lambda (r) (member "mv" r))
              (s3-manager-test--argv-records file)))

(defun s3-manager-test--listed-prefixes (file)
  "Return the Prefix of each list-objects-v2 call recorded in FILE, \"\" at the root."
  (mapcar (lambda (record)
            (or (alist-get 'Prefix (s3-manager-test--parameters record)) ""))
          (seq-filter (lambda (r) (member "list-objects-v2" r))
                      (s3-manager-test--argv-records file))))

(defun s3-manager-test--copy-uri ()
  "Run `s3-manager-copy-uri' on an empty kill ring; return (KILLS . MESSAGES)."
  (let ((kill-ring nil)
        (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil)
        (interprogram-paste-function nil)
        (messages nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) messages))))
      (s3-manager-copy-uri))
    (cons (mapcar #'substring-no-properties kill-ring) messages)))

(ert-deftest s3-manager-test-copy-uri-key-is-bound ()
  (should (eq (keymap-lookup s3-manager-mode-map "w") #'s3-manager-copy-uri)))

(ert-deftest s3-manager-test-copy-uri-takes-the-row-at-point ()
  "An object gives its own URI, a prefix one ending in a slash."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer
     0 `((CommonPrefixes . (((Prefix . "videos/"))))
         ,@(s3-manager-test--keys-page '("100% é (1).txt" "b.txt"))))
    (dolist (key '("videos/" "100% é (1).txt" "b.txt"))
      (s3-manager--goto-key key)
      (let ((uri (concat "s3://media/" key)))
        (should (equal (s3-manager-test--copy-uri)
                       (list (list uri) (concat "S3: copied " uri))))))))

(ert-deftest s3-manager-test-copy-uri-takes-every-marked-object-at-once ()
  "Marked objects make one kill in listing order; a deletion flag is not a mark."
  (s3-manager-test--in-manual-listing buffer
    (s3-manager-test--answer
     0 (s3-manager-test--keys-page '("a.txt" "b.txt" "c.txt" "d.txt")))
    (puthash "c.txt" s3-manager--mark-char s3-manager--marks)
    (puthash "a.txt" s3-manager--mark-char s3-manager--marks)
    (puthash "b.txt" s3-manager--delete-char s3-manager--marks)
    (s3-manager--goto-key "d.txt")
    (should (equal (s3-manager-test--copy-uri)
                   '(("s3://media/a.txt\ns3://media/c.txt")
                     "S3: copied 2 addresses")))
    ;; The objects are still there, so their marks stay.
    (should (= 3 (hash-table-count s3-manager--marks)))))

(ert-deftest s3-manager-test-copy-uri-takes-the-bucket-at-point ()
  (with-temp-buffer
    (s3-manager-mode)
    (setq tabulated-list-format s3-manager--bucket-list-format)
    (s3-manager--render-buckets
     '((Buckets . (((Name . "media")
                    (CreationDate . "2026-08-01T10:22:31+00:00"))))))
    (s3-manager--goto-first-entry)
    (should (equal (s3-manager-test--copy-uri)
                   '(("s3://media/") "S3: copied s3://media/")))))

(ert-deftest s3-manager-test-copy-uri-refuses-where-there-is-no-row ()
  "Off the rows, or outside a listing, it signals and copies nothing."
  (let ((kill-ring (list "kept")))
    (s3-manager-test--in-object-buffer
      (goto-char (point-max))
      (should-error (s3-manager-copy-uri) :type 'user-error))
    (with-temp-buffer
      (should-error (s3-manager-copy-uri) :type 'user-error))
    (should (equal kill-ring '("kept")))))

(ert-deftest s3-manager-test-rename-key-is-bound ()
  (should (eq (keymap-lookup s3-manager-mode-map "r") #'s3-manager-rename)))

(ert-deftest s3-manager-test-rename-is-bound-to-R-and-r ()
  "`R' is Dired's rename key and runs the same command as `r'; hints name `r'."
  (should (eq (keymap-lookup s3-manager-mode-map "R") #'s3-manager-rename))
  (should (eq (keymap-lookup s3-manager-mode-map "r") #'s3-manager-rename))
  (with-temp-buffer
    (s3-manager-mode)
    (should (equal (substitute-command-keys "\\[s3-manager-rename]") "r"))))

(ert-deftest s3-manager-test-rename-argv-uses-mv ()
  "`s3 mv' copies and deletes per object, so nothing is lost part-way."
  (let ((argv-file (make-temp-file "s3-mv-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--copying-to "s3://media/renamed.md"
            (s3-manager-test--with-fake-aws
                (:stdout "" :argv-file argv-file
                 :head-exit 254 :head-stderr s3-manager-test--head-404)
              (s3-manager-rename)
              (s3-manager-test--wait-for-argv argv-file 2)))
          (let ((transfer (seq-find (lambda (r) (member "mv" r))
                                    (s3-manager-test--argv-records argv-file))))
            (should (equal transfer
                           (list "--profile" "production"
                                 "--no-cli-pager" "--no-cli-auto-prompt"
                                 "s3" "mv"
                                 "s3://media/README.md"
                                 "s3://media/renamed.md"
                                 "--progress-frequency" "1")))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-rename-offers-the-key-for-editing ()
  "The initial input is the object's own URI: edit the leaf to rename."
  (let ((initial nil))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--goto-object)
      (cl-letf (((symbol-function 'read-string)
                 (lambda (_prompt &optional init &rest _)
                   (setq initial init)
                   ;; Accepting it unchanged is a self-move, and refused.
                   init)))
        (should-error (s3-manager-rename) :type 'user-error)))
    (should (equal initial "s3://media/README.md"))))

(ert-deftest s3-manager-test-rename-refuses-an-unedited-key ()
  "Accepting the pre-filled destination is a self-move.

`s3 mv' would catch this exact spelling itself, with exit 252, but only
this spelling -- dropping the trailing slash on a prefix walks past it."
  (let ((argv-file (make-temp-file "s3-mv-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--copying-to "s3://media/README.md"
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (should-error (s3-manager-rename) :type 'user-error)))
          (should (equal "" (with-temp-buffer
                              (insert-file-contents argv-file)
                              (buffer-string)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-failed-move-rereads-both-ends-and-says-what-is-left ()
  "A move that exits 1 has moved some objects: both listings are re-read.
The message says the move stopped part-way and what is still at the source."
  (let ((argv-file (make-temp-file "s3-mv-argv"))
        (messages nil))
    (unwind-protect
        (s3-manager-test--with-fresh-error-buffer
          ;; The destination's listing is on screen too, so it is re-read.
          (with-temp-buffer
            (s3-manager-mode)
            (setq s3-manager--profile "production" s3-manager--bucket "media"
                  s3-manager--prefix "to/")
            (setq tabulated-list-format s3-manager--object-list-format)
            (tabulated-list-init-header)
            (let ((s3-manager--cache (make-hash-table :test #'equal)))
              (s3-manager-test--render
               (s3-manager-test--json "list-objects-root.json")))
            (s3-manager-test--in-object-buffer
              (s3-manager-test--goto-object)
              (cl-letf (((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'message)
                         (lambda (fmt &rest args)
                           (push (apply #'format fmt args) messages))))
                (s3-manager-test--copying-to "s3://media/to/renamed.md"
                  (s3-manager-test--with-fake-aws
                      (:stdout "{}" :exit 1 :argv-file argv-file
                       :stderr "upload failed: s3://media/README.md\\n"
                       :head-exit 254 :head-stderr s3-manager-test--head-404)
                    (s3-manager-rename)
                    (should (s3-manager-test--wait
                             (lambda ()
                               (let ((prefixes (s3-manager-test--listed-prefixes argv-file)))
                                 (and (member "" prefixes)
                                      (member "to/" prefixes))))))
                    (should (s3-manager-test--wait
                             (lambda ()
                               (seq-find (lambda (m) (string-match-p "stopped part-way" m))
                                         messages)))))))))
          (let ((report (seq-find (lambda (m) (string-match-p "stopped part-way" m))
                                  messages)))
            (should (string-match-p "anything not moved is still at the source" report))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-rename-a-prefix-says-the-originals-go ()
  "The typed confirmation must say that a move deletes, not just writes."
  (let ((asked nil))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--goto-directory)
      (s3-manager-test--copying-to "s3://media/archive/"
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (p) (setq asked p) nil)))
          (should-error (s3-manager-rename) :type 'user-error))))
    (should (string-match-p "move" asked))
    (should (string-match-p "deleting the originals" asked))))

(ert-deftest s3-manager-test-after-move-refreshes-both-ends ()
  "A move empties the source as well as filling the destination."
  (let ((s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (dolist (prefix '("" "from/" "to/" "untouched/"))
      (s3-manager--cache-put (s3-manager--cache-key-for "p" "bk" prefix)
                             nil nil nil))
    (s3-manager--after-copy
     (s3-manager-copy-job--create
      :profile "p" :source-bucket "bk" :source-key "from/a.txt"
      :bucket "bk" :key "to/a.txt" :recursive nil :move t))
    (should-not (s3-manager--cache-get (s3-manager--cache-key-for "p" "bk" "to/")))
    (should-not (s3-manager--cache-get (s3-manager--cache-key-for "p" "bk" "from/")))
    (should (s3-manager--cache-get
             (s3-manager--cache-key-for "p" "bk" "untouched/")))))

(ert-deftest s3-manager-test-after-copy-leaves-the-source-alone ()
  "A copy changes nothing at the source, so its listing must survive."
  (let ((s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (s3-manager--cache-put (s3-manager--cache-key-for "p" "bk" "from/")
                           nil nil nil)
    (s3-manager--after-copy
     (s3-manager-copy-job--create
      :profile "p" :source-bucket "bk" :source-key "from/a.txt"
      :bucket "bk" :key "to/a.txt" :recursive nil :move nil))
    (should (s3-manager--cache-get (s3-manager--cache-key-for "p" "bk" "from/")))))

(ert-deftest s3-manager-test-a-rename-in-place-reloads-once ()
  "Both ends are one listing; point belongs on what arrived."
  (let ((reloaded nil)
        (s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "bk"
            s3-manager--prefix "")
      (cl-letf (((symbol-function 's3-manager--reload)
                 (lambda (&optional _t key) (push key reloaded))))
        (s3-manager--after-copy
         (s3-manager-copy-job--create
          :profile "p" :source-bucket "bk" :source-key "old.txt"
          :bucket "bk" :key "new.txt" :recursive nil :move t))
        (should (equal reloaded '("new.txt")))))))

;;;; C dispatches on the other window

(defmacro s3-manager-test--with-other-listing (var bucket prefix profile &rest body)
  "Run BODY with VAR a listing buffer for BUCKET/PREFIX shown in another window."
  (declare (indent 4))
  `(let ((,var (generate-new-buffer "*other listing*")))
     (unwind-protect
         (progn
           (with-current-buffer ,var
             (s3-manager-mode)
             (setq s3-manager--profile ,profile
                   s3-manager--bucket ,bucket
                   s3-manager--prefix ,prefix))
           (save-window-excursion
             (delete-other-windows)
             (set-window-buffer (selected-window) (current-buffer))
             (set-window-buffer (split-window) ,var)
             ,@body))
       (kill-buffer ,var))))

(ert-deftest s3-manager-test-copy-dispatches-to-a-visible-listing ()
  "Another S3 listing in the other window means a server-side copy."
  (let ((argv-file (make-temp-file "s3-C-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--with-other-listing other "backup" "keep/" "production"
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) t)))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file
                   :head-exit 254 :head-stderr s3-manager-test--head-404)
                (s3-manager-copy)
                (s3-manager-test--wait-for-argv argv-file 2))))
          (let ((records (s3-manager-test--argv-records argv-file)))
            ;; The destination is the other window's prefix plus the source's
            ;; own name -- the Dired reading of "copy this there".
            (should (equal (seq-find (lambda (r) (member "cp" r)) records)
                           (list "--profile" "production"
                                 "--no-cli-pager" "--no-cli-auto-prompt"
                                 "s3" "cp"
                                 "s3://media/README.md"
                                 "s3://backup/keep/README.md"
                                 "--progress-frequency" "1")))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-still-downloads-to-dired ()
  "The v0.2.0 behaviour is unchanged when the other window holds Dired."
  (skip-unless (require 'dired nil t))
  (let ((got nil))
    (s3-manager-test--with-dired dired-buffer '("a.txt")
      (s3-manager-test--in-object-buffer
        (s3-manager-test--goto-object)
        (save-window-excursion
          (delete-other-windows)
          (set-window-buffer (selected-window) (current-buffer))
          (set-window-buffer (split-window) dired-buffer)
          (cl-letf (((symbol-function 's3-manager--download)
                     (lambda (_entries) (setq got 'download)))
                    ((symbol-function 's3-manager--copy-into)
                     (lambda (_) (setq got 'server-side))))
            (s3-manager-copy)))))
    (should (eq got 'download))))

(ert-deftest s3-manager-test-copy-refuses-across-profiles ()
  "One invocation carries one --profile, so this is not constructible."
  (let ((argv-file (make-temp-file "s3-C-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer     ; profile "production"
          (s3-manager-test--goto-object)
          (s3-manager-test--with-other-listing other "backup" "" "staging"
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (should-error (s3-manager-copy) :type 'user-error)))
          (should (equal "" (with-temp-buffer
                              (insert-file-contents argv-file)
                              (buffer-string)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-ignores-a-buried-listing ()
  "A listing that exists but is displayed nowhere must not hijack `C'."
  (let ((other (generate-new-buffer "*buried listing*"))
        (got nil))
    (unwind-protect
        (progn
          (with-current-buffer other
            (s3-manager-mode)
            (setq s3-manager--profile "production" s3-manager--bucket "backup"
                  s3-manager--prefix ""))
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-object)
            (save-window-excursion
              (delete-other-windows)
              (set-window-buffer (selected-window) (current-buffer))
              (cl-letf (((symbol-function 's3-manager--download)
                         (lambda (_entries) (setq got 'download)))
                        ((symbol-function 's3-manager--copy-into)
                         (lambda (_) (setq got 'server-side))))
                (s3-manager-copy))))
          (should (eq got 'download)))
      (kill-buffer other))))

(ert-deftest s3-manager-test-copy-target-excludes-the-selected-window ()
  "Asked from the listing itself, the answer is not that listing."
  (s3-manager-test--in-object-buffer
    (save-window-excursion
      (delete-other-windows)
      (set-window-buffer (selected-window) (current-buffer))
      (should-not (s3-manager--copy-target)))))

(ert-deftest s3-manager-test-copy-prefers-the-nearest-window ()
  "With Dired nearer than a second listing, `C' still means Dired.

`s3-manager--visible-listing' answers whether any listing is on screen,
which is the question `s3-manager-dired-do-copy' needs and the wrong one here:
it would turn a download into a server-side copy because of a window the
user was not aiming at."
  (skip-unless (require 'dired nil t))
  (let ((other (generate-new-buffer "*third window listing*")))
    (unwind-protect
        (progn
          (with-current-buffer other
            (s3-manager-mode)
            (setq s3-manager--profile "production" s3-manager--bucket "backup"
                  s3-manager--prefix ""))
          (s3-manager-test--with-dired dired-buffer '("a.txt")
            (s3-manager-test--in-object-buffer
              (save-window-excursion
                (delete-other-windows)
                (set-window-buffer (selected-window) (current-buffer))
                (split-window) (split-window)
                (let ((others (cdr (window-list nil nil (selected-window)))))
                  ;; Dired nearest, the second listing beyond it.
                  (set-window-buffer (nth 0 others) dired-buffer)
                  (set-window-buffer (nth 1 others) other)
                  (should-not (s3-manager--copy-target))
                  ;; Swapped, the listing wins.
                  (set-window-buffer (nth 0 others) other)
                  (set-window-buffer (nth 1 others) dired-buffer)
                  (should (eq (s3-manager--copy-target) other)))))))
      (kill-buffer other))))

(ert-deftest s3-manager-test-copy-dispatches-a-prefix-under-its-own-name ()
  "`C' on a prefix must nest it, not flatten it into the destination.

For an object `s3-manager--copy-key' would append the leaf anyway, so
only a prefix shows whether `s3-manager--key-into' was applied: the
destination has to be keep/images/, never keep/."
  (let ((argv-file (make-temp-file "s3-C-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-directory)   ; images/
          (s3-manager-test--with-other-listing other "backup" "keep/" "production"
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t)))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-copy)
                (s3-manager-test--wait-for-argv argv-file 1))))
          (let ((transfer (seq-find (lambda (r) (member "cp" r))
                                    (s3-manager-test--argv-records argv-file))))
            (should (member "s3://backup/keep/images/" transfer))
            (should-not (member "s3://backup/keep/" transfer))
            (should (member "--recursive" transfer))))
      (delete-file argv-file))))

;;;; Copy dry run

(ert-deftest s3-manager-test-copy-dry-run-matches-the-copy-it-previews ()
  "Every argument deciding *what* moves must be identical in both forms.
A preview that could describe something other than the transfer it
previews would be worse than no preview at all."
  (dolist (move '(nil t))
    (dolist (recursive '(nil t))
      (let* ((job (s3-manager-copy-job--create
                   :profile "p" :source-bucket "a" :source-key "k"
                   :bucket "b" :key "k2" :recursive recursive :move move))
             (real (s3-manager--copy-args job))
             (preview (s3-manager--copy-args job t))
             (decisive (lambda (args)
                         (seq-remove
                          (lambda (a)
                            (member a '("--dryrun" "--progress-frequency" "1")))
                          args))))
        (should (equal (funcall decisive real) (funcall decisive preview)))
        (should (member "--dryrun" preview))
        (should-not (member "--dryrun" real))
        ;; --progress-frequency has nothing to report on a dry run.
        (should-not (member "--progress-frequency" preview))
        ;; The verb travels with the job, so a move is previewed as a move.
        (should (member (if move "mv" "cp") preview))))))

(ert-deftest s3-manager-test-copy-dry-run-renders-and-writes-nothing ()
  "The preview lands in the shared buffer, and no transfer starts."
  (let ((argv-file (make-temp-file "s3-dryrun-argv")))
    (unwind-protect
        (s3-manager-test--with-fresh-dry-run-buffer
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-object)
            (s3-manager-test--copying-to "s3://backup/README.md"
              (cl-letf (((symbol-function 'display-buffer) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "(dryrun) copy: s3://media/README.md to s3://backup/README.md\n"
                     :argv-file argv-file)
                  (s3-manager-copy-dry-run)
                  ;; The argv is recorded before the output is rendered, so
                  ;; waiting on it alone races the buffer this asserts on.
                  (should (s3-manager-test--wait
                           (lambda () (s3-manager-test--dry-run-text))))))))
          (let ((records (s3-manager-test--argv-records argv-file)))
            (should (= 1 (length records)))
            (should (member "--dryrun" (car records)))
            (should-not (member "--progress-frequency" (car records))))
          (let ((text (s3-manager-test--dry-run-text)))
            (should (string-match-p "Would copy s3://media/README.md" text))
            (should (string-match-p "(dryrun) copy:" text))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-dry-run-previews-a-move-with-a-prefix-arg ()
  (let ((argv-file (make-temp-file "s3-dryrun-argv")))
    (unwind-protect
        (s3-manager-test--with-fresh-dry-run-buffer
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-object)
            (s3-manager-test--copying-to "s3://media/renamed.md"
              (cl-letf (((symbol-function 'display-buffer) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "(dryrun) move: x to y\n" :argv-file argv-file)
                  (s3-manager-copy-dry-run t)
                  (should (s3-manager-test--wait
                           (lambda () (s3-manager-test--dry-run-text))))))))
          (should (member "mv" (car (s3-manager-test--argv-records argv-file))))
          (should (string-match-p "Would move"
                                  (s3-manager-test--dry-run-text))))
      (delete-file argv-file))))

(defun s3-manager-test--internal-error-report (stub run)
  "Run RUN in an object buffer whose probe answers 404, and return the error report.
STUB is a cons of a function symbol and its replacement, which signals
the step after the probe.  The report is the one the failure leaves."
  (s3-manager-test--with-fresh-error-buffer
    (cl-letf (((symbol-function (car stub)) (cdr stub))
              ((symbol-function 'message) #'ignore)
              ((symbol-function 'display-buffer) #'ignore))
      (s3-manager-test--with-fake-aws
          (:stdout "" :head-exit 254 :head-stderr s3-manager-test--head-404)
        (s3-manager-test--in-object-buffer
          (funcall run)
          (should (s3-manager-test--wait
                   (lambda () (s3-manager-test--error-text)) 5)))
        (s3-manager-test--error-text)))))

(defun s3-manager-test--failing (&rest _)
  "Stand in for a step that fails after the existence check."
  (error "Injected failure"))

(ert-deftest s3-manager-test-copy-internal-error-is-reported-as-copy ()
  "An error after the probe names the copy, never an upload."
  (let ((report (s3-manager-test--internal-error-report
                 (cons 's3-manager--copy-start #'s3-manager-test--failing)
                 (lambda ()
                   (s3-manager-test--goto-object)
                   (s3-manager-test--copying-to "s3://backup/README.md"
                     (s3-manager-copy-to))))))
    (should (string-match-p "^=== .*  copy$" report))
    (should-not (string-match-p "upload" report))))

(ert-deftest s3-manager-test-move-internal-error-is-reported-as-move ()
  "An error after the probe names the move, never an upload."
  (let ((report (s3-manager-test--internal-error-report
                 (cons 's3-manager--copy-start #'s3-manager-test--failing)
                 (lambda ()
                   (s3-manager-test--goto-object)
                   (s3-manager-test--copying-to "s3://media/renamed.md"
                     (s3-manager-rename))))))
    (should (string-match-p "^=== .*  move$" report))
    (should-not (string-match-p "upload" report))))

(ert-deftest s3-manager-test-create-folder-internal-error-is-reported-as-create-folder ()
  "A failure writing the folder marker names the folder, never an upload."
  (let* ((real (symbol-function 's3-manager--aws-async))
         (stub (cons 's3-manager--aws-async
                     (lambda (args &rest keys)
                       (if (member "put-object" args)
                           (s3-manager-test--failing)
                         (apply real args keys)))))
         (report (s3-manager-test--internal-error-report
                  stub
                  (lambda ()
                    (cl-letf (((symbol-function 'read-string)
                               (lambda (&rest _) "photos")))
                      (s3-manager-create-directory))))))
    (should (string-match-p "^=== .*  create folder$" report))
    (should-not (string-match-p "upload" report))))

(ert-deftest s3-manager-test-copy-dry-run-refuses-a-self-copy ()
  "The guards run before the preview, so it cannot preview the impossible."
  (let ((argv-file (make-temp-file "s3-dryrun-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--copying-to "s3://media/README.md"
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (should-error (s3-manager-copy-dry-run) :type 'user-error)))
          (should (equal "" (with-temp-buffer
                              (insert-file-contents argv-file)
                              (buffer-string)))))
      (delete-file argv-file))))

(cl-defun s3-manager-test--marker-job (&key (bucket "bk") (key "dst/") move)
  "Return a recursive copy of src/ in bk to KEY in BUCKET (a move when MOVE)."
  (s3-manager-copy-job--create
   :profile "p" :source-bucket "bk" :source-key "src/"
   :bucket bucket :key key :recursive t :move move))

(defun s3-manager-test--marker-stub (markers fail-key log)
  "Return a stand-in for `s3-manager--aws-async' answering folder-marker requests.
The listing answers MARKERS, or fails when MARKERS is `fail'.  A put or
delete of FAIL-KEY fails.  Each request is pushed onto the car of LOG."
  (lambda (args &rest props)
    (let ((params (s3-manager-test--parameters args))
          (op (nth 1 args)))
      (pcase op
        ("list-objects-v2"
         (push "list" (car log))
         (if (eq markers 'fail)
             (funcall (plist-get props :on-error)
                      (list 's3-manager-cli-error op 254 "AccessDenied"))
           (funcall (plist-get props :on-success) markers)))
        ((or "put-object" "delete-object")
         (let ((key (alist-get 'Key params)))
           (push (format "%s %s" (if (equal op "put-object") "put" "delete") key)
                 (car log))
           (if (equal key fail-key)
               (funcall (plist-get props :on-error)
                        (list 's3-manager-cli-error op 254 "AccessDenied"))
             (funcall (plist-get props :on-success) nil))))))))

(defun s3-manager-test--run-marker-job (job markers &optional fail-key transfer-outcome)
  "Run JOB with its folder markers answered by MARKERS, FAIL-KEY failing.
TRANSFER-OUTCOME is `failure' to fail the main transfer, else it succeeds.
Return a plist: :events, in order, with messages as their text, and :done,
what DONE received, or `none' when it was never called."
  (let ((log (list nil)) (done 'none))
    (cl-letf (((symbol-function 's3-manager--reload) #'ignore)
              ((symbol-function 's3-manager--transfer)
               (lambda (_args _description &optional on-done on-failure &rest _)
                 (if (eq transfer-outcome 'failure)
                     (funcall on-failure)
                   (funcall on-done))))
              ((symbol-function 's3-manager--aws-async)
               (s3-manager-test--marker-stub markers fail-key log))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) (car log)))))
      (s3-manager--copy-start job (lambda (ok) (setq done ok))))
    (list :events (reverse (car log)) :done done)))

(ert-deftest s3-manager-test-recursive-copy-carries-folder-markers ()
  "Each folder marker lands under the destination; success is announced after the last."
  (let* ((run (s3-manager-test--run-marker-job
               (s3-manager-test--marker-job) '("src/" "src/empty/")))
         (events (plist-get run :events)))
    (should (equal (butlast events) '("list" "put dst/" "put dst/empty/")))
    (should (string-suffix-p "-- done" (car (last events))))
    (should (eq (plist-get run :done) t))
    (should-not (seq-some (lambda (e) (string-prefix-p "delete" e)) events))))

(ert-deftest s3-manager-test-recursive-move-deletes-each-source-marker-after-its-copy ()
  "A source marker is deleted after its own copy; one whose copy fails stays, and the job fails."
  (s3-manager-test--with-fresh-error-buffer
    (let* ((run (s3-manager-test--run-marker-job
                 (s3-manager-test--marker-job :move t)
                 '("src/" "src/empty/") "dst/empty/"))
           (events (plist-get run :events)))
      ;; The failed request is also reported as a message, before the last.
      (should (equal (seq-take events 4)
                     '("list" "put dst/" "delete src/" "put dst/empty/")))
      (should (string-match-p "1 folder marker could not be moved"
                              (car (last events))))
      (should (eq (plist-get run :done) nil))
      (should (string-match-p "put-object" (s3-manager-test--error-text))))))

(ert-deftest s3-manager-test-move-into-a-bucket-root-deletes-without-a-put ()
  "A folder landing on another bucket's root needs no marker there, but its own is deleted."
  (let ((run (s3-manager-test--run-marker-job
              (s3-manager-test--marker-job :bucket "other" :key "" :move t)
              '("src/"))))
    (should (equal (butlast (plist-get run :events)) '("list" "delete src/")))
    (should-not (seq-some (lambda (e) (string-prefix-p "put" e))
                          (plist-get run :events)))
    (should (eq (plist-get run :done) t))))

(ert-deftest s3-manager-test-null-marker-listing-announces-success ()
  (let ((run (s3-manager-test--run-marker-job (s3-manager-test--marker-job) nil)))
    (should (equal (butlast (plist-get run :events)) '("list")))
    (should (string-suffix-p "-- done" (car (last (plist-get run :events)))))
    (should (eq (plist-get run :done) t))))

(ert-deftest s3-manager-test-failed-marker-listing-fails-the-job-and-touches-no-marker ()
  (s3-manager-test--with-fresh-error-buffer
    (let* ((run (s3-manager-test--run-marker-job
                 (s3-manager-test--marker-job :move t) 'fail))
           (events (plist-get run :events)))
      (should (equal (seq-take events 1) '("list")))
      (should (string-match-p "folder markers could not be listed"
                              (car (last events))))
      (should (eq (plist-get run :done) nil)))))

(ert-deftest s3-manager-test-failed-transfer-sends-no-marker-listing ()
  (s3-manager-test--with-fresh-error-buffer
    (let ((run (s3-manager-test--run-marker-job
                (s3-manager-test--marker-job) '("src/") nil 'failure)))
      (should-not (member "list" (plist-get run :events)))
      (should (eq (plist-get run :done) nil)))))

(ert-deftest s3-manager-test-single-object-copy-sends-no-marker-listing ()
  (let* ((job (s3-manager-copy-job--create
               :profile "p" :source-bucket "bk" :source-key "a.txt"
               :bucket "bk" :key "b.txt" :recursive nil :move nil))
         (run (s3-manager-test--run-marker-job job nil)))
    (should-not (member "list" (plist-get run :events)))
    (should (eq (plist-get run :done) t))))

(ert-deftest s3-manager-test-cancel-stops-the-folder-marker-step ()
  "Marker requests are listed as operations, so cancelling stops them and DONE is not called."
  (let ((done 'pending))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--with-fake-aws (:stdout "null" :delay "5")
        (cl-letf (((symbol-function 's3-manager--reload) #'ignore)
                  ((symbol-function 's3-manager--transfer)
                   (lambda (_args _description &optional on-done &rest _)
                     (funcall on-done)))
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                  ((symbol-function 'message) #'ignore))
          (s3-manager--copy-start (s3-manager-test--marker-job)
                                  (lambda (ok) (setq done ok)))
          (should (member "copying"
                          (mapcar (lambda (p) (process-get p 's3-operation))
                                  s3-manager--operations)))
          (s3-manager-cancel)
          (should (s3-manager-test--wait (lambda () (null s3-manager--operations)) 5))
          (s3-manager-test--wait #'ignore 0.3)
          (should (eq done 'pending)))))))

(defun s3-manager-test--run-copy-with-outcome (outcome key move)
  "Run a copy of README.md to KEY (a move when MOVE) ending as OUTCOME.
OUTCOME is `success', `failure' or `cancel'; the transfer is stubbed."
  (cl-letf (((symbol-function 's3-manager--reload) #'ignore)
            ((symbol-function 's3-manager--transfer)
             (lambda (_args _description &optional on-done on-failure on-cancel _silent)
               (pcase outcome
                 ('success (funcall on-done))
                 ('failure (funcall on-failure))
                 ('cancel (funcall on-cancel))))))
    (s3-manager--copy-start
     (s3-manager-copy-job--create
      :profile "p" :source-bucket "bk" :source-key "README.md"
      :bucket "bk" :key key :recursive nil :move move))))

(ert-deftest s3-manager-test-a-move-forgets-the-source-mark ()
  "A moved object is gone, but its mark is keyed by name and outlives it.

Marks are cleared wholesale only when the prefix changes, so renaming a
marked object and later creating something at the old key would hand
that new object a deletion mark the user never set."
  (dolist (outcome '(success failure cancel))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "bk" s3-manager--prefix "")
      (puthash "README.md" s3-manager--delete-char s3-manager--marks)
      (s3-manager-test--run-copy-with-outcome outcome "renamed.md" t)
      (should-not (gethash "README.md" s3-manager--marks)))))

(ert-deftest s3-manager-test-a-copy-keeps-the-source-mark ()
  "A copy leaves the source in place, so its mark still names something.
Whichever way the copy ends, its mark stays."
  (dolist (outcome '(success failure cancel))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "bk" s3-manager--prefix "")
      (puthash "README.md" s3-manager--delete-char s3-manager--marks)
      (s3-manager-test--run-copy-with-outcome outcome "copied.md" nil)
      (should (gethash "README.md" s3-manager--marks)))))

(ert-deftest s3-manager-test-gg-lands-on-an-entry-not-the-header ()
  "The column names are a real line in the buffer, with no entry behind them.

`tabulated-list-use-header-line' is nil here -- the header line carries
the profile and prefix instead -- so `beginning-of-buffer' would leave
point on a row every command refuses."
  (s3-manager-test--in-object-buffer
    (goto-char (point-max))
    (s3-manager-beginning-of-listing)
    (let ((id (tabulated-list-get-id)))
      (should id)
      (should (s3-manager-entry-p id))
      ;; The first row of this fixture, in listing order.
      (should (equal (s3-manager-entry-key id) "images/")))
    ;; And it is genuinely the first entry, not merely some entry.
    (should (eq (point) (save-excursion
                          (goto-char (point-min))
                          (while (null (tabulated-list-get-id)) (forward-line 1))
                          (point))))))

(ert-deftest s3-manager-test-gg-still-takes-a-count ()
  "`5gg' is the Evil idiom, and binding `gg' ourselves must not cost it."
  (s3-manager-test--in-object-buffer
    (goto-char (point-max))
    (s3-manager-beginning-of-listing 3)
    (should (= 3 (line-number-at-pos)))
    ;; The count is a line number, as Evil and `goto-line' both mean it --
    ;; not an index into the entries, which would silently differ by the
    ;; header row.
    (goto-char (point-max))
    (s3-manager-beginning-of-listing 1)
    (should (= 1 (line-number-at-pos)))))

(ert-deftest s3-manager-test-show-report-replaces-and-does-not-steal ()
  "The shared renderer: one current answer, in a window of its own."
  (let ((buffer "*S3 Manager Test Report*"))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'display-buffer) #'ignore))
            (s3-manager--show-report buffer "First:" "one\n")
            (s3-manager--show-report buffer "Second:" "two\n"))
          (with-current-buffer buffer
            ;; Replaced, not appended -- the previous answer described a
            ;; different target.
            (should-not (string-match-p "First" (buffer-string)))
            (should (string-match-p "Second:" (buffer-string)))
            (should (string-match-p "two" (buffer-string)))
            ;; Read-only, and point at the top so the heading is what you see.
            (should (derived-mode-p 'special-mode))
            (should (= (point) (point-min)))))
      (when (get-buffer buffer) (kill-buffer buffer)))))

(ert-deftest s3-manager-test-show-report-spells-out-nothing ()
  "A blank buffer reads as a failure, and the difference matters here."
  (let ((buffer "*S3 Manager Test Report*"))
    (unwind-protect
        (dolist (body (list nil "" "   \n  "))
          (cl-letf (((symbol-function 'display-buffer) #'ignore))
            (s3-manager--show-report buffer "Would do:" body))
          (with-current-buffer buffer
            (should (string-match-p "(nothing)" (buffer-string)))))
      (when (get-buffer buffer) (kill-buffer buffer)))))

(ert-deftest s3-manager-test-dry-run-uses-the-shared-renderer ()
  "`s3-manager--show-dry-run' is the shared renderer plus a buffer name."
  (let (seen)
    (cl-letf (((symbol-function 's3-manager--show-report)
               (lambda (buffer heading body) (setq seen (list buffer heading body)))))
      (s3-manager--show-dry-run "Would delete:" "x\n"))
    (should (equal seen (list s3-manager--dry-run-buffer "Would delete:" "x\n")))))

;;;; Handing over the command for a large transfer

(defmacro s3-manager-test--answering-offer (answer &rest body)
  "Run BODY with the large-transfer offer answered with ANSWER.
ANSWER is one of ?r, ?c or ?q.  Records the prompt in `offered'."
  (declare (indent 1))
  `(let ((offered nil))
     (cl-letf (((symbol-function 'read-multiple-choice)
                (lambda (prompt &rest _)
                  (setq offered prompt)
                  (list ,answer "" ""))))
       ,@body)))

(ert-deftest s3-manager-test-large-transfer-p ()
  "A byte count over the threshold, or anything recursive."
  (let ((s3-manager-large-transfer-size 100))
    (should (s3-manager--large-transfer-p 101))
    (should (s3-manager--large-transfer-p 'unbounded))
    (should-not (s3-manager--large-transfer-p 100))
    (should-not (s3-manager--large-transfer-p 1))
    ;; An object whose size the listing did not carry is not "large".
    (should-not (s3-manager--large-transfer-p nil)))
  ;; Nil is the switch for someone who never wants the question, and it
  ;; turns off the recursive case too.
  (let ((s3-manager-large-transfer-size nil))
    (should-not (s3-manager--large-transfer-p 'unbounded))
    (should-not (s3-manager--large-transfer-p (* 1024 1024 1024)))))

(ert-deftest s3-manager-test-below-the-threshold-just-runs ()
  "The common case must not have grown a prompt."
  (let ((argv-file (make-temp-file "s3-offer-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)          ; README.md, 1234 bytes
          (cl-letf (((symbol-function 'read-multiple-choice)
                     (lambda (&rest _) (error "Must not ask"))))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (let ((s3-manager-large-transfer-size (* 100 1024 1024))
                    (destination (make-temp-name "/tmp/s3out")))
                (cl-letf (((symbol-function 'read-file-name)
                           (lambda (&rest _) destination)))
                  (s3-manager-get)
                  (s3-manager-test--wait-for-argv argv-file 1)))))
          (should (= 1 (length (s3-manager-test--argv-records argv-file)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-above-the-threshold-asks-and-can-still-run ()
  (let ((argv-file (make-temp-file "s3-offer-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)
          (s3-manager-test--answering-offer ?r
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (let ((s3-manager-large-transfer-size 100)   ; README.md is 1234
                    (destination (make-temp-name "/tmp/s3out")))
                (cl-letf (((symbol-function 'read-file-name)
                           (lambda (&rest _) destination)))
                  (s3-manager-get)
                  (s3-manager-test--wait-for-argv argv-file 1))))
            ;; The question names the size, which is what makes it a warning
            ;; rather than an interruption.
            (should (string-match-p "1.2 KiB" offered))
            (should (string-match-p "downloading" offered)))
          (should (= 1 (length (s3-manager-test--argv-records argv-file)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copying-the-command-runs-nothing ()
  "Answering `c' must start no process at all."
  (let ((argv-file (make-temp-file "s3-offer-argv"))
        (kill-ring nil))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--answering-offer ?c
            (cl-letf (((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--goto-object)
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (let ((s3-manager-large-transfer-size 100))
                  (cl-letf (((symbol-function 'read-file-name)
                             (lambda (&rest _) "/tmp/s3out")))
                    (s3-manager-get)
                    (s3-manager-test--wait #'ignore 0.3))))))
          (should (equal "" (with-temp-buffer
                              (insert-file-contents argv-file)
                              (buffer-string)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copied-command-reaches-the-kill-ring ()
  "And it is the command that would have run, program and flags included."
  (let ((kill-ring nil))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--answering-offer ?c
        (cl-letf (((symbol-function 'display-buffer) #'ignore)
                  ((symbol-function 'message) #'ignore))
          (s3-manager-test--goto-object)
          (let ((s3-manager-large-transfer-size 100)
                (s3-manager-endpoint-url nil)
                (s3-manager-endpoint-alist nil))
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (&rest _) "/tmp/s3out")))
              (s3-manager-get)))))
      (let ((copied (current-kill 0)))
        (should (equal copied
                       (s3-manager--command-string
                        (s3-manager--full-argv
                         "production"
                         (s3-manager--get-args "s3://media/README.md"
                                               "/tmp/s3out")))))
        ;; Self-contained: the profile has to travel with it.
        (should (string-match-p "--profile production" copied))
        (should (string-prefix-p "aws " copied))
        ;; And it is in the buffer too, since the kill ring says nothing.
        (with-current-buffer s3-manager--command-buffer
          (should (string-match-p "Run this in a terminal" (buffer-string)))
          (should (string-match-p "s3://media/README.md" (buffer-string))))))))

(ert-deftest s3-manager-test-quitting-the-offer-signals ()
  (s3-manager-test--in-object-buffer
    (s3-manager-test--goto-object)
    (s3-manager-test--answering-offer ?q
      (let ((s3-manager-large-transfer-size 100))
        (cl-letf (((symbol-function 'read-file-name)
                   (lambda (&rest _) "/tmp/s3out")))
          (should-error (s3-manager-get) :type 'user-error))))))

(ert-deftest s3-manager-test-recursive-download-always-offers ()
  "Nothing here knows how much sits under a prefix, so it always asks."
  (let ((argv-file (make-temp-file "s3-offer-argv"))
        (empty (make-temp-file "s3-empty" t)))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-directory)
          (s3-manager-test--answering-offer ?r
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              ;; A threshold far above anything, and it asks regardless.
              (let ((s3-manager-large-transfer-size (* 1024 1024 1024 1024)))
                (cl-letf (((symbol-function 'read-directory-name)
                           (lambda (&rest _) empty)))
                  (s3-manager-get-recursive)
                  (s3-manager-test--wait-for-argv argv-file 1))))
            (should (string-match-p "recursive, size unknown" offered))))
      (delete-file argv-file)
      (delete-directory empty))))

(ert-deftest s3-manager-test-recursive-download-names-a-non-empty-destination ()
  "Refusing the question leaves the destination's files alone and runs nothing."
  (let ((argv-file (make-temp-file "s3-getr-argv"))
        (destination (file-name-as-directory (make-temp-file "s3dlr" t)))
        (question nil))
    (unwind-protect
        (progn
          (write-region "local\n" nil (expand-file-name "README.md" destination)
                        nil 'silent)
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) destination))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (p) (setq question p) nil))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (should-error (s3-manager-get-recursive) :type 'user-error))))
          (should (string-match-p
                   (regexp-quote (file-name-nondirectory
                                  (directory-file-name destination)))
                   question))
          (should-not (s3-manager-test--argv-records argv-file))
          (should (equal "local\n"
                         (with-temp-buffer
                           (insert-file-contents
                            (expand-file-name "README.md" destination))
                           (buffer-string)))))
      (delete-file argv-file)
      (delete-directory destination t))))

(ert-deftest s3-manager-test-recursive-download-runs-once-confirmed ()
  "A yes to the replacement question runs the one recursive copy."
  (let ((argv-file (make-temp-file "s3-getr-argv"))
        (destination (file-name-as-directory (make-temp-file "s3dlr" t))))
    (unwind-protect
        (progn
          (write-region "local\n" nil (expand-file-name "README.md" destination)
                        nil 'silent)
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) destination))
                      ((symbol-function 'yes-or-no-p) (lambda (_) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get-recursive)
                (let ((records (s3-manager-test--wait-for-argv argv-file 1)))
                  (should (= 1 (length records)))
                  (should (member "--recursive" (car records)))
                  (should (member "cp" (car records))))
                (should (s3-manager-test--wait
                         (lambda () (null s3-manager--operations))))))))
      (delete-file argv-file)
      (delete-directory destination t))))

(ert-deftest s3-manager-test-recursive-download-handed-over-asks-nothing-more ()
  "Handing the command over runs nothing here, so nothing here asks to replace."
  (let ((argv-file (make-temp-file "s3-getr-argv"))
        (destination (file-name-as-directory (make-temp-file "s3dlr" t)))
        (replace-asked nil))
    (unwind-protect
        (progn
          (write-region "local\n" nil (expand-file-name "README.md" destination)
                        nil 'silent)
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-directory)
            (s3-manager-test--answering-offer ?c
              (cl-letf (((symbol-function 'read-directory-name)
                         (lambda (&rest _) destination))
                        ((symbol-function 'yes-or-no-p)
                         (lambda (p) (setq replace-asked p) t))
                        ((symbol-function 'y-or-n-p)
                         (lambda (p) (setq replace-asked p) t))
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                  (let ((s3-manager-large-transfer-size 100))
                    (s3-manager-get-recursive))))
              (should (string-match-p "recursive" offered))))
          (should-not replace-asked)
          (should-not (s3-manager-test--argv-records argv-file))
          (should (equal "local\n"
                         (with-temp-buffer
                           (insert-file-contents
                            (expand-file-name "README.md" destination))
                           (buffer-string)))))
      (delete-file argv-file)
      (delete-directory destination t))))

(ert-deftest s3-manager-test-recursive-download-into-empty-asks-nothing ()
  "An empty destination replaces nothing, so neither question is asked."
  (let ((argv-file (make-temp-file "s3-getr-argv"))
        (destination (file-name-as-directory (make-temp-file "s3dlr" t)))
        (asked nil))
    (unwind-protect
        (progn
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) destination))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (p) (push p asked) t))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p) (push p asked) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get-recursive)
                (let ((records (s3-manager-test--wait-for-argv argv-file 1)))
                  (should (= 1 (length records)))
                  (should (member "--recursive" (car records)))))))
          (should-not asked))
      (delete-file argv-file)
      (delete-directory destination t))))

(ert-deftest s3-manager-test-recursive-download-creates-the-directory-when-confirmed ()
  "A missing destination is created once its own question is answered yes."
  (let* ((base (file-name-as-directory (make-temp-file "s3dlbase" t)))
         (destination (concat base "new/"))
         (argv-file (make-temp-file "s3-getr-argv"))
         (asked nil))
    (unwind-protect
        (progn
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) destination))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p) (push p asked) t))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (p) (push p asked) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get-recursive)
                (let ((records (s3-manager-test--wait-for-argv argv-file 1)))
                  (should (= 1 (length records)))
                  (should (member "--recursive" (car records)))))))
          (should (= 1 (length asked)))
          (should (string-match-p "Create .*new/" (car asked)))
          (should (file-directory-p destination)))
      (delete-file argv-file)
      (delete-directory base t))))

(ert-deftest s3-manager-test-recursive-download-creates-nothing-when-declined ()
  "A missing destination is created only after a yes to its own question."
  (let* ((base (file-name-as-directory (make-temp-file "s3dlbase" t)))
         (destination (concat base "new/"))
         (argv-file (make-temp-file "s3-getr-argv"))
         (asked nil))
    (unwind-protect
        (progn
          (s3-manager-test--in-object-buffer
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) destination))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p) (push p asked) nil))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (p) (push p asked) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (should-error (s3-manager-get-recursive) :type 'user-error))))
          (should (= 1 (length asked)))
          (should (string-match-p "Create .*new/" (car asked)))
          (should-not (file-exists-p destination))
          (should-not (s3-manager-test--argv-records argv-file)))
      (delete-file argv-file)
      (delete-directory base t))))


(ert-deftest s3-manager-test-a-recursive-upload-does-not-ask-twice ()
  "It already demands a typed `yes'; two questions for one action is worse.

The typed `yes' is the one that cannot go -- it is there because the
operation is unbounded -- so the offer stands aside rather than stacking
on top of it."
  (s3-manager-test--with-upload-tree tree
    (let ((argv-file (make-temp-file "s3-offer-argv")))
      (unwind-protect
          (s3-manager-test--in-object-buffer
            (cl-letf (((symbol-function 'read-multiple-choice)
                       (lambda (&rest _) (error "Must not ask twice")))
                      ((symbol-function 'read-file-name) (lambda (&rest _) tree))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (let ((s3-manager-large-transfer-size 1))
                  (s3-manager-upload)
                  (s3-manager-test--wait-for-argv argv-file 1))))
            (should (member "--recursive"
                            (car (s3-manager-test--argv-records argv-file)))))
        (delete-file argv-file)))))

(ert-deftest s3-manager-test-a-masked-command-is-flagged ()
  "A redacted command is not the command; say so rather than hand it over."
  (let ((kill-ring nil))
    (cl-letf (((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'message) #'ignore))
      ;; An endpoint carrying credentials is the case redaction exists for.
      (s3-manager--show-commands
       '(("aws" "--endpoint-url" "https://user:hunter2@minio.example.com"
          "s3" "cp" "s3://b/k" "/tmp/o")))
      (with-current-buffer s3-manager--command-buffer
        (should (string-match-p "no longer" (buffer-string)))
        (should-not (string-match-p "hunter2" (buffer-string))))
      (should-not (string-match-p "hunter2" (current-kill 0)))
      ;; An ordinary command carries no such warning.
      (s3-manager--show-commands '(("aws" "s3" "cp" "s3://b/k" "/tmp/o")))
      (with-current-buffer s3-manager--command-buffer
        (should-not (string-match-p "no longer" (buffer-string)))))))

(ert-deftest s3-manager-test-upload-offers-before-probing ()
  "The offer is the first question, not the last.

The size is known locally, so a user who wants the command must not have
to wait for a `head-object' round trip and answer an overwrite question
about an upload they are not going to run."
  (s3-manager-test--with-upload-source source
    (let ((argv-file (make-temp-file "s3-offer-argv")))
      (unwind-protect
          (s3-manager-test--in-object-buffer
            (s3-manager-test--answering-offer ?c
              (cl-letf (((symbol-function 'read-file-name)
                         (lambda (&rest _) source))
                        ((symbol-function 'y-or-n-p)
                         (lambda (&rest _) (error "Must not probe first")))
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                  (let ((s3-manager-large-transfer-size 1))
                    (s3-manager-upload)
                    (s3-manager-test--wait #'ignore 0.3))))
              (should (string-match-p "uploading" offered)))
            ;; Not even the probe ran.
            (should (equal "" (with-temp-buffer
                                (insert-file-contents argv-file)
                                (buffer-string)))))
        (delete-file argv-file)))))

(ert-deftest s3-manager-test-copy-to-offers-before-probing ()
  "Same for a server-side copy: the size is already in the job."
  (let ((argv-file (make-temp-file "s3-offer-argv")))
    (unwind-protect
        (s3-manager-test--in-object-buffer
          (s3-manager-test--goto-object)        ; README.md, 1234 bytes
          (s3-manager-test--answering-offer ?c
            (s3-manager-test--copying-to "s3://media/backup/README.md"
              (cl-letf (((symbol-function 'display-buffer) #'ignore)
                        ;; Reaching the probe's confirmation means the offer
                        ;; did not come first.  Signal rather than block on
                        ;; stdin, so the failure is a failure and not a hang.
                        ((symbol-function 'y-or-n-p)
                         (lambda (&rest _) (error "Must not probe first")))
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                  (let ((s3-manager-large-transfer-size 100))
                    (s3-manager-copy-to)
                    (s3-manager-test--wait #'ignore 0.3)))))
            (should (string-match-p "copying" offered))
            (should (string-match-p "1.2 KiB" offered)))
          (should (equal "" (with-temp-buffer
                              (insert-file-contents argv-file)
                              (buffer-string)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-dired-batch-never-offers ()
  "A batch must not ask per file, whatever the threshold.

It drives `s3-manager--upload-start' once per source, and an answer of
`c' there would leave the callback unfired and the remaining files
never started -- the batch would stall with no summary."
  (skip-unless (require 'dired nil t))
  (let ((said nil))
    (s3-manager-test--with-dired buffer '("a.txt" "b.txt")
      (s3-manager-test--in-object-buffer
        (let ((s3-buffer (current-buffer)))
          (with-current-buffer buffer
            (s3-manager-test--mark-all)
            (cl-letf (((symbol-function 's3-manager--dired-target)
                       (lambda () s3-buffer))
                      ((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                      ((symbol-function 'read-multiple-choice)
                       (lambda (&rest _) (error "Must not ask per file")))
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) said))))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :head-exit 254
                   :head-stderr s3-manager-test--head-404)
                ;; Every file is "large" at this threshold.
                (let ((s3-manager-large-transfer-size 1))
                  (s3-manager-dired-upload)
                  (should (s3-manager-test--wait
                           (lambda ()
                             (seq-find (lambda (m) (string-match-p "uploaded" m))
                                       said)))))))))))
    ;; Both files went, and the batch reported its summary.
    (should (seq-find (lambda (m) (string-match-p "uploaded 2 files" m)) said))))

;;;; The sequential batch driver

(ert-deftest s3-manager-test-run-batch-visits-every-item-in-order ()
  (let (seen (failures 'unset))
    (s3-manager--run-batch
     '(a b c)
     (lambda (item done) (push item seen) (funcall done t))
     (lambda (failed) (setq failures failed))
     1 t)
    (should (equal (nreverse seen) '(a b c)))
    (should (equal failures 0))))

(ert-deftest s3-manager-test-run-batch-counts-failures ()
  "A batch is not atomic: failures are counted, not folded into a total."
  (let ((failures 'unset))
    (s3-manager--run-batch
     '(ok bad ok bad)
     (lambda (item done) (funcall done (eq item 'ok)))
     (lambda (failed) (setq failures failed))
     4 t)
    (should (equal failures 2))))

(ert-deftest s3-manager-test-run-batch-never-overlaps-at-width-one ()
  "One process at a time is the whole point: a listing can hand it hundreds.

Asserted by having START refuse to begin while another item is still
open, which is what a parallel driver would trip."
  (let ((live 0) (peak 0) (order nil) (pending nil))
    (s3-manager--run-batch
     '(1 2 3)
     (lambda (item done)
       (setq live (1+ live)
             peak (max peak live))
       (push item order)
       ;; Finish asynchronously, as a real transfer does.
       (push (lambda () (setq live (1- live)) (funcall done t)) pending))
     #'ignore
     1 t)
    ;; Drain the continuations in the order they were created.
    (while pending
      (let ((next (car (last pending))))
        (setq pending (butlast pending))
        (funcall next)))
    (should (= peak 1))
    (should (equal (nreverse order) '(1 2 3)))))

(ert-deftest s3-manager-test-run-batch-on-nothing ()
  "An empty batch still reports, or the caller never hears back."
  (let ((failures 'unset) (started nil))
    (s3-manager--run-batch
     nil
     (lambda (&rest _) (setq started t))
     (lambda (failed) (setq failures failed))
     4 t)
    (should-not started)
    (should (equal failures 0))))

(ert-deftest s3-manager-test-run-batch-peak-equals-width ()
  (let ((running 0) (peak 0) (waiting nil))
    (s3-manager--run-batch
     '(1 2 3 4 5 6)
     (lambda (_item done)
       (setq running (1+ running) peak (max peak running))
       (push (lambda () (setq running (1- running)) (funcall done t)) waiting))
     #'ignore
     3 t)
    (while waiting
      (funcall (car (last waiting)))
      (setq waiting (butlast waiting)))
    (should (= peak 3))))

(ert-deftest s3-manager-test-run-batch-starts-items-in-order-at-width-two ()
  (let ((started nil) (waiting nil) (finished nil))
    (s3-manager--run-batch
     '(a b c d)
     (lambda (item done)
       (push item started)
       (push (cons item done) waiting))
     (lambda (failed) (setq finished failed))
     2 t)
    (should (equal (reverse started) '(a b)))
    ;; Each completion starts the next item, in order.
    (funcall (cdr (assq 'a waiting)) t)
    (should (equal (reverse started) '(a b c)))
    (funcall (cdr (assq 'b waiting)) t)
    (should (equal (reverse started) '(a b c d)))
    (funcall (cdr (assq 'c waiting)) t)
    (funcall (cdr (assq 'd waiting)) t)
    (should (equal finished 0))))

(ert-deftest s3-manager-test-run-batch-finish-is-called-once-with-the-count ()
  (let ((calls nil))
    (s3-manager--run-batch
     '(ok bad)
     (lambda (item done) (funcall done (eq item 'ok)))
     (lambda (failed) (push failed calls))
     4 t)
    (should (equal calls '(1)))))

(ert-deftest s3-manager-test-run-batch-start-that-signals-counts-as-failed ()
  "A START that signals is recorded and counted, and the rest still run."
  (s3-manager-test--with-fresh-error-buffer
    (let ((ran nil) (finished 'unset))
      (s3-manager--run-batch
       '(good broken also-good)
       (lambda (item done)
         (when (eq item 'broken) (error "Start went wrong"))
         (push item ran)
         (funcall done t))
       (lambda (failed) (setq finished failed))
       1 t)
      (should (equal (nreverse ran) '(good also-good)))
      (should (equal finished 1))
      (should (string-match-p "Start went wrong"
                              (s3-manager-test--error-text))))))

(ert-deftest s3-manager-test-run-batch-continuation-twice-counts-once ()
  (let ((finished 'unset) (calls 0))
    (s3-manager--run-batch
     '(a b)
     (lambda (item done)
       (if (eq item 'a)
           (progn (funcall done nil) (funcall done nil))
         (funcall done t)))
     (lambda (failed) (setq finished failed) (setq calls (1+ calls)))
     1 t)
    (should (equal finished 1))
    (should (= calls 1))))

(ert-deftest s3-manager-test-run-batch-five-thousand-immediate-items-do-not-overflow ()
  "Items that finish at once must not each add a stack frame."
  (let ((finished 'unset))
    (s3-manager--run-batch
     (make-list 5000 'x)
     (lambda (_item done) (funcall done t))
     (lambda (failed) (setq finished failed))
     4 t)
    (should (equal finished 0))))

(ert-deftest s3-manager-test-run-batch-reports-progress-but-not-the-last ()
  "Each completion but the last says how far the batch has got."
  (let ((said nil) (waiting nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
      (s3-manager--run-batch
       '(1 2 3)
       (lambda (_item done) (push done waiting))
       #'ignore
       1)
      (dotimes (_ 3)
        (funcall (car (last waiting)) t)
        (setq waiting (butlast waiting))))
    (should (equal (nreverse said) '("S3: 1 of 3 done" "S3: 2 of 3 done")))))

(ert-deftest s3-manager-test-run-batch-quiet-says-nothing ()
  (let ((said nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
      (s3-manager--run-batch
       '(1 2 3)
       (lambda (_item done) (funcall done t))
       #'ignore
       1 t))
    (should (null said))))

(ert-deftest s3-manager-test-batch-summary-wording ()
  (let (said)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (setq said (apply #'format fmt args)))))
      (s3-manager--batch-summary "uploaded" "file" 1 0)
      (should (equal said "S3: uploaded 1 file"))
      (s3-manager--batch-summary "uploaded" "file" 3 0)
      (should (equal said "S3: uploaded 3 files"))
      ;; A failure names the count and the buffer holding the reasons.
      (s3-manager--batch-summary "copied" "object" 3 2)
      (should (string-match-p "copied 1, 2 failed" said))
      (should (string-match-p (regexp-quote s3-manager--error-buffer) said)))))

(ert-deftest s3-manager-test-repeated-names-are-each-listed-once ()
  (should (equal (s3-manager--repeated '("a" "b" "a" "c" "b" "a")) '("a" "b")))
  (should-not (s3-manager--repeated '("x" "y" "z"))))

;;;; The shared batch probe and its question

(ert-deftest s3-manager-test-probe-each-uses-the-bucket-it-was-given ()
  "A copy's destination need not be the bucket on screen."
  (let ((argv-file (make-temp-file "s3-probe-argv"))
        (done nil))
    (unwind-protect
        (s3-manager-test--in-object-buffer          ; bucket is "media"
          (should (equal s3-manager--bucket "media"))
          (s3-manager-test--with-fake-aws
              (:head-exit 254 :head-stderr s3-manager-test--head-404
               :argv-file argv-file)
            (s3-manager--probe-each
             "backup" '("a.txt" "b.txt")
             (lambda (existing unchecked) (setq done (list existing unchecked))))
            (should (s3-manager-test--wait (lambda () done))))
          (let ((records (s3-manager-test--argv-records argv-file)))
            (should (= 2 (length records)))
            (dolist (r records)
              (should (equal "backup"
                             (alist-get 'Bucket (s3-manager-test--parameters r)))))
            ;; Both absent, so neither is reported as existing.
            (should (equal done '(nil nil)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-probe-each-keeps-listing-order ()
  "The ordering is what makes the confirmation reproducible."
  (let ((done nil))
    (s3-manager-test--in-object-buffer
      (s3-manager-test--with-fake-aws
          (:head-exit 0 :head-stdout (json-serialize '((ContentLength . 1))))
        (s3-manager--probe-each
         "media" '("one" "two" "three")
         (lambda (existing unchecked) (setq done (list existing unchecked))))
        (should (s3-manager-test--wait (lambda () done)))))
    (should (equal (car done) '("one" "two" "three")))))

(ert-deftest s3-manager-test-probe-each-answers-in-keys-order-whatever-the-arrival ()
  "Answers that arrive backwards still come out in the order of KEYS."
  (s3-manager-test--with-fresh-error-buffer
   (let ((callbacks nil) (done nil)
         (unreachable (list 's3-manager-cli-error "head-object" 255 "Could not connect")))
    (cl-letf (((symbol-function 's3-manager--aws-async)
               (lambda (_argv &rest keys)
                 (push (cons (plist-get keys :on-success)
                             (plist-get keys :on-error))
                       callbacks))))
      (with-temp-buffer
        (s3-manager-mode)
        (setq s3-manager--profile "production")
        (s3-manager--probe-each
         "media" '("a" "b" "c" "d")
         (lambda (existing unchecked) (setq done (list existing unchecked)))))
      ;; Started in KEYS order, so reversing gives the order each was started.
      ;; Answer newest first: a and c exist, b and d could not be checked.
      (let ((ordered (reverse callbacks)))
        (should (= 4 (length ordered)))
        (funcall (cdr (nth 3 ordered)) unreachable)
        (funcall (car (nth 2 ordered)) nil)
        (funcall (cdr (nth 1 ordered)) unreachable)
        (funcall (car (nth 0 ordered)) nil)))
    (should (equal done '(("a" "c") ("b" "d")))))))

(ert-deftest s3-manager-test-probe-each-reports-a-start-that-fails-as-unchecked ()
  "A probe that could not start is unchecked, never read as absent."
  (let ((done nil))
    (s3-manager-test--with-fresh-error-buffer
      (s3-manager-test--in-object-buffer
        (cl-letf (((symbol-function 's3-manager--aws-async)
                   (lambda (&rest _) (error "No such program"))))
          (s3-manager--probe-each
           "media" '("only")
           (lambda (existing unchecked) (setq done (list existing unchecked))))))
      (should (equal done '(nil ("only")))))))

(ert-deftest s3-manager-test-batch-question-names-what-it-found ()
  "One question for the batch, naming the count and roughly which."
  (should (equal (s3-manager--batch-question "Upload 2 files to s3://b/p/" nil nil)
                 "Upload 2 files to s3://b/p/? "))
  (let ((q (s3-manager--batch-question "Copy 5 objects to s3://b/p/"
                                       '("a" "b" "c" "d") '("e"))))
    (should (string-match-p "overwriting 4 (a, b, c, …)" q))
    ;; Only the first three are named: a prompt that scrolls is one nobody
    ;; reads, and the count already says how many there are.
    (should-not (string-match-p ", d" q))
    (should (string-match-p "1 unchecked" q))))

(ert-deftest s3-manager-test-name-some-ellipsizes-past-three ()
  "Up to three names are joined; a fourth is replaced by an ellipsis."
  (should (equal (s3-manager--name-some nil) ""))
  (should (equal (s3-manager--name-some '("a" "b" "c")) "a, b, c"))
  (should (equal (s3-manager--name-some '("a" "b" "c" "d")) "a, b, c, …")))


;;;; Refresh targets, so a batch can union them

(ert-deftest s3-manager-test-copy-targets-puts-the-destination-first ()
  "A rename in place makes both ends one listing; point belongs on what came."
  (let ((targets (s3-manager--copy-targets
                  (s3-manager-copy-job--create
                   :profile "p" :source-bucket "bk" :source-key "old.txt"
                   :bucket "bk" :key "new.txt" :move t))))
    ;; Both ends name the bucket root, and the destination is the first of
    ;; them, which is what `--refresh-targets' keeps.
    (should (equal targets '(("bk" "" "new.txt") ("bk" "" "old.txt"))))))

(ert-deftest s3-manager-test-copy-targets-omits-the-source-for-a-copy ()
  "A copy changes nothing at the source, so its listing must not be re-read."
  (should (equal (s3-manager--copy-targets
                  (s3-manager-copy-job--create
                   :profile "p" :source-bucket "bk" :source-key "from/a.txt"
                   :bucket "bk" :key "to/a.txt" :move nil))
                 '(("bk" "to/" "to/a.txt") ("bk" "" "to/")))))

(ert-deftest s3-manager-test-refresh-targets-reads-each-listing-once ()
  "The point of the split: N jobs into one prefix is one re-fetch, not N.

`--refresh-targets' invalidates before reloading, so a duplicate would
be a real second request against the service."
  (let ((reloaded nil)
        (s3-manager--cache (make-hash-table :test #'equal))
        (s3-manager-endpoint-url nil)
        (s3-manager-endpoint-alist nil))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "p" s3-manager--bucket "bk"
            s3-manager--prefix "to/")
      (cl-letf (((symbol-function 's3-manager--reload)
                 (lambda (&optional _t key) (push key reloaded))))
        ;; What a three-object batch into one prefix would hand it.
        (s3-manager--refresh-targets
         "p" '(("bk" "to/" "to/a.txt")
               ("bk" "to/" "to/b.txt")
               ("bk" "to/" "to/c.txt")))
        ;; One reload, and point on the first -- the destination of the
        ;; first job, not the last.
        (should (equal reloaded '("to/a.txt")))))))

(ert-deftest s3-manager-test-purge-subtrees-only-for-a-recursive-job ()
  "A single object writes at its prefix, never below it.

Asserted on the calls rather than on the cache: a non-recursive purge
would be handed an object key, which happens to match no cached prefix
in most listings, so a cache check cannot tell the two apart."
  (let (purged)
    (cl-letf (((symbol-function 's3-manager--refresh-subtree)
               (lambda (_profile bucket prefix)
                 (push (cons bucket prefix) purged))))
      (s3-manager--purge-subtrees
       (s3-manager-copy-job--create
        :profile "p" :source-bucket "bk" :source-key "a.txt"
        :bucket "bk" :key "to/a.txt" :recursive nil :move t))
      (should-not purged)
      ;; Recursive: the destination subtree, and the source's too on a move.
      (s3-manager--purge-subtrees
       (s3-manager-copy-job--create
        :profile "p" :source-bucket "src" :source-key "from/"
        :bucket "bk" :key "to/" :recursive t :move t))
      (should (equal (nreverse purged) '(("bk" . "to/") ("src" . "from/"))))
      ;; Recursive copy: the destination only, since the source still stands.
      (setq purged nil)
      (s3-manager--purge-subtrees
       (s3-manager-copy-job--create
        :profile "p" :source-bucket "src" :source-key "from/"
        :bucket "bk" :key "to/" :recursive t :move nil))
      (should (equal purged '(("bk" . "to/")))))))

;;;; The mark character is stored, not hardcoded

(ert-deftest s3-manager-test-a-mark-stores-its-character ()
  "The value is the tag, so a second kind needs no second table."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-object)
    (s3-manager-mark-delete)
    (let ((marked (hash-table-keys s3-manager--marks)))
      (should (= 1 (length marked)))
      (should (eql s3-manager--delete-char
                   (gethash (car marked) s3-manager--marks))))))

(ert-deftest s3-manager-test-entries-marked-reads-only-the-delete-char ()
  "`x' acts on the flag, and will keep doing so once `*' exists."
  (s3-manager-test--in-many-buffer
    (let ((keys (mapcar #'s3-manager-entry-key
                        (seq-filter (lambda (e)
                                      (eq (s3-manager-entry-type e) 'object))
                                    s3-manager--entries))))
      (should (> (length keys) 1))
      (puthash (nth 0 keys) s3-manager--delete-char s3-manager--marks)
      ;; Any other character is not a deletion flag, whatever it means later.
      (puthash (nth 1 keys) ?* s3-manager--marks)
      (should (equal (s3-manager-test--flagged-keys) (list (nth 0 keys)))))))

(ert-deftest s3-manager-test-entries-marked-skips-a-directory ()
  "A zero-byte object whose key ends in a slash is in Contents too.

`s3-manager--markable-entry-at-point' refuses to mark a prefix, but the
reader must not trust that: the table is keyed by string, and both rows
carry the same key."
  (s3-manager-test--in-many-buffer
    (let ((directory (seq-find (lambda (e)
                                 (eq (s3-manager-entry-type e) 'directory))
                               s3-manager--entries)))
      (should directory)
      (puthash (s3-manager-entry-key directory) s3-manager--delete-char
               s3-manager--marks)
      (should-not (s3-manager--entries-marked s3-manager--delete-char))
      (should-not (s3-manager-test--flagged-keys)))))

(ert-deftest s3-manager-test-put-tag-renders-and-clears ()
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-object)
    (s3-manager--put-tag ?D)
    (should (equal "D" (buffer-substring (line-beginning-position)
                                         (1+ (line-beginning-position)))))
    (s3-manager--put-tag nil)
    (should (equal " " (buffer-substring (line-beginning-position)
                                         (1+ (line-beginning-position)))))))

;;;; Handing over every command in a batch

(ert-deftest s3-manager-test-show-commands-hands-over-all-of-them ()
  "A batch is N commands; handing over one of them would be a lie."
  (let ((kill-ring nil))
    (cl-letf (((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'message) #'ignore))
      (s3-manager--show-commands
       '(("aws" "s3" "cp" "s3://b/one" "/tmp/one")
         ("aws" "s3" "cp" "s3://b/two" "/tmp/two")
         ("aws" "s3" "cp" "s3://b/three" "/tmp/three")))
      ;; One kill, not three: three kills would be yanked back in reverse.
      (should (= 1 (length kill-ring)))
      (let ((copied (current-kill 0)))
        (should (equal (split-string copied "\n" t)
                       '("aws s3 cp s3://b/one /tmp/one"
                         "aws s3 cp s3://b/two /tmp/two"
                         "aws s3 cp s3://b/three /tmp/three"))))
      (with-current-buffer s3-manager--command-buffer
        ;; Plural heading, and every command present.
        (should (string-match-p "Run these in a terminal" (buffer-string)))
        (should (string-match-p "s3://b/three" (buffer-string)))))))

(ert-deftest s3-manager-test-one-command-gets-the-singular-heading ()
  "A batch of one still reads as one."
  (let ((kill-ring nil))
    (cl-letf (((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'message) #'ignore))
      (s3-manager--show-commands '(("aws" "s3" "ls" "s3://b/p/")))
      (should (equal (current-kill 0) "aws s3 ls s3://b/p/"))
      (with-current-buffer s3-manager--command-buffer
        (should (string-match-p "Run this in a terminal" (buffer-string)))))))

(ert-deftest s3-manager-test-a-batch-of-commands-pastes-into-a-shell ()
  "The block has to run as a sequence, not merely look like one."
  (skip-unless (executable-find "sh"))
  (let ((kill-ring nil))
    (cl-letf (((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'message) #'ignore))
      (s3-manager--show-commands
       (list (list "printf" "[%s]" "s3://b/has space.txt")
             (list "printf" "[%s]" "s3://b/semi;colon&"))))
    (let ((output (with-output-to-string
                    (with-current-buffer standard-output
                      (call-process "sh" nil t nil "-c" (current-kill 0))))))
      (should (equal output "[s3://b/has space.txt][s3://b/semi;colon&]")))))

(ert-deftest s3-manager-test-offer-commands-hands-over-every-one ()
  "And the offer passes the whole list through, not just the first."
  (let ((kill-ring nil))
    (cl-letf (((symbol-function 'read-multiple-choice)
               (lambda (&rest _) (list ?c "" "")))
              ((symbol-function 'display-buffer) #'ignore)
              ((symbol-function 'message) #'ignore))
      (with-temp-buffer
        (s3-manager-mode)
        (setq s3-manager--profile "production")
        (let ((s3-manager-large-transfer-size 1)
              (s3-manager-endpoint-url nil)
              (s3-manager-endpoint-alist nil))
          (should-not (s3-manager--offer-commands
                       '(("s3" "cp" "s3://b/one" "/tmp/one")
                         ("s3" "cp" "s3://b/two" "/tmp/two"))
                       "copying 2 objects" 999)))))
    (let ((lines (split-string (current-kill 0) "\n" t)))
      (should (= 2 (length lines)))
      ;; Each carries the base args, so each is runnable on its own.
      (dolist (line lines)
        (should (string-match-p "--profile production" line))
        (should (string-prefix-p "aws " line))))))

;;;; `m' marks, and `x' still acts only on the flag

(ert-deftest s3-manager-test-execute-ignores-a-general-mark ()
  "The property the two characters exist for.

A mark is a noun and nothing in the table records a verb, so \"execute
the marks\" has no referent.  Conflate the two and `x' deletes the
objects someone selected in order to copy them -- a data-loss bug
designed in rather than introduced."
  (let ((argv-file (make-temp-file "s3-execute-argv")))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-object)
          (s3-manager-mark)                     ; `*', not `D'
          (s3-manager-test--with-fake-aws (:stdout "{}" :argv-file argv-file)
            ;; Nothing is flagged, so `x' must refuse rather than act on `*'.
            (should-error (s3-manager-execute) :type 'user-error))
          (should (equal "" (with-temp-buffer
                              (insert-file-contents argv-file)
                              (buffer-string))))
          ;; And the mark is still there: refusing must not have cleared it.
          (should (= 1 (hash-table-count s3-manager--marks))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-marked-entries-ignores-the-delete-flag ()
  "The converse: a transfer must not act on what was flagged for deletion."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-object)
    (s3-manager-mark-delete)                    ; `D', not `*'
    ;; No `*' anywhere, so the fallback applies and it is the row at point.
    (goto-char (point-max))
    (forward-line -1)
    (let ((entries (s3-manager--marked-entries)))
      (should (= 1 (length entries)))
      (should (equal (s3-manager-entry-key (car entries))
                     (s3-manager-entry-key (tabulated-list-get-id)))))))

(ert-deftest s3-manager-test-mark-key-is-bound-and-tags ()
  (should (eq (keymap-lookup s3-manager-mode-map "m") #'s3-manager-mark))
  (should (eq (keymap-lookup s3-manager-mode-map "d") #'s3-manager-mark-delete))
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-object)
    (let ((line (line-number-at-pos)))
      (s3-manager-mark)
      ;; Tagged with `*', and point moved down as `d' does.
      (save-excursion
        (goto-char (point-min))
        (forward-line (1- line))
        (should (equal "*" (buffer-substring (line-beginning-position)
                                             (1+ (line-beginning-position))))))
      (should (= (1+ line) (line-number-at-pos))))))

(ert-deftest s3-manager-test-both-marks-coexist ()
  "Different rows may carry different marks, and each renders its own."
  (s3-manager-test--in-many-buffer
    (let ((objects (seq-filter (lambda (e) (eq (s3-manager-entry-type e) 'object))
                               s3-manager--entries)))
      (should (> (length objects) 1))
      (s3-manager--goto-entry (nth 0 objects))
      (s3-manager-mark)
      (s3-manager--goto-entry (nth 1 objects))
      (s3-manager-mark-delete)
      (should (eql s3-manager--mark-char
                   (gethash (s3-manager-entry-key (nth 0 objects))
                            s3-manager--marks)))
      (should (eql s3-manager--delete-char
                   (gethash (s3-manager-entry-key (nth 1 objects))
                            s3-manager--marks)))
      ;; And a repaint restores both from the table, not from the buffer.
      (s3-manager--print-list)
      (s3-manager--goto-entry (nth 0 objects))
      (should (equal "*" (buffer-substring (line-beginning-position)
                                           (1+ (line-beginning-position)))))
      (s3-manager--goto-entry (nth 1 objects))
      (should (equal "D" (buffer-substring (line-beginning-position)
                                           (1+ (line-beginning-position))))))))

(ert-deftest s3-manager-test-unmark-removes-either-kind ()
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-object)
    (s3-manager-mark)
    (s3-manager-test--goto-object)
    (s3-manager-unmark)
    (should (zerop (hash-table-count s3-manager--marks)))
    (s3-manager-test--goto-object)
    (s3-manager-mark-delete)
    (s3-manager-test--goto-object)
    (s3-manager-unmark)
    (should (zerop (hash-table-count s3-manager--marks)))))

(ert-deftest s3-manager-test-a-prefix-cannot-be-marked-either-way ()
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-directory)
    (should-error (s3-manager-mark) :type 'user-error)
    (should-error (s3-manager-mark-delete) :type 'user-error)
    (should (zerop (hash-table-count s3-manager--marks)))))



;;;; The downloads act on the marked objects

(defun s3-manager-test--goto-key (key)
  "Put point on the row for KEY."
  (s3-manager--goto-entry
   (car (seq-filter (lambda (e) (equal (s3-manager-entry-key e) key))
                    s3-manager--entries))))

(defun s3-manager-test--record-uri (record)
  "Return the s3:// argument in argv RECORD."
  (seq-find (lambda (a) (string-prefix-p "s3://" a)) record))

(ert-deftest s3-manager-test-get-downloads-every-marked-object ()
  "Two marks, one directory, two transfers -- and point's row is not one."
  (let ((argv-file (make-temp-file "s3-get-argv"))
        (directory (make-temp-file "s3-get-dir" t)))
    (unwind-protect
        (progn
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")
            (s3-manager-mark)               ; marks a.txt, advances to b.txt
            (s3-manager-mark)
            ;; Point is left somewhere else entirely: the marks decide.
            (s3-manager-test--goto-key "c.txt")
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) directory))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get)
                (should (s3-manager-test--wait
                         (lambda ()
                           (>= (length (s3-manager-test--argv-records
                                        argv-file))
                               2)))))))
          (let ((records (s3-manager-test--argv-records argv-file)))
            (should (= 2 (length records)))
            (should (equal (sort (mapcar #'s3-manager-test--record-uri records)
                                 #'string<)
                           '("s3://media/a.txt" "s3://media/b.txt")))
            ;; Each lands under its own name, in the one directory.
            (should (equal
                     (sort (mapcar (lambda (r)
                                     (seq-find (lambda (a)
                                                 (string-prefix-p directory a))
                                               r))
                                   records)
                           #'string<)
                     (list (expand-file-name "a.txt" directory)
                           (expand-file-name "b.txt" directory))))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-get-ignores-the-deletion-flag ()
  "`D' is a deferred commitment to destroy, never a selection to download.
The mirror of `x' ignoring `*', and the reason the two characters are
distinct: conflate them and `C' downloads what someone flagged to
delete while `x' deletes what they meant to fetch."
  (let ((got 'none))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-key "a.txt")
      (s3-manager-mark-delete)
      (s3-manager-test--goto-key "c.txt")
      (cl-letf (((symbol-function 's3-manager--download-one)
                 (lambda (entry) (setq got entry)))
                ((symbol-function 's3-manager--download-batch)
                 (lambda (_entries) (error "A flag is not a mark"))))
        (s3-manager-get))
      ;; The flagged row is untouched; the row under the cursor came down.
      (should (equal (s3-manager-entry-key got) "c.txt")))))

(ert-deftest s3-manager-test-copy-downloads-every-marked-object ()
  "`C' falls back to the download, and the download honours the marks."
  (let ((got nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-key "a.txt")
      (s3-manager-mark)
      (s3-manager-mark)
      ;; Point on a prefix, deliberately: marks win over the row under the
      ;; cursor, so this is the batch and not a recursive download.
      (s3-manager-test--goto-directory)
      (cl-letf (((symbol-function 's3-manager--download)
                 (lambda (entries) (setq got entries)))
                ((symbol-function 's3-manager-get-recursive)
                 (lambda () (setq got 'recursive))))
        (s3-manager-copy))
      (should (equal (mapcar #'s3-manager-entry-key got) '("a.txt" "b.txt"))))))

(ert-deftest s3-manager-test-download-batch-asks-once-for-a-directory ()
  "One prompt for three objects.  A probe per object is bounded; a prompt
per object is not, which is `s3-manager-dired-upload' reasoning in the
other direction."
  (let ((argv-file (make-temp-file "s3-get-argv"))
        (directory (make-temp-file "s3-get-dir" t))
        (dir-prompts 0)
        (file-prompts 0))
    (unwind-protect
        (progn
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")
            (s3-manager-mark)
            (s3-manager-mark)
            (s3-manager-mark)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) (cl-incf dir-prompts) directory))
                      ((symbol-function 'read-file-name)
                       (lambda (&rest _) (cl-incf file-prompts) directory))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p) (error "Asked to confirm: %s" p)))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get)
                (should (s3-manager-test--wait
                         (lambda ()
                           (>= (length (s3-manager-test--argv-records
                                        argv-file))
                               3)))))))
          (should (= 3 (length (s3-manager-test--argv-records argv-file))))
          (should (= 1 dir-prompts))
          ;; And no per-object filename prompt sneaked in behind it.
          (should (zerop file-prompts)))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-download-batch-names-what-it-would-overwrite ()
  "One question, naming the victims, and refusing it writes nothing.
`aws s3 cp' overwrites without asking, so this is the only chance."
  (let ((argv-file (make-temp-file "s3-get-argv"))
        (directory (make-temp-file "s3-get-dir" t))
        (asked nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "b.txt" directory)
            (insert "older\n"))
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")
            (s3-manager-mark)
            (s3-manager-mark)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) directory))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p) (setq asked p) nil))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (should-error (s3-manager-get) :type 'user-error))))
          (should (string-match-p "overwriting 1 (b.txt)" asked))
          (should (null (s3-manager-test--argv-records argv-file))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-download-batch-asks-nothing-when-nothing-exists ()
  "The overwrite question means \"this will overwrite\", not \"are you sure\".
The directory was just typed; asking again for a batch that replaces
nothing is a prompt nobody reads."
  (let ((argv-file (make-temp-file "s3-get-argv"))
        (directory (make-temp-file "s3-get-dir" t)))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-key "a.txt")
          (s3-manager-mark)
          (s3-manager-mark)
          (cl-letf (((symbol-function 'read-directory-name)
                     (lambda (&rest _) directory))
                    ((symbol-function 'y-or-n-p)
                     (lambda (p) (error "Asked to confirm: %s" p)))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (s3-manager-get)
              (should (s3-manager-test--wait
                       (lambda ()
                         (>= (length (s3-manager-test--argv-records argv-file))
                             2)))))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-download-batch-creates-the-directory-it-was-given ()
  "`aws s3 cp' would create it silently, so a mistyped path is asked about."
  (let* ((parent (make-temp-file "s3-get-dir" t))
         (missing (file-name-as-directory (expand-file-name "not-yet" parent)))
         (argv-file (make-temp-file "s3-get-argv")))
    (unwind-protect
        (progn
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")
            (s3-manager-mark)
            (s3-manager-mark)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) missing))
                      ((symbol-function 'y-or-n-p) (lambda (&rest _) nil))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (should-error (s3-manager-get) :type 'user-error))))
          ;; Refused: no directory, and nothing ran.
          (should-not (file-directory-p missing))
          (should (null (s3-manager-test--argv-records argv-file)))
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")
            (s3-manager-mark)
            (s3-manager-mark)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) missing))
                      ((symbol-function 'y-or-n-p) (lambda (&rest _) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get)
                (should (s3-manager-test--wait
                         (lambda ()
                           (>= (length (s3-manager-test--argv-records
                                        argv-file))
                               2)))))))
          (should (file-directory-p missing)))
      (delete-directory parent t)
      (delete-file argv-file))))

(ert-deftest s3-manager-test-download-batch-offers-on-the-total ()
  "Two objects each under the threshold, whose sum is over it, still offer.
What makes a transfer worth leaving Emacs for is how long it runs, and
duration adds up."
  (let ((argv-file (make-temp-file "s3-get-argv"))
        (directory (make-temp-file "s3-get-dir" t))
        (kill-ring nil))
    (unwind-protect
        (progn
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")   ; 10 bytes
            (s3-manager-mark)
            (s3-manager-mark)                     ; b.txt, 20 bytes
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) directory))
                      ((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--answering-offer ?c
                (s3-manager-test--with-fake-aws
                    (:stdout "" :argv-file argv-file)
                  (let ((s3-manager-large-transfer-size 25))
                    (should-not (s3-manager--large-transfer-p 10))
                    (should-not (s3-manager--large-transfer-p 20))
                    (s3-manager-get))
                  (should (string-match-p "Download 2 objects" offered))))))
          ;; Handed over, so nothing ran here -- and all of it was handed
          ;; over, not just the first command.
          (should (null (s3-manager-test--argv-records argv-file)))
          (should (= 2 (length (split-string (current-kill 0) "\n" t)))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-download-batch-counts-failures ()
  "A batch is not atomic, so the summary says how many did not land."
  (let ((directory (make-temp-file "s3-get-dir" t))
        (said nil))
    (unwind-protect
        (s3-manager-test--with-fresh-error-buffer
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")
            (s3-manager-mark)
            (s3-manager-mark)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) directory))
                      ((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message)
                       (lambda (fmt &rest args)
                         (push (apply #'format fmt args) said))))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :stderr "fatal error: boom" :exit 1)
                (s3-manager-get)
                (should (s3-manager-test--wait
                         (lambda ()
                           (seq-find (lambda (m)
                                       (string-match-p "downloaded" m))
                                     said))))))))
      (delete-directory directory t))
    ;; The second was attempted even though the first failed.
    (should (seq-find (lambda (m) (string-match-p "downloaded 0, 2 failed" m))
                      said))))

(ert-deftest s3-manager-test-marks-survive-a-download ()
  "The objects are still there afterwards, as they are after `dired-do-copy'."
  (let ((argv-file (make-temp-file "s3-get-argv"))
        (directory (make-temp-file "s3-get-dir" t)))
    (unwind-protect
        (s3-manager-test--in-many-buffer
          (s3-manager-test--goto-key "a.txt")
          (s3-manager-mark)
          (s3-manager-mark)
          (cl-letf (((symbol-function 'read-directory-name)
                     (lambda (&rest _) directory))
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
              (s3-manager-get)
              (should (s3-manager-test--wait
                       (lambda ()
                         (>= (length (s3-manager-test--argv-records argv-file))
                             2))))))
          (should (equal (mapcar #'s3-manager-entry-key
                                 (s3-manager--entries-marked
                                  s3-manager--mark-char))
                         '("a.txt" "b.txt"))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-get-still-renames-one-object ()
  "One object keeps the filename prompt, so it can be renamed on the way down.
The split is Dired's: a directory prompt for several, a filename for one."
  (let ((argv-file (make-temp-file "s3-get-argv"))
        (directory (make-temp-file "s3-get-dir" t))
        (file-prompts 0))
    (unwind-protect
        (progn
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "b.txt")
            (cl-letf (((symbol-function 'read-file-name)
                       (lambda (&rest _)
                         (cl-incf file-prompts)
                         (expand-file-name "renamed.txt" directory)))
                      ((symbol-function 'read-directory-name)
                       (lambda (&rest _)
                         (error "One object must not be asked for a directory")))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get)
                (should (s3-manager-test--wait
                         (lambda ()
                           (>= (length (s3-manager-test--argv-records
                                        argv-file))
                               1)))))))
          (should (= 1 file-prompts))
          (let ((record (car (s3-manager-test--argv-records argv-file))))
            (should (equal (s3-manager-test--record-uri record)
                           "s3://media/b.txt"))
            (should (member (expand-file-name "renamed.txt" directory)
                            record))))
      (delete-file argv-file)
      (delete-directory directory t))))


;;;; `C' copies every marked object

(defun s3-manager-test--cp-records (file)
  "Return the `s3 cp' invocations the double recorded in FILE."
  (seq-filter (lambda (r) (member "cp" r))
              (s3-manager-test--argv-records file)))

(defun s3-manager-test--cp-pair (record)
  "Return the (SOURCE . DESTINATION) URIs of `s3 cp' invocation RECORD."
  (let ((at (seq-position record "cp")))
    (cons (nth (+ 1 at) record) (nth (+ 2 at) record))))

(defmacro s3-manager-test--marking-two (&rest body)
  "Run BODY in a listing with a.txt and b.txt marked and point on c.txt."
  (declare (indent 0))
  `(s3-manager-test--in-many-buffer
     (s3-manager-test--goto-key "a.txt")
     (s3-manager-mark)
     (s3-manager-mark)
     ;; Point is left on the one row that is not marked: the marks decide.
     (s3-manager-test--goto-key "c.txt")
     ,@body))

(ert-deftest s3-manager-test-copy-into-copies-every-marked-object ()
  "Two marks, one confirmation, two server-side copies into the other prefix."
  (let ((argv-file (make-temp-file "s3-C-argv"))
        (asked nil))
    (unwind-protect
        (progn
          (s3-manager-test--marking-two
            (s3-manager-test--with-other-listing other "backup" "keep/"
                                                 "production"
              (cl-letf (((symbol-function 'yes-or-no-p)
                         (lambda (p) (push p asked) t))
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "" :argv-file argv-file
                     :head-exit 254 :head-stderr s3-manager-test--head-404)
                  (s3-manager-copy)
                  (should (s3-manager-test--wait
                           (lambda ()
                             (= 2 (length (s3-manager-test--cp-records
                                           argv-file))))))))))
          (let* ((records (s3-manager-test--argv-records argv-file))
                 (probes (seq-filter (lambda (r) (member "head-object" r))
                                     records))
                 (pairs (mapcar #'s3-manager-test--cp-pair
                                (s3-manager-test--cp-records argv-file))))
            ;; One probe per destination, and c.txt is in neither list.
            (should (= 2 (length probes)))
            (should (equal pairs
                           '(("s3://media/a.txt" . "s3://backup/keep/a.txt")
                             ("s3://media/b.txt" . "s3://backup/keep/b.txt"))))
            ;; One confirmation for the batch, not one per object.
            (should (= 1 (length asked)))
            (should (string-match-p "Copy 2 objects to s3://backup/keep/"
                                    (car asked)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-into-batch-refreshes-each-listing-once ()
  "N jobs into one prefix is one re-read of it, not N.
`s3-manager--after-copy' invalidates before it reloads, so per-job
refreshing would re-fetch the same listing once per object -- and each
reload would re-cache what the next invalidation was about to drop."
  (let ((argv-file (make-temp-file "s3-C-argv"))
        (refreshed nil))
    (unwind-protect
        (progn
          (s3-manager-test--marking-two
            (s3-manager-test--with-other-listing other "backup" "keep/"
                                                 "production"
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                        ((symbol-function 's3-manager--refresh-listing)
                         (lambda (_profile bucket prefix &rest _)
                           (push (cons bucket prefix) refreshed)))
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "" :argv-file argv-file
                     :head-exit 254 :head-stderr s3-manager-test--head-404)
                  (s3-manager-copy)
                  (should (s3-manager-test--wait (lambda () refreshed)))
                  ;; Let anything else that was going to fire, fire.
                  (s3-manager-test--wait #'ignore 0.3)))))
          ;; Two ancestor levels of one destination prefix, each once --
          ;; not once per job.
          (should (equal (sort (copy-sequence refreshed)
                               (lambda (a b) (string< (cdr a) (cdr b))))
                         '(("backup" . "") ("backup" . "keep/")))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-into-batch-refuses-a-guarded-destination ()
  "One destination the guard refuses stops the batch before anything runs.
Every job is built up front for exactly this: a listing copied into
itself must write nothing, not half of itself."
  (let ((argv-file (make-temp-file "s3-C-argv")))
    (unwind-protect
        (progn
          (s3-manager-test--marking-two
            ;; The same bucket and the same prefix: every destination is its
            ;; own source.
            (s3-manager-test--with-other-listing other "media" "" "production"
              (cl-letf (((symbol-function 'y-or-n-p)
                         (lambda (p) (error "Asked to confirm: %s" p)))
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "" :argv-file argv-file)
                  (should-error (s3-manager-copy) :type 'user-error)))))
          (should (null (s3-manager-test--argv-records argv-file))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-into-batch-names-what-it-would-overwrite ()
  "The one confirmation says which destinations already exist."
  (let ((asked nil))
    (s3-manager-test--marking-two
      (s3-manager-test--with-other-listing other "backup" "keep/" "production"
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (p) (setq asked p) nil))
                  ((symbol-function 'message) #'ignore))
          (s3-manager-test--with-fake-aws
              (:stdout ""
               :head-exit 0
               :head-stdout (json-serialize '((ContentLength . 10))))
            ;; The question arrives from a timer, after the two probes.
            (s3-manager-copy)
            (should (s3-manager-test--wait (lambda () asked)))))))
    (should (string-match-p "Copy 2 objects to s3://backup/keep/" asked))
    (should (string-match-p "overwriting 2" asked))))

(ert-deftest s3-manager-test-copy-into-batch-writes-nothing-when-refused ()
  "Answering no to the one question leaves both listings alone."
  (let ((argv-file (make-temp-file "s3-C-argv")))
    (unwind-protect
        (progn
          (s3-manager-test--marking-two
            (s3-manager-test--with-other-listing other "backup" "keep/"
                                                 "production"
              (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) nil))
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--with-fake-aws
                    (:stdout "" :argv-file argv-file
                     :head-exit 254 :head-stderr s3-manager-test--head-404)
                  (s3-manager-copy)
                  ;; The probes run; the copies must not.
                  (s3-manager-test--wait-for-argv argv-file 2)
                  (s3-manager-test--wait #'ignore 0.3)))))
          (should (null (s3-manager-test--cp-records argv-file))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-into-batch-offers-on-the-total ()
  "Two objects each under the threshold, whose sum is over it, still offer.
The bytes never cross this machine either way, so what the offer buys is
duration -- and duration adds up."
  (let ((argv-file (make-temp-file "s3-C-argv"))
        (kill-ring nil))
    (unwind-protect
        (progn
          (s3-manager-test--marking-two
            (s3-manager-test--with-other-listing other "backup" "keep/"
                                                 "production"
              (cl-letf (((symbol-function 'y-or-n-p)
                         (lambda (p) (error "Asked to confirm: %s" p)))
                        ((symbol-function 'display-buffer) #'ignore)
                        ((symbol-function 'message) #'ignore))
                (s3-manager-test--answering-offer ?c
                  (s3-manager-test--with-fake-aws
                      (:stdout "" :argv-file argv-file)
                    (let ((s3-manager-large-transfer-size 25))  ; 10 + 20
                      (s3-manager-copy))
                    (should (string-match-p "Copy 2 objects" offered)))))))
          ;; Handed over, so nothing ran -- not even the probes.
          (should (null (s3-manager-test--argv-records argv-file)))
          (let ((lines (split-string (current-kill 0) "\n" t)))
            (should (= 2 (length lines)))
            (should (string-match-p "s3://backup/keep/a.txt" (nth 0 lines)))
            (should (string-match-p "s3://backup/keep/b.txt" (nth 1 lines)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-into-batch-counts-failures ()
  "A batch is not atomic, so the summary says how many did not land."
  (let ((said nil))
    (s3-manager-test--with-fresh-error-buffer
      (s3-manager-test--marking-two
        (s3-manager-test--with-other-listing other "backup" "keep/" "production"
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 'display-buffer) #'ignore)
                    ((symbol-function 'message)
                     (lambda (fmt &rest args)
                       (push (apply #'format fmt args) said))))
            (s3-manager-test--with-fake-aws
                (:stdout "" :stderr "fatal error: boom" :exit 1
                 :head-exit 254 :head-stderr s3-manager-test--head-404)
              (s3-manager-copy)
              (should (s3-manager-test--wait
                       (lambda ()
                         (seq-find (lambda (m) (string-match-p "copied" m))
                                   said)))))))))
    ;; The second was attempted even though the first failed, and no
    ;; per-job part-way message drowned the summary.
    (should (seq-find (lambda (m) (string-match-p "copied 0, 2 failed" m))
                      said))
    (should-not (seq-find (lambda (m) (string-match-p "stopped part-way" m))
                          said))))

(ert-deftest s3-manager-test-marks-survive-a-copy ()
  "The sources are still there afterwards, as they are after `dired-do-copy'."
  (let ((argv-file (make-temp-file "s3-C-argv")))
    (unwind-protect
        (s3-manager-test--marking-two
          (s3-manager-test--with-other-listing other "backup" "keep/"
                                               "production"
            (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file
                   :head-exit 254 :head-stderr s3-manager-test--head-404)
                (s3-manager-copy)
                (should (s3-manager-test--wait
                         (lambda ()
                           (= 2 (length (s3-manager-test--cp-records
                                         argv-file)))))))))
          (should (equal (mapcar #'s3-manager-entry-key
                                 (s3-manager--entries-marked
                                  s3-manager--mark-char))
                         '("a.txt" "b.txt"))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-start-hands-the-finish-to-its-caller ()
  "With DONE, `s3-manager--copy-start' neither refreshes nor reports.
The batch owns both: a per-job refresh would re-fetch the same listing
once per object, and a per-job part-way message would be printed after
the next job announced itself and then overwritten."
  (let ((job (s3-manager-copy-job--create
              :profile "production"
              :source-bucket "media" :source-key "a.txt"
              :bucket "backup" :key "keep/a.txt"
              :size 10))
        (refreshed 0)
        (finished 'pending)
        (said nil))
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--profile "production" s3-manager--bucket "media")
      (cl-letf (((symbol-function 's3-manager--after-copy)
                 (lambda (_job) (cl-incf refreshed)))
                ((symbol-function 'display-buffer) #'ignore)
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) said))))
        (s3-manager-test--with-fresh-error-buffer
          (s3-manager-test--with-fake-aws
              (:stdout "" :stderr "fatal error: boom" :exit 1)
            (s3-manager-test--collect finished
              (s3-manager--copy-start
               job (lambda (ok) (setq finished ok))))))))
    ;; Called on the failure path too, and nothing else happened.
    (should (null finished))
    (should (zerop refreshed))
    (should-not (seq-find (lambda (m) (string-match-p "stopped part-way" m))
                          said))))


;;;; `c' and `r' take a destination prefix for a batch

(ert-deftest s3-manager-test-as-prefix ()
  "A batch destination names a place, so the slash is supplied.
One dropped slash is what `s3 mv' own guard walks past -- measured."
  (should (equal (s3-manager--as-prefix "archive") "archive/"))
  (should (equal (s3-manager--as-prefix "a/b") "a/b/"))
  ;; Already a prefix, and the bucket root, are left exactly as they are.
  (should (equal (s3-manager--as-prefix "archive/") "archive/"))
  (should (equal (s3-manager--as-prefix "") "")))

(ert-deftest s3-manager-test-copy-to-many-reads-a-prefix ()
  "Several marked objects go into a prefix, each keeping its own name."
  (let ((argv-file (make-temp-file "s3-c-argv"))
        (prompt nil)
        (asked nil))
    (unwind-protect
        (progn
          (s3-manager-test--marking-two
            (cl-letf (((symbol-function 'read-string)
                       (lambda (p &rest _) (setq prompt p) "s3://media/archive"))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (p) (push p asked) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file
                   :head-exit 254 :head-stderr s3-manager-test--head-404)
                (s3-manager-copy-to)
                (should (s3-manager-test--wait
                         (lambda ()
                           (= 2 (length (s3-manager-test--cp-records
                                         argv-file)))))))))
          ;; A prefix is asked for, not a key.
          (should (equal prompt "Copy 2 objects to prefix: "))
          (should (equal (mapcar #'s3-manager-test--cp-pair
                                 (s3-manager-test--cp-records argv-file))
                         '(("s3://media/a.txt" . "s3://media/archive/a.txt")
                           ("s3://media/b.txt" . "s3://media/archive/b.txt"))))
          ;; The typed prefix had no trailing slash; nothing was flattened
          ;; onto "archivea.txt".
          (should (= 1 (length asked)))
          (should (string-match-p "Copy 2 objects to s3://media/archive/"
                                  (car asked))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-to-one-still-reads-a-key ()
  "With nothing marked, `c' still offers the object's own key for editing.
That is what makes a rename possible, and it is the whole difference
between one and several."
  (let ((prompt nil) (initial nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-key "b.txt")
      (cl-letf (((symbol-function 'read-string)
                 (lambda (p i &rest _)
                   (setq prompt p initial i)
                   (user-error "stop here")))
                ((symbol-function 'message) #'ignore))
        (should-error (s3-manager-copy-to) :type 'user-error)))
    (should (equal prompt "Copy b.txt to: "))
    (should (equal initial "s3://media/b.txt"))))

(ert-deftest s3-manager-test-rename-many-moves-into-a-prefix ()
  "`r' over a batch can only move: renaming is one key becoming another."
  (let ((argv-file (make-temp-file "s3-r-argv"))
        (prompt nil))
    (unwind-protect
        (progn
          (s3-manager-test--marking-two
            (cl-letf (((symbol-function 'read-string)
                       (lambda (p &rest _) (setq prompt p) "s3://media/moved/"))
                      ((symbol-function 'yes-or-no-p) (lambda (_) t))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws
                  (:stdout "" :argv-file argv-file
                   :head-exit 254 :head-stderr s3-manager-test--head-404)
                (s3-manager-rename)
                (should (s3-manager-test--wait
                         (lambda ()
                           (= 2 (length
                                 (seq-filter (lambda (r) (member "mv" r))
                                             (s3-manager-test--argv-records
                                              argv-file))))))))))
          (let ((moves (seq-filter (lambda (r) (member "mv" r))
                                   (s3-manager-test--argv-records argv-file))))
            (should (equal prompt "Move 2 objects to prefix: "))
            (should (equal (mapcar (lambda (r)
                                     (let ((at (seq-position r "mv")))
                                       (cons (nth (+ 1 at) r)
                                             (nth (+ 2 at) r))))
                                   moves)
                           '(("s3://media/a.txt" . "s3://media/moved/a.txt")
                             ("s3://media/b.txt" . "s3://media/moved/b.txt"))))
            ;; Nothing in a batch is ever recursive: a prefix cannot be marked.
            (dolist (move moves)
              (should-not (member "--recursive" move)))
            ;; And no `cp' sneaked in beside the moves.
            (should (null (s3-manager-test--cp-records argv-file)))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-a-batch-move-forgets-its-marks ()
  "The sources are gone, so their marks must not outlive them.
A mark keyed by a name that later belongs to something else would
quietly enlarge the next batch, or be acted on by `x'."
  (let ((argv-file (make-temp-file "s3-r-argv")))
    (unwind-protect
        (s3-manager-test--marking-two
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _) "s3://media/moved/"))
                    ((symbol-function 'yes-or-no-p) (lambda (_) t))
                    ((symbol-function 's3-manager--refresh-listing) #'ignore)
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws
                (:stdout "" :argv-file argv-file
                 :head-exit 254 :head-stderr s3-manager-test--head-404)
              (s3-manager-rename)
              (should (s3-manager-test--wait
                       (lambda () (zerop (hash-table-count
                                          s3-manager--marks)))))))
          (should (zerop (hash-table-count s3-manager--marks))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-copy-to-many-refuses-its-own-prefix ()
  "Answering with this listing's own prefix writes nothing at all.
Every job is built before any runs, so the guard covers the batch rather
than stopping it half-way through."
  (let ((argv-file (make-temp-file "s3-c-argv")))
    (unwind-protect
        (progn
          (s3-manager-test--marking-two
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "s3://media/"))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p) (error "Asked to confirm: %s" p)))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (should-error (s3-manager-copy-to) :type 'user-error))))
          (should (null (s3-manager-test--argv-records argv-file))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-batch-move-asks-a-typed-question ()
  "Moving two marked objects is confirmed by a typed answer, never a single key."
  (let ((argv-file (make-temp-file "s3-r-argv"))
        (typed nil)
        (quick nil))
    (unwind-protect
        (s3-manager-test--marking-two
          (cl-letf (((symbol-function 'read-string)
                     (lambda (&rest _) "s3://media/moved/"))
                    ((symbol-function 'y-or-n-p) (lambda (p) (push p quick) t))
                    ((symbol-function 'yes-or-no-p) (lambda (p) (setq typed p) t))
                    ((symbol-function 's3-manager--refresh-listing) #'ignore)
                    ((symbol-function 'message) #'ignore))
            (s3-manager-test--with-fake-aws
                (:stdout "" :argv-file argv-file
                 :head-exit 254 :head-stderr s3-manager-test--head-404)
              (s3-manager-rename)
              (should (s3-manager-test--wait
                       (lambda ()
                         (= 2 (length (seq-filter
                                       (lambda (r) (member "mv" r))
                                       (s3-manager-test--argv-records
                                        argv-file)))))))))
          (should (string-match-p "Move 2 objects to s3://media/moved/" typed))
          (should-not quick))
      (delete-file argv-file))))


(ert-deftest s3-manager-test-a-batch-move-says-it-moved ()
  "A batch of moves reported as \"copied\" would say the sources survived."
  (let ((said nil))
    (s3-manager-test--marking-two
      (cl-letf (((symbol-function 'read-string)
                 (lambda (&rest _) "s3://media/moved/"))
                ((symbol-function 'yes-or-no-p) (lambda (_) t))
                ((symbol-function 's3-manager--refresh-listing) #'ignore)
                ((symbol-function 'message)
                 (lambda (fmt &rest args)
                   (push (apply #'format fmt args) said))))
        (s3-manager-test--with-fake-aws
            (:stdout "" :head-exit 254 :head-stderr s3-manager-test--head-404)
          (s3-manager-rename)
          (should (s3-manager-test--wait
                   (lambda ()
                     (seq-find (lambda (m) (string-match-p "objects" m))
                               said)))))))
    (should (seq-find (lambda (m) (equal m "S3: moved 2 objects")) said))
    (should-not (seq-find (lambda (m) (string-match-p "copied" m)) said))))


;;;; The header line names the marks

(defun s3-manager-test--header ()
  "Return this buffer's header line as one string.
The path is `s3-manager--header-path' at 1000 columns, so a test reads every
part of the header.  Not `format-mode-line': in batch no window shows this
buffer."
  (concat (car header-line-format) (s3-manager--header-path 1000)))

(ert-deftest s3-manager-test-header-names-the-marks ()
  "A mark is input to a command and can be scrolled off screen."
  (s3-manager-test--in-many-buffer
    (should-not (string-match-p "marked" (s3-manager-test--header)))
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-mark)
    (should (string-match-p "1 marked" (s3-manager-test--header)))
    (s3-manager-mark)                   ; b.txt
    (should (string-match-p "2 marked" (s3-manager-test--header)))
    ;; The two kinds are counted apart: `x' acts on one of these numbers
    ;; and on no part of the other.
    (s3-manager-test--goto-key "c.txt")
    (s3-manager-mark-delete)
    (should (string-match-p "2 marked, 1 flagged" (s3-manager-test--header)))
    ;; And the listing's own count is still there.
    (should (string-match-p "4 entries" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-header-shows-flags-alone ()
  "Flagging without marking says so, rather than saying \"0 marked\"."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-mark-delete)
    (should (string-match-p "1 flagged" (s3-manager-test--header)))
    (should-not (string-match-p "marked" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-header-follows-unmarking ()
  "The count has to come down as well as up, and `U' clears it."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-mark)
    (s3-manager-mark)
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-unmark)
    (should (string-match-p "1 marked" (s3-manager-test--header)))
    (cl-letf (((symbol-function 'message) #'ignore))
      (s3-manager-unmark-all))
    (should-not (string-match-p "marked" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-header-counts-only-what-is-listed ()
  "A mark whose object has gone from the listing is not one a command
would act on, so it is not one the header counts."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-mark)
    (puthash "gone.txt" s3-manager--mark-char s3-manager--marks)
    (s3-manager--update-header-line)
    (should (string-match-p "1 marked" (s3-manager-test--header)))
    (should-not (string-match-p "2 marked" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-header-follows-a-mark-dropped-by-a-move ()
  "A moved object's mark goes without the user touching a key.
`s3-manager--forget-mark' drops it from whichever buffer is showing that
listing, so the count in that buffer has to follow."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-mark)
    (s3-manager-mark)
    (should (string-match-p "2 marked" (s3-manager-test--header)))
    (s3-manager--forget-marks "production" "media" "" '("a.txt"))
    (should (string-match-p "1 marked" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-header-hides-the-count-while-loading ()
  "During a fetch the entries are stale, so counting them would be too."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-mark)
    (s3-manager--set-status 'loading)
    (should-not (string-match-p "marked" (s3-manager-test--header)))
    (s3-manager--set-status 'error)
    (should-not (string-match-p "marked" (s3-manager-test--header)))
    (s3-manager--set-status nil)
    (should (string-match-p "1 marked" (s3-manager-test--header)))))

(ert-deftest s3-manager-test-header-survives-a-repaint ()
  "The count is rebuilt from the marks, not carried in the string."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-key "b.txt")
    (s3-manager-mark)
    (s3-manager--print-list)
    (s3-manager--update-header-line)
    (should (string-match-p "1 marked" (s3-manager-test--header)))))


(ert-deftest s3-manager-test-header-path-keeps-a-fitting-path ()
  "A path that fits its width is shown whole."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media" s3-manager--prefix "photos/")
    (should (equal (s3-manager--header-path 40) "s3://media/photos/"))))

(ert-deftest s3-manager-test-header-path-cuts-from-the-left ()
  "A path too long for its width loses its left end, behind an ellipsis.
Widths are in columns, so a wide character counts for two."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media" s3-manager--prefix "日本語/2026/report/")
    (dolist (width '(12 20 25))
      (let ((path (s3-manager--header-path width)))
        (should (string-prefix-p "…" path))
        (should (string-suffix-p "report/" path))
        (should (<= (string-width path) width))))
    (setq s3-manager--prefix "日本語/日本語/日本語/")
    (should (equal (s3-manager--header-path 9) "…/日本語/"))))

(ert-deftest s3-manager-test-header-path-doubles-a-percent-at-the-cut ()
  "A % that survives the cut is doubled, and the cut never splits a %%."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media" s3-manager--prefix "50%-off/")
    (let ((path (s3-manager--header-path 7)))
      (should (equal path "…%%-off/"))
      (should-not (string-match-p "[^%]%[^%]" path))
      (should (<= (string-width (replace-regexp-in-string "%%" "%" path)) 7)))))

(ert-deftest s3-manager-test-header-path-tolerates-tiny-widths ()
  "Widths of 0 and 1 must not signal; one column leaves just the ellipsis."
  (with-temp-buffer
    (s3-manager-mode)
    (setq s3-manager--bucket "media" s3-manager--prefix "a/long/path/")
    (should (stringp (s3-manager--header-path 0)))
    (should (equal (s3-manager--header-path 1) "…"))))

(ert-deftest s3-manager-test-header-path-names-the-bucket-list ()
  (with-temp-buffer
    (s3-manager-mode)
    (should (equal (s3-manager--header-path 40) "buckets"))))

(ert-deftest s3-manager-test-header-lead-holds-profile-count-and-marks ()
  "The first part of the header holds the profile, count and marks, not the path."
  (s3-manager-test--in-many-buffer
    (s3-manager-test--goto-key "a.txt")
    (s3-manager-mark)
    (s3-manager--update-header-line)
    (let ((lead (car header-line-format)))
      (should (string-match-p "production" lead))
      (should (string-match-p "4 entries" lead))
      (should (string-match-p "1 marked" lead))
      (should-not (string-match-p "s3://" lead))
      (should (string-match-p "s3://media/" (s3-manager-test--header))))))

(ert-deftest s3-manager-test-header-lead-ignores-a-long-prefix ()
  "A very long prefix changes only the path, so the first part stays the same."
  (s3-manager-test--in-many-buffer
    (s3-manager--update-header-line)
    (let ((short (car header-line-format)))
      (setq s3-manager--prefix (concat (make-string 300 ?x) "/"))
      (s3-manager--update-header-line)
      (should (equal (car header-line-format) short))
      (should (string-prefix-p "…" (s3-manager--header-path 40)))
      (should (string-suffix-p "/" (s3-manager--header-path 40))))))

(ert-deftest s3-manager-test-header-counts-name-the-loaded-rows-and-key ()
  "A cut listing says how many rows it has and the key for more.
A whole listing says how many entries it has, and offers no more."
  (s3-manager-test--in-listing "list-objects-truncated.json"
    (let ((key (key-description
                (where-is-internal 's3-manager-load-more s3-manager-mode-map t))))
      (should (string-match-p
               (regexp-quote (format "first %d by name, %s for more"
                                     (length tabulated-list-entries) key))
               (s3-manager-test--header)))))
  (s3-manager-test--in-listing "list-objects-root.json"
    (should (string-match-p (format "%d entries" (length tabulated-list-entries))
                            (s3-manager-test--header)))
    (should-not (string-match-p "for more" (s3-manager-test--header)))))

;;;; The menu, the docstring and eldoc

(defun s3-manager-test--menu-items (menu)
  "Return the menu-item bindings in MENU, those of its submenus included."
  (let (items)
    (dolist (entry (cdr menu))
      (when (and (consp entry) (eq (cadr entry) 'menu-item))
        (push (cdr entry) items)
        (let ((command (nth 3 entry)))
          (when (keymapp command)
            (setq items (append (s3-manager-test--menu-items command) items))))))
    items))

(ert-deftest s3-manager-test-menu-entries-run-commands ()
  "Every entry in the S3 menu runs a command, submenus included."
  (let ((commands (seq-remove
                   #'keymapp
                   (delq nil (mapcar (lambda (item) (nth 2 item))
                                     (s3-manager-test--menu-items
                                      s3-manager-mode-menu))))))
    (should (> (length commands) 20))
    (dolist (command commands)
      (should (commandp command)))))

(ert-deftest s3-manager-test-menu-cancel-is-enabled-only-while-operating ()
  (let* ((item (seq-find (lambda (item) (equal (nth 1 item) "Cancel Operations"))
                         (s3-manager-test--menu-items s3-manager-mode-menu)))
         (enable (plist-get (nthcdr 3 item) :enable)))
    (should item)
    (with-temp-buffer
      (s3-manager-mode)
      (setq s3-manager--operations nil)
      (should-not (eval enable t))
      (setq s3-manager--operations (list 'running))
      (should (eval enable t)))))

(ert-deftest s3-manager-test-mode-docstring-names-every-keyless-command ()
  "A command with no key must be named in the mode docstring to be found."
  (let ((doc (documentation 's3-manager-mode t))
        (entry-points '("s3-manager" "s3-manager-mode"
                        "s3-manager-switch-profile" "s3-manager-dired-do-copy"))
        (keyless nil))
    (mapatoms
     (lambda (symbol)
       (let ((name (symbol-name symbol)))
         (when (and (string-prefix-p "s3-manager-" name)
                    (not (string-prefix-p "s3-manager--" name))
                    (commandp symbol)
                    ;; `easy-menu-define' makes the menu itself a command.
                    (not (eq symbol 's3-manager-mode-menu))
                    (not (member name entry-points))
                    (not (where-is-internal symbol s3-manager-mode-map)))
           (push name keyless)))))
    (should keyless)
    (dolist (name keyless)
      (should (string-match-p (regexp-quote (format "`%s'" name)) doc)))))

(defun s3-manager-test--listing-with-row (key)
  "Return a listing buffer holding one object row for KEY, not shown anywhere."
  (let ((buffer (generate-new-buffer " *s3-eldoc*")))
    (with-current-buffer buffer
      (s3-manager-mode)
      (setq s3-manager--profile "production"
            s3-manager--bucket "media"
            s3-manager--prefix "")
      (setq tabulated-list-format s3-manager--object-list-format)
      (tabulated-list-init-header)
      (setq tabulated-list-entries
            (mapcar #'s3-manager--entry-row
                    (list (s3-manager-entry--create
                           :type 'object :key key :display-name key :size 1
                           :last-modified "2026-09-01T00:00:00+00:00"))))
      (tabulated-list-print))
    buffer))

(ert-deftest s3-manager-test-eldoc-gives-the-full-uri-of-a-cut-off-row ()
  "A row wider than its window is cut off, so eldoc gives its whole URI."
  (let* ((key (concat (make-string 120 ?d) ".txt"))
         (buffer (s3-manager-test--listing-with-row key)))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (should (memq #'s3-manager--eldoc-uri eldoc-documentation-functions))
            (goto-char (point-min))
            (forward-line 1)
            (should (equal (s3-manager--eldoc-uri) (concat "s3://media/" key)))))
      (kill-buffer buffer))))

(ert-deftest s3-manager-test-eldoc-is-silent-where-nothing-is-cut-off ()
  "Eldoc says nothing for a row that fits, for the title line, or unshown."
  (let* ((short (s3-manager-test--listing-with-row "a.txt"))
         (hidden (s3-manager-test--listing-with-row (make-string 120 ?d))))
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) short)
          (with-current-buffer short
            (goto-char (point-min))
            (should-not (s3-manager--eldoc-uri))
            (forward-line 1)
            (should-not (s3-manager--eldoc-uri)))
          (with-current-buffer hidden
            (goto-char (point-min))
            (forward-line 1)
            (should-not (s3-manager--eldoc-uri))))
      (mapc #'kill-buffer (list short hidden)))))


;;;; A local destination cannot escape the directory it was given

(defmacro s3-manager-test--in-hostile-buffer (&rest body)
  "Run BODY in a listing holding keys that are legal in S3 and hostile locally."
  (declare (indent 0))
  `(with-temp-buffer
     (s3-manager-mode)
     (setq s3-manager--profile "production"
           s3-manager--bucket "media"
           s3-manager--prefix "backups/")
     (setq tabulated-list-format s3-manager--object-list-format)
     (tabulated-list-init-header)
     (let ((s3-manager--cache (make-hash-table :test #'equal)))
       (s3-manager-test--render
        '((Contents . [((Key . "backups/ok.txt") (Size . 10)
                        (LastModified . "2026-09-01T00:00:00+00:00"))
                       ((Key . "backups/~root") (Size . 10)
                        (LastModified . "2026-09-01T00:00:00+00:00"))
                       ((Key . "backups/..") (Size . 10)
                        (LastModified . "2026-09-01T00:00:00+00:00"))])
          (Prefix . "backups/"))))
     ,@body))

(defun s3-manager-test--mark-every-object ()
  "Mark every object row in the current listing."
  (dolist (entry (copy-sequence s3-manager--entries))
    (when (eq (s3-manager-entry-type entry) 'object)
      (s3-manager--goto-entry entry)
      (s3-manager-mark))))

(ert-deftest s3-manager-test-safe-leaf-p ()
  "`expand-file-name' resolves \"..\" and a leading tilde against something
other than the directory it is handed, so neither is a leaf."
  (should (s3-manager--safe-leaf-p "ok.txt"))
  (should (s3-manager--safe-leaf-p "has space.txt"))
  ;; A tilde that is not leading expands to nothing.
  (should (s3-manager--safe-leaf-p "backup~"))
  (should-not (s3-manager--safe-leaf-p ".."))
  (should-not (s3-manager--safe-leaf-p "."))
  (should-not (s3-manager--safe-leaf-p ""))
  (should-not (s3-manager--safe-leaf-p "~"))
  (should-not (s3-manager--safe-leaf-p "~root"))
  (should-not (s3-manager--safe-leaf-p "a/b"))
  ;; And the measured consequence the predicate exists for.
  (should (equal (expand-file-name "~root" "/tmp/dl") "/root"))
  (should (equal (expand-file-name ".." "/tmp/dl") "/tmp")))

(ert-deftest s3-manager-test-download-batch-refuses-an-escaping-name ()
  "A batch names no destination out loud, so an escaping leaf must not run.
Measured: \"backups/~root\" expands to /root and \"backups/..\" to the
parent of whatever directory was chosen."
  (let ((argv-file (make-temp-file "s3-esc-argv"))
        (asked nil))
    (unwind-protect
        (progn
          (s3-manager-test--in-hostile-buffer
            (s3-manager-test--mark-every-object)
            (should (= 3 (length (s3-manager--entries-marked
                                  s3-manager--mark-char))))
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) (setq asked t) "/tmp/"))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (should-error (s3-manager-get) :type 'user-error))))
          ;; Refused before the directory was even asked for, and nothing ran.
          (should-not asked)
          (should (null (s3-manager-test--argv-records argv-file))))
      (delete-file argv-file))))

(ert-deftest s3-manager-test-download-batch-allows-safe-names ()
  "The guard must refuse the hostile keys and nothing else."
  (let ((argv-file (make-temp-file "s3-esc-argv"))
        (directory (make-temp-file "s3-esc-dir" t)))
    (unwind-protect
        (progn
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")
            (s3-manager-mark)
            (s3-manager-mark)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) directory))
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get)
                (should (s3-manager-test--wait
                         (lambda ()
                           (= 2 (length (s3-manager-test--argv-records
                                         argv-file)))))))))
          (dolist (record (s3-manager-test--argv-records argv-file))
            (should (seq-find (lambda (a)
                                (string-prefix-p
                                 (file-name-as-directory directory) a))
                              record))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-download-one-offers-a-safe-default-name ()
  "The single path shows the path, but its editable default must still be
a name that cannot escape: offering \"~root\" meant one RET wrote /root."
  (let ((offered 'none))
    (s3-manager-test--in-hostile-buffer
      (s3-manager--goto-entry
       (car (seq-filter (lambda (e)
                          (equal (s3-manager-entry-display-name e) "~root"))
                        s3-manager--entries)))
      (cl-letf (((symbol-function 'read-file-name)
                 (lambda (prompt _dir _mm _mustmatch initial)
                   (setq offered (cons prompt initial))
                   (user-error "stop here")))
                ((symbol-function 'message) #'ignore))
        (should-error (s3-manager-get) :type 'user-error)))
    ;; The prompt still names the object; only the default is made safe.
    (should (equal (car offered) "Download ~root to: "))
    (should (equal (cdr offered) "s3-object"))))

(ert-deftest s3-manager-test-view-name-guard-is-the-shared-one ()
  "The download paths and `s3-manager-view' face the same keys, so they
must not have two answers.  This is what regressed: the guard existed
here and the batch download went a release without it."
  (should (equal (s3-manager--safe-leaf "..") "s3-object"))
  (should (equal (s3-manager--safe-leaf "~root") "s3-object"))
  (should (equal (s3-manager--safe-leaf "ok.txt") "ok.txt"))
  ;; A directory-marker object carries a trailing slash into its leaf.
  (should (equal (s3-manager--leaf-of "sub/") "sub")))

(ert-deftest s3-manager-test-download-batch-refuses-a-remote-directory ()
  "`aws' cannot write to a TRAMP path, and `file-directory-p' on one opens
a connection -- so the check has to come before any predicate touches it."
  (let ((touched nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-key "a.txt")
      (s3-manager-mark)
      (s3-manager-mark)
      (cl-letf (((symbol-function 'read-directory-name)
                 (lambda (&rest _) "/ssh:host:/srv/incoming/"))
                ((symbol-function 'file-directory-p)
                 (lambda (d) (push d touched) t))
                ;; Only a *remote* creation is the failure being watched for:
                ;; `file-remote-p' autoloads TRAMP, which creates its own
                ;; persistency directory on the way in.  A blanket stub here
                ;; caught that instead, and reported the guard as broken when
                ;; it was working.
                ((symbol-function 'make-directory)
                 (lambda (d &rest _)
                   (when (file-remote-p d)
                     (error "Created a remote directory"))))
                ((symbol-function 'message) #'ignore))
        (should-error (s3-manager-get) :type 'user-error)))
    ;; Refused, and the remote path was never handed to a predicate that
    ;; would have opened a connection to answer.
    (should-not (seq-find #'file-remote-p touched))))

(ert-deftest s3-manager-test-get-recursive-refuses-a-remote-directory ()
  "The same guard, on the path that had gone without it since 0.1.0."
  (let ((touched nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-directory)
      (cl-letf (((symbol-function 'read-directory-name)
                 (lambda (&rest _) "/ssh:host:/srv/incoming/"))
                ((symbol-function 'file-directory-p)
                 (lambda (d) (push d touched) t))
                ;; Only a *remote* creation is the failure being watched for:
                ;; `file-remote-p' autoloads TRAMP, which creates its own
                ;; persistency directory on the way in.  A blanket stub here
                ;; caught that instead, and reported the guard as broken when
                ;; it was working.
                ((symbol-function 'make-directory)
                 (lambda (d &rest _)
                   (when (file-remote-p d)
                     (error "Created a remote directory"))))
                ((symbol-function 'message) #'ignore))
        (should-error (s3-manager-get-recursive) :type 'user-error)))
    (should-not (seq-find #'file-remote-p touched))))

(ert-deftest s3-manager-test-download-batch-refuses-colliding-names ()
  "On a case-insensitive filesystem two distinct keys are one local file.
Two transfers at one file, with nothing to say which won -- the
collision `s3-manager-dired-upload' refuses in the other direction."
  (let ((argv-file (make-temp-file "s3-case-argv"))
        (directory (make-temp-file "s3-case-dir" t)))
    (unwind-protect
        (with-temp-buffer
          (s3-manager-mode)
          (setq s3-manager--profile "production" s3-manager--bucket "media"
                s3-manager--prefix "")
          (setq tabulated-list-format s3-manager--object-list-format)
          (tabulated-list-init-header)
          (let ((s3-manager--cache (make-hash-table :test #'equal)))
            (s3-manager-test--render
             '((Contents . [((Key . "A.txt") (Size . 10)
                             (LastModified . "2026-09-01T00:00:00+00:00"))
                            ((Key . "a.txt") (Size . 10)
                             (LastModified . "2026-09-01T00:00:00+00:00"))])
               (Prefix . ""))))
          (s3-manager-test--mark-every-object)
          (cl-letf (((symbol-function 'read-directory-name)
                     (lambda (&rest _) directory))
                    ((symbol-function 'message) #'ignore))
            ;; Case-insensitive: refused, and nothing runs.
            (cl-letf (((symbol-function 'file-name-case-insensitive-p)
                       (lambda (_) t)))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (should-error (s3-manager-get) :type 'user-error)))
            (should (null (s3-manager-test--argv-records argv-file)))
            ;; Case-sensitive: two distinct files, so both run.
            (cl-letf (((symbol-function 'file-name-case-insensitive-p)
                       (lambda (_) nil)))
              (s3-manager-test--with-fake-aws (:stdout "" :argv-file argv-file)
                (s3-manager-get)
                (should (s3-manager-test--wait
                         (lambda ()
                           (= 2 (length (s3-manager-test--argv-records
                                         argv-file))))))))))
      (delete-file argv-file)
      (delete-directory directory t))))

(ert-deftest s3-manager-test-download-batch-creates-nothing-when-handed-over ()
  "Answering `c' at the offer must not leave a directory behind for a
transfer that never ran."
  (let* ((parent (make-temp-file "s3-defer-dir" t))
         (missing (file-name-as-directory (expand-file-name "not-yet" parent)))
         (argv-file (make-temp-file "s3-defer-argv"))
         (kill-ring nil))
    (unwind-protect
        (progn
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-key "a.txt")
            (s3-manager-mark)
            (s3-manager-mark)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) missing))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p) (error "Asked to create: %s" p)))
                      ((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--answering-offer ?c
                (s3-manager-test--with-fake-aws
                    (:stdout "" :argv-file argv-file)
                  (let ((s3-manager-large-transfer-size 25))
                    (s3-manager-get))
                  (should offered)))))
          (should-not (file-directory-p missing))
          (should (null (s3-manager-test--argv-records argv-file))))
      (delete-directory parent t)
      (delete-file argv-file))))

(ert-deftest s3-manager-test-get-recursive-creates-nothing-when-handed-over ()
  "The same deferral on the recursive path, which always offers."
  (let* ((parent (make-temp-file "s3-defer-dir" t))
         (missing (file-name-as-directory (expand-file-name "not-yet" parent)))
         (argv-file (make-temp-file "s3-defer-argv"))
         (kill-ring nil))
    (unwind-protect
        (progn
          (s3-manager-test--in-many-buffer
            (s3-manager-test--goto-directory)
            (cl-letf (((symbol-function 'read-directory-name)
                       (lambda (&rest _) missing))
                      ((symbol-function 'y-or-n-p)
                       (lambda (p) (error "Asked to create: %s" p)))
                      ((symbol-function 'display-buffer) #'ignore)
                      ((symbol-function 'message) #'ignore))
              (s3-manager-test--answering-offer ?c
                (s3-manager-test--with-fake-aws
                    (:stdout "" :argv-file argv-file)
                  ;; A recursive download offers regardless of size.
                  (let ((s3-manager-large-transfer-size 100))
                    (s3-manager-get-recursive))
                  (should offered)))))
          (should-not (file-directory-p missing))
          (should (null (s3-manager-test--argv-records argv-file))))
      (delete-directory parent t)
      (delete-file argv-file))))

(ert-deftest s3-manager-test-download-batch-writes-a-marker-as-a-file ()
  "A zero-byte directory-marker object is an object with a slash in its
display name.  It has to become a plain file inside the chosen
directory, not a directory path handed to `aws s3 cp'."
  (let ((directory (make-temp-file "s3-marker-dir" t)))
    (unwind-protect
        (with-temp-buffer
          (s3-manager-mode)
          (setq s3-manager--profile "production" s3-manager--bucket "media"
                s3-manager--prefix "photos/")
          (setq tabulated-list-format s3-manager--object-list-format)
          (tabulated-list-init-header)
          (let ((s3-manager--cache (make-hash-table :test #'equal)))
            (s3-manager-test--render
             '((Contents . [((Key . "photos/ok.txt") (Size . 10)
                             (LastModified . "2026-09-01T00:00:00+00:00"))
                            ((Key . "photos/marker/") (Size . 0)
                             (LastModified . "2026-09-01T00:00:00+00:00"))])
               (Prefix . "photos/"))))
          (should (equal (mapcar #'s3-manager-entry-display-name
                                 s3-manager--entries)
                         '("ok.txt" "marker/")))
          ;; The guard accepts it -- the leaf is "marker", which escapes
          ;; nothing -- so the job builder is what must not pass the slash on.
          (s3-manager--check-download-leaves s3-manager--entries)
          (let ((destinations
                 (mapcar #'car (s3-manager--download-jobs
                                s3-manager--entries
                                (file-name-as-directory directory)))))
            (should (equal destinations
                           (list (expand-file-name "ok.txt" directory)
                                 (expand-file-name "marker" directory))))
            (dolist (d destinations)
              (should-not (string-suffix-p "/" d)))))
      (delete-directory directory t))))

(ert-deftest s3-manager-test-marking-says-what-to-do-next ()
  "A mark answers nothing on its own: the operation is named afterwards,
so the keys that name one have to be said out loud."
  (let ((said nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-key "a.txt")
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
        (s3-manager-mark)
        (s3-manager-mark))                ; b.txt
      (should (equal (car said)
                     (concat "S3: 2 marked -- C to the other window,"
                             " c copy, r move, u unmarks")))
      ;; The count is the marks, not the keystrokes.
      (should (equal (nth 1 said)
                     (concat "S3: 1 marked -- C to the other window,"
                             " c copy, r move, u unmarks"))))))

(ert-deftest s3-manager-test-flagging-says-what-to-do-next ()
  "`d' has the same gap as `m', and a different answer: `x', never `C'."
  (let ((said nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-key "a.txt")
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
        (s3-manager-mark-delete))
      (should (equal (car said) "S3: 1 flagged -- x deletes, u unmarks"))
      ;; The two hints must not name each other's keys.
      (should-not (string-match-p "C\\|copy\\|move" (car said))))))

(ert-deftest s3-manager-test-the-hint-names-the-user-s-own-keys ()
  "Written with `substitute-command-keys', so a rebinding is reflected.
Under Evil a global prefix can force a rebinding of `m' whether the user
wanted one or not, and a hint naming keys that do nothing is worse than
no hint."
  (s3-manager-test--in-many-buffer
    (let ((map (copy-keymap s3-manager-mode-map)))
      (keymap-set map "K" #'s3-manager-copy)
      (keymap-set map "C" nil)
      (let ((s3-manager-mode-map map))
        (use-local-map map)
        (should (string-match-p
                 "K to the other window"
                 (s3-manager--mark-hint s3-manager--mark-char 1)))))))

(ert-deftest s3-manager-test-the-hint-counts-its-own-kind ()
  "With both kinds present, each hint counts only its own.
The header line makes the same distinction for the same reason: `x' acts
on one of these numbers and on no part of the other."
  (let ((said nil))
    (s3-manager-test--in-many-buffer
      (s3-manager-test--goto-key "a.txt")
      (s3-manager-mark)                       ; a.txt carries `*'
      (s3-manager-test--goto-key "c.txt")
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
        (s3-manager-mark-delete))             ; c.txt carries `D'
      (should (equal (car said) "S3: 1 flagged -- x deletes, u unmarks"))
      ;; Two marks exist in the table; only one of them is a flag.
      (should (= 2 (hash-table-count s3-manager--marks)))
      (setq said nil)
      (s3-manager-test--goto-key "b.txt")
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (push (apply #'format fmt args) said))))
        (s3-manager-mark))
      (should (string-prefix-p "S3: 2 marked" (car said)))
      (should (= 3 (hash-table-count s3-manager--marks))))))

(defconst s3-manager-test--feature-files
  '("s3-manager-operation.el" "s3-manager-transfer.el" "s3-manager-view.el"
    "s3-manager-delete.el" "s3-manager-copy.el" "s3-manager-folder.el")
  "Feature files that must each load on its own, in a fresh Emacs.")

(defun s3-manager-test--load-alone (file form)
  "Load FILE in a fresh batch Emacs, then evaluate FORM there.
Return the exit status and the standard output."
  (let* ((repo (expand-file-name ".." s3-manager-test--dir))
         (tmpdir (make-temp-file "s3-layer" t))
         (process-environment
          (cons (format "TMPDIR=%s" tmpdir) process-environment)))
    (unwind-protect
        (with-temp-buffer
          (let ((status (call-process (expand-file-name invocation-name
                                                        invocation-directory)
                                      nil t nil
                                      "-Q" "--batch" "-L" repo
                                      "-l" (expand-file-name file repo)
                                      "--eval" form)))
            (cons status (buffer-string))))
      (delete-directory tmpdir t))))

(ert-deftest s3-manager-test-each-feature-file-loads-alone ()
  "Every feature file loads without the others being loaded first."
  (dolist (file s3-manager-test--feature-files)
    (should (equal (list file 0)
                   (list file (car (s3-manager-test--load-alone file "(kill-emacs 0)")))))))

(ert-deftest s3-manager-test-delete-and-folder-do-not-load-transfer ()
  "Deleting and creating folders need no transfer code, so they must not pull it in."
  (dolist (file '("s3-manager-delete.el" "s3-manager-folder.el"))
    (let ((result (s3-manager-test--load-alone
                   file "(princ (format \"TRANSFER=%s\" (featurep 's3-manager-transfer)))")))
      (should (equal (list file 0) (list file (car result))))
      (should (string-match-p "TRANSFER=nil" (cdr result))))))

(ert-deftest s3-manager-test-argv-records-ignores-a-half-written-record ()
  "The double appends while these tests poll, so the reader must not count
a record whose terminating blank line has not landed.  Without this,
`s3-manager-test--wait-for-argv' reported a partial record as present and
an assertion on its contents failed on an argv still being written."
  (let ((file (make-temp-file "s3-partial")))
    (unwind-protect
        (progn
          ;; One complete record, then a partial one.
          (with-temp-file file
            (insert "--profile\nproduction\ns3\ncp\n\n"
                    "--profile\nproduction\ns3"))
          (should (equal (s3-manager-test--argv-records file)
                         '(("--profile" "production" "s3" "cp"))))
          ;; Nothing complete yet reads as nothing at all, not as one record.
          (with-temp-file file (insert "--profile\nproduction"))
          (should (null (s3-manager-test--argv-records file)))
          ;; And the terminator completes it.
          (with-temp-file file (insert "--profile\nproduction\n\n"))
          (should (equal (s3-manager-test--argv-records file)
                         '(("--profile" "production")))))
      (delete-file file))))

(provide 's3-manager-test)

;;; s3-manager-test.el ends here
