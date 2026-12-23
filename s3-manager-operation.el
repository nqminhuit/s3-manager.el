;;; s3-manager-operation.el --- Running what the features ask for  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Minh Nguyen

;; Author: Minh Nguyen <nqminhuit@gmail.com>
;; URL: https://github.com/nqminhuit/s3-manager.el

;; This file is not part of GNU Emacs.
;; Part of s3-manager.el.  GPL-3.0-or-later; see LICENSE.

;;; Commentary:

;; What download, upload, copy, delete and folder creation share: running a
;; transfer or a dry run, checking for existing objects, asking the late
;; questions and sequencing a batch.  A transfer is neither registered nor
;; generation-guarded, so navigating away cannot abort one.

;;; Code:

(require 'cl-lib)
(require 's3-manager-core)
(require 's3-manager-process)
(require 's3-manager-model)
(require 's3-manager-ui)

;;;; Command building

(defun s3-manager--s3-flags (recursive dry-run)
  "Return the flags ending an `aws s3' cp or mv command.
RECURSIVE adds `--recursive'; DRY-RUN previews instead of reporting progress."
  (append (when recursive '("--recursive"))
          (if dry-run
              '("--dryrun")
            ;; Never --quiet or --only-show-errors: both suppress the progress
            ;; the mode line depends on.  The frequency throttles it at source.
            '("--progress-frequency" "1"))))

;;;; Transfers

(defun s3-manager--transfer-finished ()
  "Note that one transfer in this buffer has stopped."
  (setq s3-manager--transfers (max 0 (1- s3-manager--transfers)))
  (when (zerop s3-manager--transfers)
    (setq s3-manager--transfer-status nil))
  (force-mode-line-update))

(defun s3-manager--large-transfer-p (size)
  "Return non-nil when a transfer of SIZE should offer its command.
SIZE is a byte count, or `unbounded' for a recursive transfer."
  (and s3-manager-large-transfer-size
       (or (eq size 'unbounded)
           (and (integerp size) (> size s3-manager-large-transfer-size)))))

(defun s3-manager--offer-command (args description size)
  "Ask whether to run ARGS here, or hand over the command line.
DESCRIPTION and SIZE are as in `s3-manager--offer-commands', of which
this is the one-command form."
  (s3-manager--offer-commands (list args) description size))

(defun s3-manager--offer-commands (argvs description size)
  "Ask whether to run ARGVS here, or hand over the command lines.
Returns non-nil to run them, nil when they were handed over instead, and
signals a `user-error' on quit -- so a caller can write
`(when (s3-manager--offer-commands ...) ...)'.

DESCRIPTION names the operation.  SIZE decides whether to ask at all;
for a batch it is the total, not the largest member, since what makes a
transfer worth leaving Emacs for is duration and duration adds up."
  (if (not (s3-manager--large-transfer-p size))
      t
    (pcase (car (read-multiple-choice
                 (format "%s (%s)" description
                         (if (eq size 'unbounded)
                             "recursive, size unknown"
                           (s3-manager--format-size size)))
                 '((?r "run here" "Transfer it from Emacs, as usual")
                   (?c "copy command"
                       "Put the aws command in the kill ring instead")
                   (?q "quit" "Do nothing"))))
      (?r t)
      (?c (s3-manager--show-commands
           (mapcar (lambda (args)
                     (s3-manager--full-argv s3-manager--profile args))
                   argvs))
          nil)
      (_ (user-error "Aborted")))))

(defun s3-manager--transfer (args description &optional on-done on-failure)
  "Run the transfer ARGS, reporting progress in the current buffer.
DESCRIPTION names the operation in messages and error reports.  ON-DONE
runs after it succeeds, ON-FAILURE after it fails -- for releasing
whatever the caller set up in advance."
  (cl-incf s3-manager--transfers)
  (setq s3-manager--transfer-status "starting")
  (force-mode-line-update)
  (message "S3: %s..." description)
  (s3-manager--aws-async
   args
   :profile s3-manager--profile
   :buffer (current-buffer)
   ;; Neither :register nor :generation: navigating away must not abort a
   ;; multi-gigabyte transfer.
   :parse nil
   ;; Not `s3-manager-timeout': that deadline runs from the start, so a
   ;; transfer big enough to outlast it is killed while healthy.
   :timeout s3-manager-transfer-timeout
   :progress-stream 'stdout
   :on-progress (lambda (segment)
                  (setq s3-manager--transfer-status
                        (s3-manager--format-progress segment))
                  (force-mode-line-update))
   :on-success (lambda (_output)
                 (s3-manager--transfer-finished)
                 (message "S3: %s -- done" description)
                 (when on-done (funcall on-done)))
   :on-error (lambda (err)
               (s3-manager--transfer-finished)
               (s3-manager--report-error err description)
               (when on-failure (funcall on-failure)))))

;;;; Late prompts

(defun s3-manager--prompt-later (buffer thunk context)
  "Run THUNK in BUFFER from a zero-second timer.
CONTEXT names the operation in a failure report.

A prompt inside a process sentinel re-enters the minibuffer from
wherever Emacs happened to be, so every branch takes this hop and
ordering cannot depend on the answer.  A `user-error' from THUNK is the
user declining; anything else is reported, since a signal inside a timer
is easy to miss."
  (run-at-time
   0 nil
   (lambda ()
     (when (buffer-live-p buffer)
       (with-current-buffer buffer
         (condition-case err
             (funcall thunk)
           (user-error (message "S3: %s" (error-message-string err)))
           (error
            (s3-manager--report-error
             (s3-manager--local-error context (error-message-string err))
             (downcase context)))))))))

(defun s3-manager--confirm-late (question)
  "Ask QUESTION, requiring a typed answer.
For prompts run by `s3-manager--prompt-later': they can appear while the
user is typing elsewhere, and `y-or-n-p' takes a stray Space as yes."
  (yes-or-no-p question))

;;;; Existence checks

(defun s3-manager--head-object-absent-p (err)
  "Return non-nil when ERR is `head-object' reporting that the key is absent.
An allowlist, never a denylist: 403 is a permission error and 255 an
unreachable endpoint, and reading either as absence would silently
overwrite an object.  The stderr matched is botocore's own format
string, so it is identical across S3-compatible endpoints."
  (and (eq (nth 0 err) 's3-manager-cli-error)
       (eql (nth 2 err) 254)
       (string-match-p
        "An error occurred (404) when calling the HeadObject operation"
        (or (nth 3 err) ""))))

(defun s3-manager--confirm-overwrite (response uri aborted)
  "Confirm overwriting URI, which `head-object' RESPONSE says exists.
Signals a `user-error' reading ABORTED when the answer is no.  The
service's own size and date are shown: they are what says whether this is
the object the user thinks it is."
  (unless (s3-manager--confirm-late
           (format "%s already exists (%s, modified %s).  Overwrite? "
                   uri
                   (s3-manager--format-size
                    (alist-get 'ContentLength response))
                   (s3-manager--format-date
                    (alist-get 'LastModified response))))
    (user-error "%s" aborted)))

(defun s3-manager--head-object-args (bucket key)
  "Return the `head-object' arguments probing KEY in BUCKET."
  (s3-manager--s3api-args "head-object" "--bucket" bucket "--key" key))

(defun s3-manager--head-object (bucket key context on-present on-absent on-unknown)
  "Ask whether KEY exists in BUCKET, then take one of three branches.
ON-PRESENT is called with the parsed response; the other two take no
arguments.  ON-UNKNOWN means the check itself failed, already reported.

BUCKET is explicit because a copy's destination need not be the bucket
on screen; the profile is this buffer's and must be, since one
invocation carries one --profile.

Every branch goes through `s3-manager--prompt-later', since this runs in
a sentinel and a branch may prompt.  CONTEXT names the operation there."
  (let ((origin (current-buffer)))
    (s3-manager--aws-async
     (s3-manager--head-object-args bucket key)
     :profile s3-manager--profile
     :buffer origin
     ;; No :register -- that slot belongs to the listing, and taking it would
     ;; orphan a fetch and let `^' cancel this probe.  No :generation either:
     ;; the user asked for this and must get an answer even after navigating,
     ;; which is why the caller captures what it needs beforehand.
     :name "s3-head-object"
     :on-success (lambda (response)
                   (s3-manager--prompt-later
                    origin (lambda () (funcall on-present response))
                    context))
     :on-error
     (lambda (err)
       (if (s3-manager--head-object-absent-p err)
           (s3-manager--prompt-later origin on-absent context)
         ;; Not absence: the check itself failed.  Real AWS answers 403
         ;; rather than 404 for a missing key when the caller lacks
         ;; s3:ListBucket, so refusing outright would make this useless under
         ;; a tight policy -- but proceeding silently would be an unannounced
         ;; overwrite.  Report it, then let the caller ask.
         (s3-manager--report-error err "head-object")
         (s3-manager--prompt-later origin on-unknown context))))))

(defun s3-manager--probe-then (bucket key verb start)
  "Check whether KEY exists in BUCKET, then call START unless the user declines.
VERB is \"Upload\", \"Copy\" or \"Move\"."
  ;; `aws s3' overwrites without a word, and its `--no-overwrite' skips
  ;; silently and is newer than the required CLI, so ask `head-object' first.
  (let ((uri (s3-manager--uri bucket key))
        (aborted (format "%s aborted" verb)))
    (message "S3: checking %s..." uri)
    (s3-manager--head-object
     bucket key verb
     (lambda (response)
       (s3-manager--confirm-overwrite response uri aborted)
       (funcall start))
     start
     (lambda ()
       (unless (s3-manager--confirm-late
                (format "Could not check whether %s exists.  %s anyway? "
                        uri verb))
         (user-error "%s" aborted))
       (funcall start)))))

(defun s3-manager--probe-each (bucket keys existing unchecked done)
  "Probe KEYS in BUCKET one at a time, then call DONE with EXISTING and UNCHECKED.
BUCKET is explicit because a copy's destination need not be the bucket
on screen; the profile is this buffer's and must be.

Sequential: the ordering makes the confirmation reproducible, and the
probes are dwarfed by the transfer that follows.  Collected rather than
asked as they go, because a probe per object is bounded and a prompt per
object is not."
  (if (null keys)
      (funcall done (nreverse existing) (nreverse unchecked))
    (let ((key (car keys)) (rest (cdr keys)))
      (s3-manager--aws-async
       ;; The argv helper, not `s3-manager--head-object': these callbacks
       ;; classify and chain rather than prompt, and its timer hop would defer
       ;; every step of the batch for no reason.
       (s3-manager--head-object-args bucket key)
       :profile s3-manager--profile
       :buffer (current-buffer)
       :name "s3-head-object"
       :on-success
       (lambda (_response)
         (s3-manager--probe-each bucket rest (cons key existing) unchecked done))
       :on-error
       (lambda (err)
         (if (s3-manager--head-object-absent-p err)
             (s3-manager--probe-each bucket rest existing unchecked done)
           (s3-manager--record-error err "head-object")
           (s3-manager--probe-each bucket rest existing (cons key unchecked)
                                   done)))))))

(defun s3-manager--batch-question (lead existing unchecked &optional note)
  "Return the one confirmation covering a batch.
LEAD names the operation and its destination; EXISTING and UNCHECKED are
what `s3-manager--probe-each' found.  Only three overwrite victims are
named -- a prompt that scrolls is a prompt nobody reads.  NOTE, when
given, ends the question."
  (concat lead
          (when existing
            (format ", overwriting %d (%s)" (length existing)
                    (s3-manager--name-some existing)))
          (when unchecked
            (format ", %d unchecked" (length unchecked)))
          note
          "? "))

;;;; Batches

(defun s3-manager--run-sequentially (items start finish)
  "Run START on each of ITEMS in turn, then call FINISH with the failures.
START receives one item and a continuation, and must call that
continuation exactly once -- non-nil for success -- on *both* paths, or
the batch stops there with the rest unattempted and no summary.  FINISH
receives how many failed.

Sequential: each transfer is an `aws' process holding a pipe and two
buffers, and one listing can hand this hundreds of marked objects."
  (let ((failed 0) (step nil))
    (setq step
          (lambda (remaining)
            (if (null remaining)
                (funcall finish failed)
              (funcall start (car remaining)
                       (lambda (ok)
                         (unless ok (setq failed (1+ failed)))
                         (funcall step (cdr remaining)))))))
    (funcall step items)))

;;;; Dry runs

(defun s3-manager--run-dry-run (args heading context)
  "Run the dry run ARGS and show its output under HEADING.
A failure is reported with CONTEXT."
  (s3-manager--aws-async
   args
   :profile s3-manager--profile
   :buffer (current-buffer)
   :parse nil
   ;; Enumerates a whole tree or prefix; no fixed deadline fits one.
   :timeout s3-manager-transfer-timeout
   :name "s3-dryrun"
   :on-success (lambda (output)
                 (s3-manager--show-dry-run heading output))
   :on-error (lambda (err)
               (s3-manager--report-error err context))))

(provide 's3-manager-operation)

;;; s3-manager-operation.el ends here
