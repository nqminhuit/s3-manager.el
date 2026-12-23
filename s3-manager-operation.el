;;; s3-manager-operation.el --- Running what the features ask for  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Minh Nguyen

;; Author: Minh Nguyen <nqminhuit@gmail.com>
;; URL: https://github.com/nqminhuit/s3-manager.el

;; This file is not part of GNU Emacs.
;; Part of s3-manager.el.  GPL-3.0-or-later; see LICENSE.

;;; Commentary:

;; What download, upload, copy, delete and folder creation share: running a
;; transfer or a dry run, checking for existing objects, asking the late
;; questions, running a batch and cancelling.  A transfer is neither
;; registered nor generation-guarded, so navigating away cannot abort one.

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

(defun s3-manager--transfer (args description &optional on-done on-failure
                                  on-cancel)
  "Run the transfer ARGS, reporting progress in the current buffer.
DESCRIPTION names the operation in messages and error reports.  ON-DONE
runs after it succeeds, ON-FAILURE after it fails, ON-CANCEL after it is
cancelled -- for releasing whatever the caller set up in advance."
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
   ;; The description's first word: "downloading", "copying" and so on.
   :operation (car (split-string description))
   :on-cancel on-cancel
   :on-progress (lambda (segment)
                  (setq s3-manager--transfer-status
                        (s3-manager--format-progress segment))
                  (force-mode-line-update))
   :on-success (lambda (_output)
                 (message "S3: %s -- done" description)
                 (when on-done (funcall on-done)))
   :on-error (lambda (err)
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
     :operation "checking"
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

(cl-defun s3-manager--run-batch (items start finish &optional width quiet)
  "Run START on each of ITEMS, at most WIDTH at once, then call FINISH.
WIDTH defaults to `s3-manager-batch-jobs'.  START receives one item and a
continuation to call when it ends, non-nil for success; items start in
order.  FINISH receives how many failed, a START that signalled among
them.  Unless QUIET, say how far the batch has got."
  (let ((buffer (current-buffer))
        (width (max 1 (or width s3-manager-batch-jobs)))
        (total (length items))
        (pending items)
        (running 0) (ended 0) (failed 0)
        (pumping nil) (unreported nil) (finished nil))
    (cl-labels
        ((show (progress)
           (when (and (> total 0) (buffer-live-p buffer))
             (with-current-buffer buffer
               (setq s3-manager--batch-progress progress)
               (force-mode-line-update))))
         (report ()
           (when (and (not quiet) (< ended total))
             (message "S3: %d of %d done%s" ended total
                      (if (zerop failed) "" (format ", %d failed" failed)))))
         (launch (item)
           (let* ((called nil)
                  (continue
                   (lambda (ok)
                     (unless called
                       (setq called t
                             running (1- running)
                             ended (1+ ended)
                             unreported t)
                       (unless ok (setq failed (1+ failed)))
                       (show (cons ended total))
                       (pump)))))
             (setq running (1+ running))
             (condition-case err
                 (funcall start item continue)
               (error
                (s3-manager--record-error
                 (s3-manager--local-error "batch item" (error-message-string err))
                 "batch")
                (funcall continue nil)))))
         (pump ()
           ;; A loop guarded against re-entry, not recursion: items may end at once.
           (unless pumping
             (setq pumping t)
             (unwind-protect
                 (while (and pending (< running width) (buffer-live-p buffer))
                   (let ((due unreported))
                     (setq unreported nil)
                     (with-current-buffer buffer (launch (pop pending)))
                     ;; After the next start, whose message would hide this one.
                     (when due (report))))
               (setq pumping nil))
             (when unreported
               (setq unreported nil)
               (report))
             (when (and (not finished) (null pending) (zerop running))
               (setq finished t)
               (show nil)
               (funcall finish failed)))))
      (show (cons 0 total))
      (pump))))

(defconst s3-manager--probe-width 8
  "How many existence checks run at once.
Fixed: they transfer nothing, so CLI start-up is nearly all their cost.")

(defun s3-manager--probe-each (bucket keys done)
  "Probe KEYS in BUCKET, then call DONE with the existing and unchecked keys.
Both are in KEYS order.  BUCKET is explicit because a copy's destination
need not be the bucket on screen; the profile is this buffer's and must be.

Collected rather than asked as they go, because a probe per object is
bounded and a prompt per object is not."
  ;; Unchecked until answered, so a probe that could not start is never read as absent.
  (let ((probes (mapcar (lambda (key) (cons key 'unchecked)) keys)))
    (s3-manager--run-batch
     probes
     (lambda (probe next)
       (s3-manager--aws-async
        ;; The argv helper, not `s3-manager--head-object': these callbacks
        ;; classify rather than prompt, and its timer hop would defer
        ;; every step of the batch for no reason.
        (s3-manager--head-object-args bucket (car probe))
        :profile s3-manager--profile
        :buffer (current-buffer)
        :name "s3-head-object"
        :operation "checking"
        :on-success (lambda (_response)
                      (setcdr probe 'existing)
                      (funcall next t))
        :on-error (lambda (err)
                    (if (s3-manager--head-object-absent-p err)
                        (setcdr probe 'absent)
                      (s3-manager--record-error err "head-object"))
                    (funcall next t))))
     (lambda (_failed)
       (cl-flet ((keys-in (state)
                   (mapcar #'car (seq-filter (lambda (probe)
                                               (eq (cdr probe) state))
                                             probes))))
         (funcall done (keys-in 'existing) (keys-in 'unchecked))))
     s3-manager--probe-width t)))

;;;; Cancelling

(defun s3-manager--cancelled (buffer profile count)
  "Settle up after COUNT operations from BUFFER under PROFILE were cancelled.
Anything may have been half written, so the whole profile's cache goes."
  (s3-manager--cache-purge-profile profile)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq s3-manager--batch-progress nil)
      (s3-manager--reload)))
  (message "S3: cancelled %s" (s3-manager--count count "operation")))

(defun s3-manager-cancel ()
  "Cancel every operation running from this buffer.
What has already been transferred or deleted is not undone."
  (interactive)
  (s3-manager--ensure-s3-buffer)
  (unless s3-manager--operations
    (user-error "Nothing is running"))
  (when (y-or-n-p (format "Cancel %s (%s)?  What is already done stays done. "
                          (s3-manager--count (length s3-manager--operations)
                                             "running operation")
                          (s3-manager--operation-labels)))
    ;; Read again: some may have ended, and others started, during the question.
    (let* ((buffer (current-buffer))
           (profile s3-manager--profile)
           (running s3-manager--operations)
           (count (length running))
           (left count))
      (if (null running)
          (message "S3: nothing left to cancel")
        (dolist (proc running)
          (s3-manager--interrupt
           proc (lambda ()
                  (when (zerop (setq left (1- left)))
                    (s3-manager--cancelled buffer profile count)))))))))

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
   :operation "previewing"
   :on-success (lambda (output)
                 (s3-manager--show-dry-run heading output))
   :on-error (lambda (err)
               (s3-manager--report-error err context))))

(provide 's3-manager-operation)

;;; s3-manager-operation.el ends here
