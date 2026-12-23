;;; s3-manager-copy.el --- Copying between S3 locations  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Minh Nguyen

;; Author: Minh Nguyen <nqminhuit@gmail.com>
;; URL: https://github.com/nqminhuit/s3-manager.el

;; This file is not part of GNU Emacs.
;; Part of s3-manager.el.  GPL-3.0-or-later; see LICENSE.

;;; Commentary:

;; `c' copies to another S3 location.  The service does the work: the bytes
;; never reach this machine, which is the point of not spelling it as a
;; download followed by an upload.
;;
;; Destinations are guarded before anything is invoked -- see
;; `s3-manager--check-destination'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 's3-manager-core)
(require 's3-manager-process)
(require 's3-manager-model)
(require 's3-manager-ui)
(require 's3-manager-transfer)

;;;; The job

(cl-defstruct (s3-manager-copy-job (:constructor s3-manager-copy-job--create)
                                   (:copier nil)
                                   (:conc-name s3-manager-job-))
  "One server-side copy, fixed at the moment it was confirmed.

A transfer outlives navigation, so what the buffer shows when it lands
need not be what was copied: every slot, PROFILE included, is recorded
first, which makes the refresh afterwards a pure function of the job."
  profile
  source-bucket source-key
  bucket key                            ; the destination
  recursive                             ; the source is a prefix
  move                                  ; `s3 mv': the source is deleted
  size)                                 ; source bytes, nil for a prefix

(defun s3-manager--job-source-uri (job)
  "Return JOB's source as an s3:// URI."
  (s3-manager--uri (s3-manager-job-source-bucket job)
                   (s3-manager-job-source-key job)))

(defun s3-manager--job-uri (job)
  "Return JOB's destination as an s3:// URI."
  (s3-manager--uri (s3-manager-job-bucket job) (s3-manager-job-key job)))

(defun s3-manager--job-describe (job)
  "Return a gerund clause naming JOB.
`s3-manager--transfer' reads it as \"S3: %s...\" and \"S3: %s -- done\"."
  (format "%s %s to %s"
          (if (s3-manager-job-move job) "moving" "copying")
          (s3-manager--job-source-uri job) (s3-manager--job-uri job)))

(defun s3-manager--job-verb (job &optional capitalized)
  "Return \"copy\" or \"move\" for JOB, CAPITALIZED when asked."
  (let ((verb (if (s3-manager-job-move job) "move" "copy")))
    (if capitalized (capitalize verb) verb)))

(defun s3-manager--job-aborted (job)
  "Return the abort message for JOB.
A declined move must not report itself as a declined copy."
  (format "%s aborted" (s3-manager--job-verb job t)))

;;;; Prompting

(defvar s3-manager--destination-history nil
  "Minibuffer history of s3:// destinations.")

(defun s3-manager--read-destination (prompt initial)
  "Read an s3:// destination after PROMPT, returning (BUCKET . KEY).
INITIAL is editable text rather than a default: the useful edit is one
segment changed in the middle of a key, which a default cannot express.

`read-string', not `completing-read' -- the candidate set is every
prefix of every bucket.  The answer is trimmed: a pasted URI with a
stray space is commoner than a key that really ends in one."
  (s3-manager--parse-uri
   (string-trim
    (read-string prompt initial 's3-manager--destination-history))))

(defun s3-manager--as-prefix (typed)
  "Return TYPED as a prefix: empty, or ending in a slash.
A batch destination names a place, not a key -- N objects cannot share
one -- so the slash is supplied rather than demanded.  Load-bearing for
the same reason as in `s3-manager--copy-key': `s3 mv' compares the two
URIs as typed, so one dropped slash walks past its own guard."
  (if (or (string-empty-p typed) (string-suffix-p "/" typed))
      typed
    (concat typed "/")))

;;;; Destinations

(defun s3-manager--copy-key (typed leaf directory)
  "Return the destination key for TYPED, an S3 destination the user gave.
LEAF is the source's own last segment, DIRECTORY non-nil when the source
is a prefix rather than an object.

TYPED is honoured -- what the prompt showed is what happens -- bar two
normalisations neither of which can change a key that was meant: an
object aimed at a prefix goes into it under LEAF, and a prefix
destination always gains a trailing slash.  That slash is load-bearing
for `--recursive' and for `s3 mv' own self-copy guard, which compares
the two URIs as typed; both measured in spec section 11.10."
  (cond
   (directory (s3-manager--as-prefix typed))
   ((or (string-empty-p typed) (string-suffix-p "/" typed))
    (concat typed leaf))
   (t typed)))

(defun s3-manager--key-into (prefix leaf)
  "Return the key placing LEAF inside PREFIX.
The rule for \"copy this into that\", shared by `C' and by the
destination `c' offers for editing so the two cannot disagree.
`s3-manager--copy-key' deliberately does not do it: a rename means the
key as typed."
  (concat prefix leaf))

(defun s3-manager--plain-bucket-p (bucket)
  "Return non-nil when BUCKET is a plain bucket name.
An access point ARN or alias can resolve to the same bucket under
another name, which no string comparison can see -- and the CLI warns
that an `s3 mv' between two such names can delete the object.  Refusing
them costs no API call."
  (and (not (string-empty-p bucket))
       (not (string-search ":" bucket))
       (not (string-suffix-p "-s3alias" bucket))
       (not (string-suffix-p "--op-s3" bucket))))

(defun s3-manager--check-destination (source-bucket source-key bucket key
                                                    directory)
  "Signal unless KEY in BUCKET is a sane destination for SOURCE-KEY.
SOURCE-BUCKET holds the source; DIRECTORY is non-nil for a recursive
operation.  KEY has already been through `s3-manager--copy-key', which
is what makes the comparison meaningful.

Ours rather than the CLI's: `s3 cp' onto its own source exits 0 having
done nothing, and `s3 mv' catches only some spellings of it."
  (unless (s3-manager--plain-bucket-p bucket)
    (user-error "Refusing an access point or ARN as a destination: %s" bucket))
  (when (equal bucket source-bucket)
    (when (equal key source-key)
      (user-error "Source and destination are the same: %s"
                  (s3-manager--uri bucket key)))
    ;; Only prefixes can overlap; two object keys either match or do not.
    (when directory
      (when (string-prefix-p source-key key)
        (user-error "Destination %s is inside the source %s"
                    (s3-manager--uri bucket key)
                    (s3-manager--uri source-bucket source-key)))
      (when (string-prefix-p key source-key)
        (user-error "Source %s is inside the destination %s"
                    (s3-manager--uri source-bucket source-key)
                    (s3-manager--uri bucket key))))))

;;;; Refreshing both ends

(defun s3-manager--copy-targets (job)
  "Return the (BUCKET PREFIX CHILD) triples JOB changed, destination first.
CHILD is what appeared in, or vanished from, PREFIX at that level.
Destination first so that a rename in place, where both ends are one
listing, puts point on what arrived rather than what left --
`s3-manager--refresh-targets' keeps the first triple and drops the rest.

Separate from the refreshing so a batch can union what its jobs touched
and re-read each listing once."
  (append (s3-manager--key-targets (s3-manager-job-bucket job)
                                   (s3-manager-job-key job))
          (when (s3-manager-job-move job)
            (s3-manager--key-targets (s3-manager-job-source-bucket job)
                                     (s3-manager-job-source-key job)))))

(defun s3-manager--purge-subtrees (job)
  "Drop and re-read listings at and beneath JOB's ends.
Only a recursive job has any.  A move empties the source subtree as well
as filling the destination's."
  (when (s3-manager-job-recursive job)
    (let ((profile (s3-manager-job-profile job)))
      (s3-manager--refresh-subtree profile
                                   (s3-manager-job-bucket job)
                                   (s3-manager-job-key job))
      (when (s3-manager-job-move job)
        (s3-manager--refresh-subtree profile
                                     (s3-manager-job-source-bucket job)
                                     (s3-manager-job-source-key job))))))

(defun s3-manager--after-copy (job)
  "Refresh both of JOB's ends, whether it succeeded or failed part-way.
`aws s3' exits 1 or 2 having done part of the work, so the listings have
changed either way."
  (s3-manager--after-copies (list job)))

(defun s3-manager--after-copies (jobs)
  "Refresh both ends of every job in JOBS, re-reading each listing once.
Not `s3-manager--after-copy' per job: that invalidates then reloads, so
ten objects into one prefix would be ten real re-fetches and each reload
would re-cache what the next invalidation drops."
  (when-let* ((job (car jobs)))
    (mapc #'s3-manager--purge-subtrees jobs)
    ;; Every source, failures included.  A move that stopped part-way leaves
    ;; its source in place and loses its mark anyway; the refresh shows what is
    ;; really there.  Only a move takes a source away, and a batch's sources
    ;; all come from one listing.
    (when (s3-manager-job-move job)
      (s3-manager--forget-marks
       (s3-manager-job-profile job)
       (s3-manager-job-source-bucket job)
       (s3-manager--parent-prefix (s3-manager-job-source-key job))
       (mapcar #'s3-manager-job-source-key jobs)))
    (s3-manager--refresh-targets
     (s3-manager-job-profile job)
     (mapcan #'s3-manager--copy-targets jobs))))

;;;; Running

(defun s3-manager--copy-args (job &optional dry-run)
  "Return the `s3 cp' or `s3 mv' arguments performing JOB.
With DRY-RUN nothing is written.  The verb, both URIs and `--recursive'
are shared between the forms, so a preview cannot describe something
other than what it previews.

`--copy-props' is not passed: its default already copies tags and the
metadata directive, and naming it would only pin us to it."
  (append (list "s3" (if (s3-manager-job-move job) "mv" "cp")
                (s3-manager--job-source-uri job) (s3-manager--job-uri job))
          (when (s3-manager-job-recursive job) '("--recursive"))
          (if dry-run
              '("--dryrun")
            ;; No --quiet and no --only-show-errors: both suppress the
            ;; progress the mode line depends on.
            '("--progress-frequency" "1"))))

(defun s3-manager--copy-start (job &optional done)
  "Run JOB, refreshing both ends when it stops, either way.
DONE replaces the refresh for a batch that refreshes once at the end,
and is called on failure too."
  (s3-manager--transfer
   (s3-manager--copy-args job)
   (s3-manager--job-describe job)
   (lambda () (if done (funcall done t) (s3-manager--after-copy job)))
   (lambda ()
     ;; Also on failure: `aws s3' exits 1 or 2 having done part of the work,
     ;; so both listings have changed even though the command failed.
     (if done
         ;; No part-way message in a batch: the next job announces itself at
         ;; once, so this would print out of order and be overwritten.  The
         ;; summary counts the failures and names the report.
         (funcall done nil)
       (s3-manager--after-copy job)
       ;; The CLI's own stderr is already reported.  This says what state the
       ;; two ends are left in, which the stderr does not.
       (message
        "S3: %s stopped part-way -- %s; see %s"
        (s3-manager--job-describe job)
        (if (s3-manager-job-move job)
            ;; `aws s3 mv' copies and deletes one object at a time, so a key
            ;; it did not reach is untouched and re-running finishes the job.
            "anything not moved is still at the source"
          "some objects were copied")
        s3-manager--error-buffer)))))

(defun s3-manager--copy-batch (jobs lead)
  "Offer, probe, confirm and then run JOBS.  LEAD names the operation.
Every job shares one destination bucket by construction, which is what
lets a single `s3-manager--probe-each' cover all of them.  Order is
offer, probe, confirm, run."
  (let ((total (length jobs))
        (origin (current-buffer)))
    (when (s3-manager--offer-commands
           (mapcar #'s3-manager--copy-args jobs) lead
           ;; The total, not the largest: the bytes never cross this machine
           ;; either way, so the offer buys duration, and duration adds up.
           (seq-reduce (lambda (sum job)
                         (+ sum (or (s3-manager-job-size job) 0)))
                       jobs 0))
      (message "S3: checking %s..."
               (s3-manager--count total "destination"))
      (s3-manager--probe-each
       (s3-manager-job-bucket (car jobs)) (mapcar #'s3-manager-job-key jobs)
       nil nil
       (lambda (existing unchecked)
         (s3-manager--prompt-later
          origin
          (lambda ()
            ;; One question for the batch: a probe per object is bounded, a
            ;; prompt per object is not.  Typed, as it arrives after the probes.
            (unless (s3-manager--confirm-late
                     (s3-manager--batch-question lead existing unchecked))
              (user-error "%s" (s3-manager--job-aborted (car jobs))))
            (s3-manager--run-copies jobs))
          (s3-manager--job-verb (car jobs) t)))))))

(defun s3-manager--run-copies (jobs)
  "Run JOBS one at a time, refreshing what they touched once at the end."
  (let ((total (length jobs)))
    (s3-manager--run-sequentially
     jobs
     (lambda (job done) (s3-manager--copy-start job done))
     (lambda (failed)
       (s3-manager--after-copies jobs)
       ;; The jobs' own verb: a batch of moves reported as "copied 3
       ;; objects" would say the sources are still there.
       (s3-manager--batch-summary
        (if (s3-manager-job-move (car jobs)) "moved" "copied")
        "object" total failed)))))

(defun s3-manager--copy-confirm (job)
  "Confirm JOB, then run it.
A prefix takes a typed `yes', the bar a recursive upload and delete
already set, and is not probed -- one `head-object' per key is
unbounded.  The question names both URIs in full because the destination
is literal: `s3 cp' flattens videos/ into backup/, and putting the
objects in backup/videos/ means saying so at the prompt."
  (if (s3-manager-job-recursive job)
      (progn
        ;; No command offer for a recursive job: it is about to demand a typed
        ;; `yes', and two questions for one action is worse than not offering.
        (unless (yes-or-no-p
                 (format "Recursively %s everything under %s to %s, replacing existing objects unchecked%s? "
                         (s3-manager--job-verb job)
                         (s3-manager--job-source-uri job)
                         (s3-manager--job-uri job)
                         (if (s3-manager-job-move job)
                             ", deleting the originals" "")))
          (user-error "%s" (s3-manager--job-aborted job)))
        (s3-manager--copy-start job))
    ;; Ahead of the probe: the size is already in the job, so someone who
    ;; wants the command should not wait for a `head-object' round trip and
    ;; answer an overwrite question about a copy they will not run.
    (when (s3-manager--offer-command
           (s3-manager--copy-args job) (s3-manager--job-describe job)
           (s3-manager-job-size job))
      (s3-manager--copy-probe job))))

(defun s3-manager--copy-probe (job)
  "Check whether JOB's destination exists, then run it.
`aws s3 cp' overwrites without a word here too, so `s3api head-object'
is the only way to ask -- against the destination's bucket, which need
not be the one on screen."
  (let ((uri (s3-manager--job-uri job)))
    (message "S3: checking %s..." uri)
    (s3-manager--head-object
     (s3-manager-job-bucket job) (s3-manager-job-key job)
     (lambda (response)
       (s3-manager--confirm-overwrite response uri
                                      (s3-manager--job-aborted job))
       (s3-manager--copy-start job))
     (lambda () (s3-manager--copy-start job))
     (lambda ()
       (unless (s3-manager--confirm-late
                (format "Could not check whether %s exists.  %s anyway? "
                        uri (s3-manager--job-verb job t)))
         (user-error "%s" (s3-manager--job-aborted job)))
       (s3-manager--copy-start job)))))

;;;; The command

(defun s3-manager--copy-job (entry bucket typed &optional move)
  "Return the job copying ENTRY to TYPED in BUCKET, or signal.
With MOVE the source is deleted afterwards, by `s3 mv'.  TYPED is the
key as the user gave it; the guards run on the normalised form, which is
what makes them complete."
  (let* ((directory (eq (s3-manager-entry-type entry) 'directory))
         (key (s3-manager--copy-key typed
                                    (s3-manager-entry-display-name entry)
                                    directory)))
    (s3-manager--check-destination s3-manager--bucket
                                   (s3-manager-entry-key entry)
                                   bucket key directory)
    (s3-manager-copy-job--create
     :profile s3-manager--profile
     :source-bucket s3-manager--bucket
     :source-key (s3-manager-entry-key entry)
     :bucket bucket :key key
     :recursive directory
     :move move
     :size (s3-manager-entry-size entry))))

(defun s3-manager-copy-to ()
  "Copy the marked objects, or the entry at point, to another S3 location.
The service copies them; the bytes never reach this machine.  The
destination is offered for editing, and an existing object there is
named with its size and date before it is replaced.

One object goes to a key, so it can be renamed on the way; several go
into a prefix keeping their own names, behind one confirmation.

A prefix is copied recursively after a typed `yes', and its destination
is taken literally -- see `s3-manager--copy-confirm'.  Only the entry at
point can be one: a prefix cannot be marked."
  (interactive)
  (s3-manager--copy-command nil))

(defun s3-manager-rename ()
  "Rename the entry at point, or move it -- or the marked objects -- in S3.
With nothing marked the entry's own key is offered for editing, so
changing the last segment renames it and changing the rest moves it.
With several marked there is no rename to offer, so what is read is a
destination prefix and each object keeps its own name.

`aws s3 mv' copies then deletes, one object at a time, so a failure
part-way leaves anything it did not reach at the source."
  (interactive)
  (s3-manager--copy-command t))

(defun s3-manager--copy-one (entry move)
  "Copy ENTRY to a key read from the minibuffer, or with MOVE, move it."
  (unless (s3-manager-entry-p entry)
    (user-error "%s buckets is not supported"
                (if move "Renaming" "Copying")))
  (let* ((destination
          (s3-manager--read-destination
           (format "%s %s to: " (if move "Move" "Copy")
                   (s3-manager-entry-display-name entry))
           (s3-manager--uri s3-manager--bucket
                            (s3-manager--key-into
                             s3-manager--prefix
                             (s3-manager-entry-display-name entry)))))
         (job (s3-manager--copy-job entry (car destination)
                                    (cdr destination) move)))
    (s3-manager--copy-confirm job)))

(defun s3-manager--copy-many (entries move)
  "Copy ENTRIES into one destination prefix, or with MOVE, move them.
A prefix, not a key: N objects cannot share one, so each keeps its own
last segment.  That also means `r' over a batch can only move, never
rename.

The prompt opens on this listing's own prefix, which every job would
then refuse as its own source -- but it is the useful starting point,
since the edit is a segment changed in the middle."
  (let* ((verb (if move "Move" "Copy"))
         (total (length entries))
         (destination (s3-manager--read-destination
                       (format "%s %d objects to prefix: " verb total)
                       (s3-manager--uri s3-manager--bucket
                                        s3-manager--prefix)))
         (bucket (car destination))
         (prefix (s3-manager--as-prefix (cdr destination))))
    (s3-manager--copy-batch
     ;; Every job is built before any of them runs, so a refused destination
     ;; stops the batch with nothing written rather than part-way through.
     (mapcar (lambda (entry)
               (s3-manager--copy-job
                entry bucket
                (s3-manager--key-into
                 prefix (s3-manager-entry-display-name entry))
                move))
             entries)
     (format "%s %d objects to %s" verb total
             (s3-manager--uri bucket prefix)))))

(defun s3-manager--copy-command (move)
  "Copy the marked objects, or the entry at point, or with MOVE, move them."
  (s3-manager--ensure-object-listing)
  (let ((entries (s3-manager--marked-entries)))
    (if (cdr entries)
        (s3-manager--copy-many entries move)
      (s3-manager--copy-one (car entries) move))))

(defun s3-manager--same-profile-p (buffer)
  "Return non-nil when BUFFER speaks to the same account as this one.
One `aws' invocation carries one --profile, so a server-side copy across
two of them is not a command that can be constructed."
  (equal s3-manager--profile
         (buffer-local-value 's3-manager--profile buffer)))

(defun s3-manager--copy-target ()
  "Return the S3 listing `C' should copy into, or nil for a download.
The *nearest* other window decides, not whether a listing is on screen
anywhere: with Dired beside this listing and a second listing in a third
window, `C' must still mean the window being aimed at.
`s3-manager--visible-listing' answers the broader question.

Another profile signals rather than falling back to a download, which is
not what was asked for."
  (let ((buffer (seq-some
                 (lambda (window)
                   (let ((b (window-buffer window)))
                     (and (or (s3-manager--object-listing-p b)
                              (provided-mode-derived-p
                               (buffer-local-value 'major-mode b) 'dired-mode))
                          b)))
                 (cdr (window-list nil nil (selected-window))))))
    (when (and buffer (s3-manager--object-listing-p buffer))
      (unless (s3-manager--same-profile-p buffer)
        (user-error "Cannot copy across profiles: this listing is %s, %s is %s"
                    (or s3-manager--profile "default")
                    (buffer-name buffer)
                    (or (buffer-local-value 's3-manager--profile buffer)
                        "default")))
      buffer)))

(defun s3-manager--copy-into-job (entry target)
  "Return the job copying ENTRY into the listing TARGET is showing."
  (s3-manager--copy-job
   entry
   (buffer-local-value 's3-manager--bucket target)
   ;; The other window's prefix, under the source's own name: the Dired
   ;; reading of "copy this there".
   (s3-manager--key-into
    (buffer-local-value 's3-manager--prefix target)
    (s3-manager-entry-display-name entry))))

(defun s3-manager--copy-into-one (entry target)
  "Copy ENTRY into the listing TARGET is showing."
  (let ((job (s3-manager--copy-into-job entry target)))
    ;; `C' writes without having prompted for anywhere, so it confirms.  A
    ;; prefix is about to face the typed `yes' anyway.
    (unless (or (s3-manager-job-recursive job)
                (y-or-n-p (format "Copy %s to %s? "
                                  (s3-manager--job-source-uri job)
                                  (s3-manager--job-uri job))))
      (user-error "Copy aborted"))
    (s3-manager--copy-confirm job)))

(defun s3-manager--copy-into-batch (entries target)
  "Copy every entry in ENTRIES into the listing TARGET is showing.
Every job is built before any of them runs, so a refused destination --
copying a listing into itself, above all -- stops the batch with nothing
written.

No job here is ever recursive: a prefix cannot be marked, and the mark
reader filters for objects besides.  That is what keeps the typed `yes',
the `unbounded' sizing and the recursive cache purge on the at-point
path."
  (s3-manager--copy-batch
   (mapcar (lambda (entry) (s3-manager--copy-into-job entry target)) entries)
   (format "Copy %d objects to %s" (length entries)
           (s3-manager--uri (buffer-local-value 's3-manager--bucket target)
                            (buffer-local-value 's3-manager--prefix target)))))

(defun s3-manager--copy-into (target)
  "Copy into the listing TARGET is showing.
The marked objects when any are marked, else the entry at point."
  (let ((entries (s3-manager--marked-entries)))
    (if (cdr entries)
        (s3-manager--copy-into-batch entries target)
      (s3-manager--copy-into-one (car entries) target))))

(defun s3-manager-copy ()
  "Copy to whatever is in the other window.
Dired there means a download; another S3 listing means a server-side
copy into its prefix.  Either way it acts on the marked objects, or on
the entry at point when none are marked -- recursively for a prefix.

The mirror of `s3-manager-dired-do-copy', so `C' means the same thing
wherever it is pressed."
  (interactive)
  (s3-manager--ensure-object-listing)
  (if-let* ((target (s3-manager--copy-target)))
      (s3-manager--copy-into target)
    (let ((entries (s3-manager--marked-entries)))
      ;; Only the at-point fallback can be a prefix: marks are refused on one.
      (if (and (null (cdr entries))
               (eq (s3-manager-entry-type (car entries)) 'directory))
          (s3-manager-get-recursive)
        (s3-manager--download entries)))))

(defun s3-manager-copy-dry-run (&optional move)
  "Show what copying the entry at point elsewhere would do, doing nothing.
With a prefix argument MOVE, preview a move instead.

Names every object that would be written, before any source is deleted.
The destination is asked for exactly as the transfer would ask, and the
guards run first, so a self-move is refused here too.

No overwrite check: `--dryrun' reports what would be sent, not what
would be replaced -- the caveat `s3-manager-upload-dry-run' carries."
  (interactive "P")
  (s3-manager--ensure-object-listing)
  (let ((entry (s3-manager--entry-at-point)))
    (unless (s3-manager-entry-p entry)
      (user-error "Buckets cannot be copied"))
    (let* ((destination
            (s3-manager--read-destination
             (format "Preview %s of %s to: "
                     (if move "move" "copy")
                     (s3-manager-entry-display-name entry))
             (s3-manager--uri s3-manager--bucket
                              (s3-manager--key-into
                               s3-manager--prefix
                               (s3-manager-entry-display-name entry)))))
           (job (s3-manager--copy-job entry (car destination)
                                      (cdr destination) move)))
      (message "S3: listing what %s would do..." (s3-manager--job-describe job))
      (s3-manager--aws-async
       (s3-manager--copy-args job t)
       :profile s3-manager--profile
       :buffer (current-buffer)
       :parse nil
       ;; Enumerates the whole prefix; no fixed deadline fits one.
       :timeout s3-manager-transfer-timeout
       :name "s3-copy-dryrun"
       :on-success
       (lambda (output)
         (s3-manager--show-dry-run
          (format "Would %s %s to %s:"
                  (s3-manager--job-verb job)
                  (s3-manager--job-source-uri job)
                  (s3-manager--job-uri job))
          output))
       :on-error
       (lambda (err)
         (s3-manager--report-error
          err (format "s3 %s --dryrun"
                      (if (s3-manager-job-move job) "mv" "cp"))))))))

(provide 's3-manager-copy)

;;; s3-manager-copy.el ends here
