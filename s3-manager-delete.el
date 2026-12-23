;;; s3-manager-delete.el --- Removing objects and prefixes  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Minh Nguyen

;; Author: Minh Nguyen <nqminhuit@gmail.com>
;; URL: https://github.com/nqminhuit/s3-manager.el

;; This file is not part of GNU Emacs.
;; Part of s3-manager.el.  GPL-3.0-or-later; see LICENSE.

;;; Commentary:

;; Marked batches, one object, or a whole prefix.  The recursive form can
;; destroy an unbounded amount of data, so it demands a typed `yes'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 's3-manager-core)
(require 's3-manager-process)
(require 's3-manager-model)
(require 's3-manager-ui)
(require 's3-manager-operation)

;;;; Deletion

(defconst s3-manager--delete-batch-size 1000
  "Most keys `delete-objects' accepts in one call.")

(defconst s3-manager--delete-payload-limit 100000
  "Most bytes of `--delete' payload in one `delete-objects' call.
Linux refuses a single argument over 131072 bytes.")

(defun s3-manager--after-delete (profile bucket keys)
  "Re-read every level above KEYS in BUCKET under PROFILE."
  (s3-manager--refresh-targets
   profile
   (mapcan (lambda (key) (s3-manager--key-targets bucket key)) keys)))

(defun s3-manager--delete-payload (keys)
  "Return the --delete argument deleting KEYS.
`json-serialize' escapes the quotes and newlines a key may legally
contain.  The result is one argv element, never shell input."
  (json-serialize
   (list (cons 'Objects
               (vconcat (mapcar (lambda (key) (list (cons 'Key key)))
                                keys))))))

(defun s3-manager--delete-batches (keys)
  "Split KEYS, in order, into lists that each fit one `delete-objects' call."
  (let ((empty (string-bytes (s3-manager--delete-payload nil)))
        (batches nil) (batch nil) (count 0) (bytes 0))
    (dolist (key keys)
      (let ((size (string-bytes (json-serialize (list (cons 'Key key))))))
        ;; The 1 is the comma joining this object to the previous one.
        (when (and batch
                   (or (= count s3-manager--delete-batch-size)
                       (> (+ bytes 1 size) s3-manager--delete-payload-limit)))
          (push (nreverse batch) batches)
          (setq batch nil count 0))
        (setq bytes (if batch (+ bytes 1 size) (+ empty size))
              count (1+ count))
        (push key batch)))
    (when batch (push (nreverse batch) batches))
    (nreverse batches)))

(defun s3-manager--delete-args (bucket keys)
  "Return the `delete-objects' arguments deleting KEYS from BUCKET."
  (s3-manager--s3api-args "delete-objects"
                          "--bucket" bucket
                          "--delete" (s3-manager--delete-payload keys)))

(defun s3-manager--delete-command (profile bucket keys)
  "Return the command lines deleting KEYS from BUCKET under PROFILE, to paste."
  (mapconcat
   (lambda (batch)
     (s3-manager--command-string
      (mapcar (lambda (arg)
                ;; `json-serialize' may return UTF-8 bytes, unreadable as is.
                (if (multibyte-string-p arg)
                    arg
                  (decode-coding-string arg 'utf-8)))
              (s3-manager--full-argv profile
                                     (s3-manager--delete-args bucket batch)))))
   (s3-manager--delete-batches keys)
   "\n"))

(defun s3-manager--delete-report-errors (profile bucket errors)
  "Report per-key ERRORS from deleting in BUCKET under PROFILE."
  (s3-manager--report-error
   (list 's3-manager-partial-error
         (s3-manager--delete-command
          profile bucket
          (mapcar (lambda (failure) (alist-get 'Key failure)) errors))
         0
         (mapconcat (lambda (failure)
                      (format "%s: %s (%s)"
                              (alist-get 'Key failure)
                              (alist-get 'Message failure)
                              (alist-get 'Code failure)))
                    errors "\n"))
   "delete-objects"))

(defun s3-manager--delete-finished (profile bucket keys deleted errors)
  "Finish deleting KEYS, of which DELETED are gone and ERRORS were refused."
  ;; `x' acts on one listing, so every key shares its parent.
  (s3-manager--forget-marks profile bucket
                            (s3-manager--parent-prefix (car keys)) deleted)
  (s3-manager--after-delete profile bucket keys)
  (when errors
    (s3-manager--delete-report-errors profile bucket errors))
  ;; Last, so that no report replaces it in the echo area.
  (s3-manager--batch-summary "deleted" "object" (length keys)
                             (- (length keys) (length deleted))))

(defun s3-manager--delete-chunks (profile bucket keys chunks deleted errors)
  "Delete CHUNKS of KEYS in sequence, accumulating DELETED and ERRORS.
A failed request stops the run: its chunk and the rest stay undeleted."
  (if (null chunks)
      (s3-manager--delete-finished profile bucket keys deleted errors)
    (let ((chunk (car chunks))
          (rest (cdr chunks)))
      (s3-manager--aws-async
       (s3-manager--delete-args bucket chunk)
       :profile profile
       :buffer (current-buffer)
       :name "s3-delete-objects"
       :operation "deleting"
       ;; The chunk in flight goes too: its outcome is unknown.
       :on-cancel
       (lambda ()
         (s3-manager--forget-marks profile bucket
                                   (s3-manager--parent-prefix (car keys))
                                   (append deleted chunk)))
       :on-success
       (lambda (response)
         ;; delete-objects exits 0 even when individual keys fail, so the
         ;; Errors array has to be read on the success path.  Ignoring it
         ;; would silently report a partial deletion as a complete one.
         (let* ((refused (alist-get 'Errors response))
                (names (mapcar (lambda (failure) (alist-get 'Key failure))
                               refused)))
           (s3-manager--delete-chunks
            profile bucket keys rest
            (append deleted
                    (seq-remove (lambda (key) (member key names)) chunk))
            (append errors refused))))
       :on-error
       (lambda (err)
         (s3-manager--report-error err "delete-objects")
         (s3-manager--delete-finished
          profile bucket keys deleted errors))))))

(defun s3-manager-execute ()
  "Delete the objects flagged in this buffer."
  (interactive)
  (s3-manager--ensure-object-listing)
  (let* ((entries (s3-manager--entries-marked s3-manager--delete-char))
         (keys (mapcar #'s3-manager-entry-key entries))
         (count (length keys)))
    (when (zerop count)
      (user-error "%s" (substitute-command-keys
                        "Nothing flagged for deletion; \\[s3-manager-mark-delete] flags")))
    (unless (y-or-n-p
             (format "Delete %s from %s (%s)? "
                     (s3-manager--count count "object")
                     (s3-manager--s3-uri s3-manager--prefix)
                     (s3-manager--name-some
                      (mapcar #'s3-manager-entry-display-name entries))))
      (user-error "Deletion aborted"))
    (message "S3: deleting %s..." (s3-manager--count count "object"))
    (s3-manager--delete-chunks s3-manager--profile s3-manager--bucket keys
                               (s3-manager--delete-batches keys) nil nil)))

(defun s3-manager--delete-object (key)
  "Delete the single object KEY, after confirmation."
  (unless (y-or-n-p (format "Delete %s? " (s3-manager--s3-uri key)))
    (user-error "Deletion aborted"))
  (let* ((profile s3-manager--profile)
         (bucket s3-manager--bucket)
         (forget (lambda ()
                   (s3-manager--forget-marks
                    profile bucket (s3-manager--parent-prefix key) (list key)))))
    (s3-manager--aws-async
     (s3-manager--s3api-args "delete-object" "--bucket" bucket "--key" key)
     :profile profile
     :buffer (current-buffer)
     :name "s3-delete-object"
     :operation "deleting"
     :on-cancel forget
     :on-success (lambda (_response)
                   (message "S3: deleted %s" (s3-manager--uri bucket key))
                   (funcall forget)
                   (s3-manager--after-delete profile bucket (list key)))
     :on-error (lambda (err)
                 (s3-manager--report-error err "delete-object")
                 (s3-manager--after-delete profile bucket (list key))))))

(defun s3-manager--delete-prefix (prefix)
  "Delete every object under PREFIX, after emphatic confirmation."
  ;; `yes-or-no-p': unbounded destruction must not ride on one keystroke.
  (unless (yes-or-no-p
           (format "Recursively delete ALL objects under %s? "
                   (s3-manager--s3-uri prefix)))
    (user-error "Deletion aborted"))
  (let* ((profile s3-manager--profile)
         (bucket s3-manager--bucket)
         (uri (s3-manager--uri bucket prefix))
         (refresh (lambda ()
                    (s3-manager--refresh-subtree profile bucket prefix)
                    (s3-manager--after-delete profile bucket (list prefix)))))
    (message "S3: deleting everything under %s..." uri)
    (s3-manager--aws-async
     ;; `s3 rm --recursive' rather than a delete-object per key: the CLI
     ;; batches server-side.  --only-show-errors, or a large prefix prints a
     ;; million lines of stdout.
     (list "s3" "rm" uri "--recursive" "--only-show-errors")
     :profile profile
     :buffer (current-buffer)
     :parse nil
     ;; Unbounded, like a transfer: `s3-manager-timeout' runs from the start,
     ;; so a large prefix was killed mid-delete and reported as a timeout.
     :timeout s3-manager-transfer-timeout
     :name "s3-rm-recursive"
     :operation "deleting"
     :on-cancel (lambda ()
                  (s3-manager--forget-marks
                   profile bucket (s3-manager--parent-prefix prefix)
                   (list prefix)))
     :on-success (lambda (_output)
                   (message "S3: deleted everything under %s" uri)
                   (funcall refresh))
     :on-error (lambda (err)
                 (s3-manager--report-error err "s3 rm --recursive")
                 ;; Exit 1 or 2 means some objects really were removed, so the
                 ;; listing must be re-read even though the command failed.
                 (funcall refresh)))))

(defun s3-manager-delete ()
  "Delete the object at point, or the prefix at point and everything under it."
  (interactive)
  (s3-manager--ensure-object-listing)
  (let ((entry (s3-manager--entry-at-point)))
    (unless (s3-manager-entry-p entry)
      (user-error "Deleting buckets is not supported"))
    (if (eq (s3-manager-entry-type entry) 'directory)
        (s3-manager--delete-prefix (s3-manager-entry-key entry))
      (s3-manager--delete-object (s3-manager-entry-key entry)))))

(defun s3-manager-delete-recursive-dry-run ()
  "Show what deleting the prefix at point would remove, without removing it."
  (interactive)
  (s3-manager--ensure-object-listing)
  (let ((entry (s3-manager--entry-at-point)))
    (unless (and (s3-manager-entry-p entry)
                 (eq (s3-manager-entry-type entry) 'directory))
      (user-error "Point is not on a prefix"))
    (let ((uri (s3-manager--s3-uri (s3-manager-entry-key entry))))
      (message "S3: listing what %s would delete..." uri)
      (s3-manager--run-dry-run
       (list "s3" "rm" uri "--recursive" "--dryrun")
       (format "Would delete under %s:" uri)
       "s3 rm --dryrun"))))

(provide 's3-manager-delete)

;;; s3-manager-delete.el ends here
