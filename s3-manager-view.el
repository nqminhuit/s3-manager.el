;;; s3-manager-view.el --- Reading a small object in a buffer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Minh Nguyen

;; Author: Minh Nguyen <nqminhuit@gmail.com>
;; URL: https://github.com/nqminhuit/s3-manager.el

;; This file is not part of GNU Emacs.
;; Part of s3-manager.el.  GPL-3.0-or-later; see LICENSE.

;;; Commentary:

;; `RET' on a small object downloads it and shows the copy read-only.  The
;; bytes are untrusted: local variables are disabled, and the file name comes
;; from the key's leaf only, since a key may legally contain "..".

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 's3-manager-core)
(require 's3-manager-process)
(require 's3-manager-model)
(require 's3-manager-ui)
(require 's3-manager-operation)
(require 's3-manager-transfer)

;;;; Viewing

(defvar-local s3-manager--view-directory nil
  "Directory of the copy shown here, deleted when the buffer dies.
Set only to one that `s3-manager--view-destination' created.")

(defvar s3-manager--view-pending nil
  "View directories not yet handed to a buffer that will clean them up.
The directory passes to the buffer's `kill-buffer-hook' once one
exists.  Every other outcome -- a failed transfer, or an origin buffer
killed mid-download, which suppresses the callbacks -- would otherwise
leave the object's bytes behind.")

(defun s3-manager--discard-directory (directory)
  "Delete DIRECTORY and its contents, reporting a failure rather than hiding it.
Silence would leave object bytes in the temporary directory while the
package behaved as though it had cleaned up."
  (condition-case err
      (delete-directory directory t)
    (error
     (s3-manager--record-error
      (s3-manager--local-error (format "delete-directory %s" directory)
                               (error-message-string err))
      "view cleanup")
     (message "S3: could not remove %s -- see %s"
              directory s3-manager--error-buffer))))

(defun s3-manager--view-discard (directory)
  "Delete DIRECTORY and forget it, if it is a pending view directory.
Any other is left alone: a path that escaped may name $HOME's parent."
  (when (member directory s3-manager--view-pending)
    (setq s3-manager--view-pending (delete directory s3-manager--view-pending))
    (s3-manager--discard-directory directory)))

(defun s3-manager--view-discard-all ()
  "Delete every view directory still awaiting a buffer.
Installed on `kill-emacs-hook': it is the only thing that can recover a
download whose origin buffer was killed before it finished, since that
suppresses the callbacks."
  (mapc #'s3-manager--discard-directory s3-manager--view-pending)
  (setq s3-manager--view-pending nil))

(add-hook 'kill-emacs-hook #'s3-manager--view-discard-all)

(defun s3-manager--view-destination (entry)
  "Return a fresh temporary path to download ENTRY to.
A directory of its own per view, so objects of the same name in
different prefixes cannot collide."
  (let ((directory (file-name-as-directory
                    (make-temp-file "s3-manager-view-" t))))
    (push directory s3-manager--view-pending)
    (s3-manager--local-path (s3-manager-entry-display-name entry) directory)))

(defun s3-manager--view-cleanup ()
  "Delete the local copy behind the current buffer."
  (when s3-manager--view-directory
    ;; The whole directory, so an auto-save or backup file landing beside the
    ;; copy cannot keep it alive.  It holds nothing else.
    (s3-manager--discard-directory s3-manager--view-directory)))

(defun s3-manager--display-view (file uri &optional listing key)
  "Show FILE, a local copy of URI, in a read-only buffer.
LISTING is the buffer KEY was opened from: once the selected window has
left it, the copy is only announced."
  (let ((buffer
         ;; Untrusted bytes: a `-*- ... -*-' cookie or file-local section in
         ;; them would otherwise be applied.  (Phrase not spelled verbatim --
         ;; Emacs scans a file's last 3000 chars for it.)  The size cap sits
         ;; above `large-file-warning-threshold', which would otherwise prompt
         ;; from inside a process callback.
         (let ((enable-local-variables nil)
               (large-file-warning-threshold nil))
           (find-file-noselect file))))
    (with-current-buffer buffer
      ;; This buffer now owns the directory; drop it from the pending set.
      (let ((directory (file-name-directory file)))
        (when (member directory s3-manager--view-pending)
          (setq s3-manager--view-directory directory
                s3-manager--view-pending
                (delete directory s3-manager--view-pending))))
      (setq-local header-line-format
                  (format " %s  (read-only copy)"
                          (s3-manager--quote-percent uri)))
      ;; The copy is disposable: remove it with the buffer rather than
      ;; leaving downloaded object data lying in the temporary directory.
      (add-hook 'kill-buffer-hook #'s3-manager--view-cleanup nil t)
      (read-only-mode 1))
    ;; Same window, like `dired-find-file': `RET' is one key for both
    ;; descending and viewing.  Unless the user has since moved on.
    (if (or (null listing)
            (and (eq (window-buffer (selected-window)) listing)
                 (not (active-minibuffer-window))))
        (pop-to-buffer-same-window buffer)
      (message "S3: %s is open in buffer %s" key (buffer-name buffer)))))

(defun s3-manager-view ()
  "Open the object at point in a read-only buffer."
  (interactive)
  (s3-manager--ensure-object-listing)
  (let ((entry (s3-manager--entry-at-point)))
    (unless (and (s3-manager-entry-p entry)
                 (eq (s3-manager-entry-type entry) 'object))
      (user-error "Point is not on an object"))
    (let ((size (or (s3-manager-entry-size entry) 0)))
      (when (> size s3-manager-view-max-size)
        (user-error
         "%s"
         (substitute-command-keys
          (format "%s is %s -- too large to open; \\[s3-manager-copy] downloads it"
                  (s3-manager-entry-display-name entry)
                  (s3-manager--format-size size)))))
      (let* ((key (s3-manager-entry-key entry))
             (uri (s3-manager--s3-uri key))
             (destination (s3-manager--view-destination entry))
             (listing (current-buffer))
             (discard (lambda ()
                        (s3-manager--view-discard
                         (file-name-directory destination)))))
        (s3-manager--transfer
         ;; The same argv as a download, because that is what this is: the
         ;; only difference is where it lands and what happens next.
         (s3-manager--get-args uri destination)
         (format "opening %s" key)
         (lambda () (s3-manager--display-view destination uri listing key))
         discard
         discard)))))

(provide 's3-manager-view)

;;; s3-manager-view.el ends here
