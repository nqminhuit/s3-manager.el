;;; s3-manager-ui.el --- Major mode, rendering and navigation  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Minh Nguyen

;; Author: Minh Nguyen <nqminhuit@gmail.com>
;; URL: https://github.com/nqminhuit/s3-manager.el

;; This file is not part of GNU Emacs.
;; Part of s3-manager.el.  GPL-3.0-or-later; see LICENSE.

;;; Commentary:

;; Major mode and keymap, the two column layouts, listing requests,
;; pagination, marks and movement.  One mode serves both the bucket list and
;; the object browser; each setup function installs its own layout.

;;; Code:

(require 'cl-lib)
(require 'easymenu)
(require 'eldoc)
(require 'subr-x)
(require 'seq)
(require 'tabulated-list)
(require 's3-manager-core)
(require 's3-manager-process)
(require 's3-manager-model)

;; The keymap binds commands from the files built on top of this one: they act
;; on the buffer defined here, so the dependency cannot be reversed.
;; `s3-manager-open' also calls `s3-manager-view'.  Those are the two places
;; this layer names one built on it.
(declare-function s3-manager-copy "s3-manager-copy" ())
(declare-function s3-manager-copy-to "s3-manager-copy" ())
(declare-function s3-manager-rename "s3-manager-copy" ())
(declare-function s3-manager-get "s3-manager-transfer" ())
(declare-function s3-manager-get-recursive "s3-manager-transfer" ())
(declare-function s3-manager-upload "s3-manager-transfer" ())
(declare-function s3-manager-create-directory "s3-manager-folder" ())
(declare-function s3-manager-delete "s3-manager-delete" ())
(declare-function s3-manager-execute "s3-manager-delete" ())
(declare-function s3-manager-view "s3-manager-view" ())
(declare-function s3-manager-cancel "s3-manager-operation" ())

(defun s3-manager--mode-line-status ()
  "Return the `mode-line-process' fragment for this buffer."
  (concat
   (pcase s3-manager--status
     ('loading " [loading]")
     ('error (propertize " [error]" 'face 'error))
     (_ ""))
   (when s3-manager--operations
     (let ((running (length s3-manager--operations))
           (text (or s3-manager--transfer-status
                     (process-get (car s3-manager--operations) 's3-operation))))
       (format " [%s%s]"
               (cond
                (s3-manager--batch-progress
                 (format "%d/%d: " (car s3-manager--batch-progress)
                         (cdr s3-manager--batch-progress)))
                ((> running 1) (format "%d: " running))
                (t ""))
               ;; `mode-line-process' re-reads a string from :eval as a
               ;; construct, and progress lines carry object keys: an upload of
               ;; "sale-50%-off.png" would render `%-' as padding.
               (s3-manager--quote-percent text))))))

(defun s3-manager--mark-summary ()
  "Return what this buffer's marks add up to, or nil when there are none.
Counted through `s3-manager--entries-marked', the reader every batch
command uses, so the number shown cannot disagree with the number acted
on.  Shown at all because a mark is input to a command and can scroll
off screen -- state nobody can see must not be state a command acts on."
  (let ((marked (length (s3-manager--entries-marked s3-manager--mark-char)))
        (flagged (length (s3-manager--entries-marked
                          s3-manager--delete-char))))
    (when (or (> marked 0) (> flagged 0))
      (string-join
       (delq nil
             (list (when (> marked 0) (format "%d marked" marked))
                   ;; Named apart, as the two keys are: `x' acts on this
                   ;; number and on no part of the other.
                   (when (> flagged 0) (format "%d flagged" flagged))))
       ", "))))

(defun s3-manager--header-path (width)
  "Return the header line's path, cut from the left to fit WIDTH columns.
The result is %-quoted."
  (let ((path (if s3-manager--bucket
                  (format "s3://%s/%s" s3-manager--bucket s3-manager--prefix)
                "buckets")))
    (when (> (string-width path) width)
      (let* ((room (max 0 (1- width)))
             (start (max 0 (- (length path) room))))
        (while (> (string-width path start) room)
          (setq start (1+ start)))
        (setq path (concat "…" (substring path start)))))
    ;; Quoted last, so the cut can never halve a "%%".
    (s3-manager--quote-percent path)))

(defun s3-manager--header-status ()
  "Return the header line's request status or row counts, with any marks."
  (pcase s3-manager--status
    ('loading "loading…")
    ('error (format "failed — see %s" s3-manager--error-buffer))
    (_ (let ((n (length tabulated-list-entries)))
         (concat
          (cond
           ((zerop n) "empty")
           ;; S3 pages by name, so a sort only orders what has been loaded.
           (s3-manager--next-token (format "first %d by name" n))
           (s3-manager--bucket (s3-manager--count n "entry" "entries"))
           (t (s3-manager--count n "bucket")))
          (when s3-manager--next-token
            (substitute-command-keys ", \\[s3-manager-load-more] for more"))
          (when-let* ((marks (s3-manager--mark-summary)))
            (concat "  " marks)))))))

(defun s3-manager--update-header-line ()
  "Refresh the header line from this buffer's state."
  (let ((lead (concat " " (or s3-manager--profile "default")
                      "  " (s3-manager--header-status) "   ")))
    (setq-local
     header-line-format
     (list (s3-manager--quote-percent lead)
           ;; Only the path depends on the window; counting marks is too slow here.
           `(:eval (s3-manager--header-path
                    (- (window-width) ,(string-width lead))))))))

(defun s3-manager--set-status (status)
  "Set this buffer's request STATUS and repaint the indicators."
  (setq s3-manager--status status)
  (s3-manager--update-header-line)
  (force-mode-line-update))


;;;; Major mode

(defvar-keymap s3-manager-mode-map
  :doc "Keymap for `s3-manager-mode'."
  :parent tabulated-list-mode-map
  ;; `q' arrives from `special-mode' and is deliberately not rebound.
  ;;
  ;; Nor are `s3-manager-get' and `s3-manager-get-recursive': `C' falls back
  ;; to them already, so a key each would only buy forcing a download past a
  ;; visible listing, and it would cost `G'.  Both remain available as `M-x'.
  "RET" #'s3-manager-open
  "^" #'s3-manager-up
  ;; `g' is a prefix, not a command -- the shape `evil-collection' gives
  ;; Dired.  Binding `g' itself would swallow `gg', which is bound here rather
  ;; than left to Evil so that it works without Evil too.
  ;;
  ;; Refresh is not left to `revert-buffer' either: its first argument is
  ;; IGNORE-AUTO, so `C-u' could never reach the whole-bucket purge.
  "g g" #'s3-manager-beginning-of-listing
  "g r" #'s3-manager-refresh
  "+" #'s3-manager-load-more
  "M-+" #'s3-manager-create-directory
  "C" #'s3-manager-copy
  "c" #'s3-manager-copy-to
  ;; Dired's key too; defined first so hints and the menu name `r'.
  "R" #'s3-manager-rename
  "r" #'s3-manager-rename
  "m" #'s3-manager-mark
  "d" #'s3-manager-mark-delete
  "u" #'s3-manager-unmark
  "U" #'s3-manager-unmark-all
  "x" #'s3-manager-execute
  "D" #'s3-manager-delete
  "P" #'s3-manager-upload
  "!" #'s3-manager-show-errors
  "C-c C-k" #'s3-manager-cancel)

;; Evil's state maps outrank a major-mode map, so Evil is given an overriding
;; map holding only this package's own keys: inherited ones such as `h' stay Evil's.
;; It does not outrank a user's global prefix on one of those keys (spec §18.9).
(defvar s3-manager--evil-map (make-sparse-keymap)
  "The overriding keymap Evil sees, rebuilt from `s3-manager-mode-map'.")

(defun s3-manager--sync-evil-map (&optional _)
  "Rebuild `s3-manager--evil-map' in place and return it."
  (when (featurep 'evil-core)
    (let ((own (copy-keymap s3-manager-mode-map)))
      (set-keymap-parent own nil)
      ;; Inherited, but Evil's own `q' and `S' are useless in a read-only buffer.
      (dolist (key '("q" "S"))
        (keymap-set own key (keymap-lookup s3-manager-mode-map key nil t)))
      (setq own (assq-delete-all 'menu-bar own))
      (define-key own [override-state] 'all)
      (setcdr s3-manager--evil-map (cdr own))))
  s3-manager--evil-map)

;; A filter rather than the map itself, which `describe-mode' would list twice.
(define-key s3-manager-mode-map [override-state]
            `(menu-item "" nil :filter s3-manager--sync-evil-map))

(easy-menu-define s3-manager-mode-menu s3-manager-mode-map
  "Menu for `s3-manager-mode'."
  '("S3"
    ["Open" s3-manager-open]
    ["Up" s3-manager-up]
    ["First Row" s3-manager-beginning-of-listing]
    ["Sort by Column" tabulated-list-sort]
    ["Quit Window" quit-window]
    "---"
    ["Mark" s3-manager-mark]
    ["Flag for Deletion" s3-manager-mark-delete]
    ["Unmark" s3-manager-unmark]
    ["Unmark All" s3-manager-unmark-all]
    "---"
    ["Download" s3-manager-get]
    ["Download Recursively" s3-manager-get-recursive]
    ["Upload…" s3-manager-upload]
    "---"
    ["Copy to Other Window" s3-manager-copy]
    ["Copy to S3 Location…" s3-manager-copy-to]
    ["Rename or Move…" s3-manager-rename]
    "---"
    ["Delete Flagged" s3-manager-execute]
    ["Delete at Point" s3-manager-delete]
    ("Dry Runs"
     ["Upload…" s3-manager-upload-dry-run]
     ["Copy or Move…" s3-manager-copy-dry-run]
     ["Recursive Delete" s3-manager-delete-recursive-dry-run])
    "---"
    ["Create Folder…" s3-manager-create-directory]
    ["Refresh" s3-manager-refresh]
    ["Load More" s3-manager-load-more]
    ["Show Errors" s3-manager-show-errors]
    ["Cancel Operations" s3-manager-cancel :active s3-manager--operations]
    ["Clear Cache" s3-manager-clear-cache]
    ("Profiles"
     ["Switch Profile…" s3-manager-switch-profile]
     ["List Profiles" s3-manager-list-profiles]
     ["Forget Cached Profiles" s3-manager-forget-profiles])))

(defun s3-manager--eldoc-uri (&rest _)
  "Return the URI of the row at point when the row is wider than the window."
  (when-let* ((id (tabulated-list-get-id))
              (window (get-buffer-window))
              ((> (save-excursion (end-of-line) (current-column))
                  (window-width window))))
    (if (s3-manager-entry-p id)
        (s3-manager--s3-uri (s3-manager-entry-key id))
      (s3-manager--uri id ""))))

;; Eldoc only speaks after a command it knows; marks are left out, they have messages.
(eldoc-add-command 's3-manager-beginning-of-listing)

(define-derived-mode s3-manager-mode tabulated-list-mode "S3"
  "Major mode for browsing S3 buckets and objects.

\\{s3-manager-mode-map}
These commands have no key; run them with \\[execute-extended-command]:
`s3-manager-upload-dry-run', `s3-manager-copy-dry-run',
`s3-manager-delete-recursive-dry-run', `s3-manager-get',
`s3-manager-get-recursive', `s3-manager-dired-upload',
`s3-manager-list-profiles', `s3-manager-forget-profiles' and
`s3-manager-clear-cache'."
  ;; `tabulated-list-format' is deliberately NOT set here: one mode serves both
  ;; the bucket list and the object browser, and each setup function installs
  ;; its own layout.  The variable is buffer-local, so they cannot interfere.
  (setq tabulated-list-padding 2)  ; reserved for Dired-style marks
  (setq s3-manager--marks (make-hash-table :test #'equal))
  (setq-local tabulated-list-printer #'s3-manager--print-row)
  ;; Column titles go in the buffer, not the header line, which this mode
  ;; spends on the profile, the s3:// path and the status.  See §9.3.3.
  (setq-local tabulated-list-use-header-line nil)
  ;; Replaces the parent's synchronous `tabulated-list-revert', which would
  ;; repaint stale rows and never re-fetch.  Must run after the parent's setup.
  (setq-local revert-buffer-function #'s3-manager--revert)
  (setq-local mode-line-process '(:eval (s3-manager--mode-line-status)))
  ;; Killing the buffer mid-request would otherwise orphan an `aws' process
  ;; that :noquery t stops Emacs even asking about at exit.
  (add-hook 'kill-buffer-hook #'s3-manager--cancel nil t)
  (add-hook 'kill-buffer-query-functions #'s3-manager--confirm-kill nil t)
  (add-hook 'eldoc-documentation-functions #'s3-manager--eldoc-uri nil t)
  ;; So a key added to the mode map reaches Evil in buffers already open.
  (add-hook 'post-command-hook #'s3-manager--sync-evil-map nil t))


;;;; Killing

(defun s3-manager--confirm-kill ()
  "Ask before killing a buffer with operations running, and cancel them.
On `kill-buffer-query-functions': nil keeps the buffer."
  (or (null s3-manager--operations)
      (let ((one (null (cdr s3-manager--operations))))
        (when (yes-or-no-p
               (format "%s %s still running (%s).  Cancel %s and kill this buffer? "
                       (s3-manager--count (length s3-manager--operations)
                                          "S3 operation")
                       (if one "is" "are")
                       (s3-manager--operation-labels)
                       (if one "it" "them")))
          (s3-manager--cancel-operations)
          t))))


;;;; Cancelling

(defun s3-manager--cancel-operations ()
  "Interrupt this buffer's operations, and settle up once all have ended.
Return nil when nothing is running."
  (when-let* ((running s3-manager--operations))
    (let* ((buffer (current-buffer))
           (profile s3-manager--profile)
           (count (length running))
           (left count))
      (dolist (proc running)
        (s3-manager--interrupt
         proc (lambda ()
                (when (zerop (setq left (1- left)))
                  (s3-manager--cancelled buffer profile count)))))
      t)))

(defun s3-manager--cancelled (buffer profile count)
  "Settle up after COUNT operations from BUFFER under PROFILE were cancelled.
Anything may have been half written, so the whole profile's cache goes."
  ;; Purged before any reload, or one listing's reload would read another's stale page.
  (s3-manager--cache-purge-profile profile)
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq s3-manager--batch-progress nil)))
  ;; Every listing: a cancelled copy or move changed its destination too.
  (dolist (other (buffer-list))
    (when (and (provided-mode-derived-p (buffer-local-value 'major-mode other)
                                        's3-manager-mode)
               (equal (buffer-local-value 's3-manager--profile other) profile))
      (with-current-buffer other (s3-manager--reload))))
  (message "S3: cancelled %s" (s3-manager--count count "operation")))


;;;; Guards

(defun s3-manager--ensure-s3-buffer ()
  "Signal a `user-error' outside an S3 Manager buffer."
  (unless (derived-mode-p 's3-manager-mode)
    (user-error "Not an S3 Manager buffer")))

(defun s3-manager--ensure-object-listing ()
  "Signal a `user-error' unless this buffer is showing a bucket's objects."
  (unless s3-manager--bucket
    (user-error "%s" (substitute-command-keys
                      "Not an object listing; \\[s3-manager-open] a bucket first"))))


;;;; Finding listing buffers

(defun s3-manager--object-listing-p (buffer)
  "Return non-nil when BUFFER is showing the objects in a bucket."
  (buffer-local-value 's3-manager--bucket buffer))

(defun s3-manager--do-listings (profile bucket prefix function &optional beneath)
  "Call FUNCTION with no arguments in each buffer showing PREFIX.
PREFIX is the one in BUCKET under PROFILE.  With BENEATH non-nil, also in
each buffer showing something under PREFIX.

Buffers are matched by what they are showing rather than looked up by
`s3-manager--buffer-name': the name is derived from the profile and
bucket, so the lookup would be wrong for any listing held in a buffer
this package did not create."
  (dolist (buffer (buffer-list))
    (when (and (buffer-live-p buffer)
               (provided-mode-derived-p (buffer-local-value 'major-mode buffer)
                                        's3-manager-mode)
               (equal (buffer-local-value 's3-manager--profile buffer) profile)
               (equal (buffer-local-value 's3-manager--bucket buffer) bucket)
               (let ((shown (buffer-local-value 's3-manager--prefix buffer)))
                 (if beneath
                     (string-prefix-p prefix shown)
                   (equal shown prefix))))
      (with-current-buffer buffer (funcall function)))))


;;;; Refreshing after a write

(defun s3-manager--ancestor-steps (key)
  "Return (PREFIX . CHILD) from KEY's own parent up to the bucket root.
CHILD is what appears in, or vanishes from, PREFIX at that level.

Every level, not just the immediate parent: S3 has no directories, so
writing a/b/c.txt brings `c.txt' into a/b/, `b/' into a/ and `a/' into
the bucket root.  Caught live -- a copy into backup/src/ left the
listing above backup/ showing no `backup/' at all."
  (let ((child key) (steps nil) (done nil))
    (while (not done)
      (let ((prefix (s3-manager--parent-prefix child)))
        (push (cons prefix child) steps)
        (setq done (string-empty-p prefix)
              child prefix)))
    (nreverse steps)))

(defun s3-manager--key-targets (bucket key)
  "Return the (BUCKET PREFIX CHILD) triples for KEY's ancestors in BUCKET.
The empty KEY, the bucket root, has none."
  (unless (string-empty-p key)
    (mapcar (lambda (step) (list bucket (car step) (cdr step)))
            (s3-manager--ancestor-steps key))))

(defun s3-manager--refresh-listing (profile bucket prefix key)
  "Re-read any listing of PREFIX in BUCKET under PROFILE, point on KEY.
Does nothing when none is on screen: the cache entry has already gone,
so the next visit re-reads."
  (s3-manager--do-listings profile bucket prefix
                           (lambda () (s3-manager--reload nil key))))

(defun s3-manager--forget-marks (profile bucket prefix keys)
  "Drop the marks on KEYS in any listing of PREFIX in BUCKET under PROFILE.
Either kind: the general mark as well as the deletion flag.

A moved or deleted object is gone but its mark is keyed by name and
outlives it, so something later created at the old key would inherit a
mark the user never set -- one `x' would act on."
  (s3-manager--do-listings
   profile bucket prefix
   (lambda ()
     (when s3-manager--marks
       (dolist (key keys)
         (remhash key s3-manager--marks)))
     ;; The count in the header names what a command would act on, so it has
     ;; to follow a mark dropped on the object's behalf.
     (s3-manager--update-header-line))))

(defun s3-manager--forget-marks-beneath (profile bucket prefix)
  "Drop every mark in any listing at or beneath PREFIX in BUCKET under PROFILE."
  (s3-manager--do-listings
   profile bucket prefix
   (lambda ()
     (when s3-manager--marks
       (clrhash s3-manager--marks))
     (s3-manager--update-header-line))
   t))

(defun s3-manager--refresh-targets (profile targets)
  "Drop and re-read PROFILE's TARGETS, each listing at most once.
Caches go first and reloads second, or a reload would re-cache a listing
that is about to be dropped."
  (let ((seen nil))
    (dolist (target targets)
      (let ((where (cons (nth 0 target) (nth 1 target))))
        (unless (member where seen)
          (push where seen)
          (s3-manager--cache-invalidate
           (s3-manager--cache-key-for profile (nth 0 target) (nth 1 target)))
          (s3-manager--refresh-listing profile (nth 0 target) (nth 1 target)
                                       (nth 2 target)))))))

(defun s3-manager--refresh-subtree (profile bucket prefix)
  "Drop and re-read PROFILE's listings at and beneath PREFIX in BUCKET."
  (s3-manager--cache-purge profile bucket prefix)
  (s3-manager--do-listings profile bucket prefix #'s3-manager--reload t))


;;;; Bucket listing

(defconst s3-manager--bucket-list-format
  [("Created" 12 t) ("Name" 63 t)]
  "Column layout for the bucket list.
Ordered like `s3-manager--object-list-format', for the same reason: a
bucket name may run to 63 characters and would misalign the date.
`Created' is ISO-8601, so it sorts correctly as a string.")

(defun s3-manager--row-key (id)
  "Return the S3 key, or bucket name, of the row whose id is ID."
  ;; Bucket-list ids are bare strings.
  (if (s3-manager-entry-p id) (s3-manager-entry-key id) id))

(defun s3-manager--row-key-at (position)
  "Return the key of the row at POSITION, or nil."
  (when-let* ((id (tabulated-list-get-id position)))
    (s3-manager--row-key id)))

(defun s3-manager--listed-keys (&optional wanted)
  "Return a table of the keys in `tabulated-list-entries'.
With WANTED, a list, hold only those, which spares hashing a large listing."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (row tabulated-list-entries table)
      (let ((key (s3-manager--row-key (car row))))
        (when (or (null wanted) (member key wanted))
          (puthash key t table))))))

(defun s3-manager--row-survives-p (keys)
  "Return non-nil when the row at point has its key in the table KEYS."
  (when-let* ((id (tabulated-list-get-id)))
    (gethash (s3-manager--row-key id) keys)))

(defun s3-manager--surviving-spot (position keys)
  "Return (KEY . COLUMN) for the row that point at POSITION should follow.
That is its own row if KEYS has it, else the next one below, else above."
  (save-excursion
    (goto-char position)
    (let ((column (current-column)))
      (forward-line 0)
      ;; A line with no id, short of the end, is the column titles.
      (when (or (tabulated-list-get-id) (eobp))
        (let ((start (point)))
          (while (not (or (eobp) (s3-manager--row-survives-p keys)))
            (forward-line 1))
          (when (eobp)
            (goto-char start)
            (while (and (not (s3-manager--row-survives-p keys))
                        (zerop (forward-line -1))))))
        (when (s3-manager--row-survives-p keys)
          (cons (s3-manager--row-key (tabulated-list-get-id)) column))))))

(defun s3-manager--row-positions (spots)
  "Return a table from each key in SPOTS to its row's position, in one pass."
  (let ((positions (make-hash-table :test #'equal))
        (missing 0))
    (dolist (spot spots)
      (when spot (puthash (car spot) nil positions)))
    (setq missing (hash-table-count positions))
    (save-excursion
      (goto-char (point-min))
      (while (and (> missing 0) (not (eobp)))
        (when-let* ((id (tabulated-list-get-id))
                    (key (s3-manager--row-key id)))
          ;; The default t skips keys nobody wants.
          (unless (gethash key positions t)
            (puthash key (point) positions)
            (setq missing (1- missing))))
        (forward-line 1)))
    positions))

(defun s3-manager--goto-first-entry ()
  "Put point on the first entry, or at `point-min' in an empty listing."
  (goto-char (point-min))
  (while (and (not (eobp)) (not (tabulated-list-get-id)))
    (forward-line 1))
  (when (eobp) (goto-char (point-min))))

(defun s3-manager--print-list ()
  "Print the list, then place point in the buffer and every window showing it.
The row asked for wins; otherwise each keeps its own row, or a neighbour."
  (let* ((target s3-manager--restore-target)
         (key s3-manager--restore-key)
         (windows (get-buffer-window-list nil nil t))
         ;; nil stands for the buffer's own point, and comes last so it sticks.
         (places (append windows (list nil)))
         (old-rows (and (not s3-manager--rows-stale) (< (point-min) (point-max))))
         (position (lambda (window) (if window (window-point window) (point))))
         (own (and old-rows (not target)
                   (mapcar (lambda (window)
                             (s3-manager--row-key-at (funcall position window)))
                           places)))
         (keys (and (not target) (or key old-rows)
                    (s3-manager--listed-keys (delq nil (cons key (copy-sequence own))))))
         (asked (or target (and key (gethash key keys))))
         (spots (when (and old-rows (not asked))
                  ;; A neighbour is only needed once some row has gone.
                  (unless (cl-every (lambda (row) (and row (gethash row keys))) own)
                    (setq keys (s3-manager--listed-keys)))
                  (mapcar (lambda (window)
                            (s3-manager--surviving-spot
                             (funcall position window) keys))
                          places))))
    (setq s3-manager--restore-target nil
          s3-manager--restore-key nil)
    (tabulated-list-print)
    (setq s3-manager--rows-stale nil)
    (cond
     (asked
      (if target
          (s3-manager--goto-entry target)
        (s3-manager--goto-key key))
      (dolist (window windows)
        (set-window-point window (point))))
     (t
      (let ((positions (s3-manager--row-positions spots)))
        (dolist (window places)
          (let* ((spot (pop spots))
                 (position (and spot (gethash (car spot) positions))))
            (if (not position)
                (s3-manager--goto-first-entry)
              (goto-char position)
              (move-to-column (cdr spot))))
          (when window
            (set-window-point window (point)))))))))

(defun s3-manager--bucket-rows (buckets)
  "Return the `tabulated-list-entries' for BUCKETS of a `list-buckets' response."
  (mapcar (lambda (bucket)
            (let ((name (alist-get 'Name bucket)))
              ;; The bucket name is the entry id: what every command
              ;; here needs, and stable across a re-sort.
              (list name
                    (vector (s3-manager--format-date
                             (alist-get 'CreationDate bucket))
                            name))))
          buckets))

(defun s3-manager--render-buckets (response)
  "Render the `s3api list-buckets' RESPONSE into the current buffer."
  (let ((buckets (alist-get 'Buckets response)))
    (setq s3-manager--next-token nil
          tabulated-list-entries (s3-manager--bucket-rows buckets))
    (s3-manager--cache-put (s3-manager--cache-key) nil nil 1 buckets))
  (s3-manager--set-status nil)
  (s3-manager--print-list)
  (s3-manager--update-header-line))

(defun s3-manager--reload (&optional target key)
  "Re-fetch whatever the current buffer is showing.
TARGET, when given, is the entry to put point on once it arrives.  KEY
is the same request for a row whose entry cannot be synthesized in
advance; TARGET wins when both are given."
  (s3-manager--ensure-s3-buffer)
  ;; Also advances the generation, so a response already on its way is dropped
  ;; rather than rendered over the newer one.
  (s3-manager--cancel)
  ;; Both set unconditionally, so the newest reload owns the slots and an
  ;; earlier request cannot fire on this listing.
  (setq s3-manager--restore-target target
        s3-manager--restore-key key)
  (let ((page (s3-manager--cache-get (s3-manager--cache-key))))
    (if page
        (s3-manager--install-page page)
      (s3-manager--set-status 'loading)
      (s3-manager--fetch-listing))))

(defun s3-manager--install-page (page)
  "Render a cached PAGE without touching the network."
  (setq s3-manager--entries (s3-manager-page-entries page)
        s3-manager--next-token (s3-manager-page-next-token page)
        s3-manager--pages (s3-manager-page-pages page)
        tabulated-list-entries
        (if s3-manager--bucket
            (mapcar #'s3-manager--entry-row s3-manager--entries)
          (s3-manager--bucket-rows (s3-manager-page-buckets page))))
  (s3-manager--set-status nil)
  (s3-manager--print-list)
  (s3-manager--update-header-line))

(defun s3-manager--fetch-listing ()
  "Issue the request for whatever the current buffer is showing."
  (if s3-manager--bucket
      (s3-manager--fetch-pages s3-manager--pages nil nil)
    (s3-manager--aws-async
     (s3-manager--s3api-args "list-buckets" nil)
     :profile s3-manager--profile
     :buffer (current-buffer)
     :generation s3-manager--generation
     :register t
     :name "s3-buckets"
     :on-success #'s3-manager--render-buckets
     :on-error (lambda (err)
                 (s3-manager--listing-failed err "list-buckets")))))

(defun s3-manager--listing-failed (err context)
  "Report ERR from the listing request named CONTEXT."
  ;; A failed listing must not leave another prefix's rows up.
  (when s3-manager--rows-stale
    (tabulated-list-print)
    (setq s3-manager--rows-stale nil))
  (s3-manager--set-status 'error)
  (s3-manager--report-error err context))

(defun s3-manager--fetch-pages (total token append &optional pages)
  "Fetch up to TOTAL pages of objects from TOKEN, then render them at once.
With APPEND, add them to what is shown.  PAGES holds the entries of those
already fetched, newest first."
  (s3-manager--aws-async
   (s3-manager--list-objects-args token)
   :profile s3-manager--profile
   :buffer (current-buffer)
   ;; Every step is registered and guarded, so leaving stops the chain.
   :generation s3-manager--generation
   :register t
   :name (if append "s3-objects-more" "s3-objects")
   :on-success
   (lambda (response)
     (let* ((pages (cons (s3-manager--entries-from-listing response
                                                           s3-manager--prefix)
                         pages))
            (done (length pages))
            (next (alist-get 'NextContinuationToken response)))
       ;; Not on a reload, which would hide the outcome of the write before it.
       (when (and append (> total 1))
         (message "S3: loaded %d of %d pages" done total))
       (if (and next (< done total))
           (s3-manager--fetch-pages total next append pages)
         (s3-manager--render-pages pages next append))))
   :on-error
   (lambda (err)
     ;; TOKEN resumes after the last good page.
     (when pages
       (s3-manager--render-pages pages token append))
     (s3-manager--listing-failed err "list-objects-v2"))))

(defun s3-manager--revert (&optional _ignore-auto _noconfirm _preserve-modes)
  "Re-fetch the listing.  The `revert-buffer-function' for this mode.
Accepts and ignores the three arguments `revert-buffer' supplies."
  (s3-manager--cache-invalidate (s3-manager--cache-key))
  (s3-manager--reload))

(defun s3-manager-refresh (&optional whole-bucket)
  "Re-read the current listing from S3, bypassing the cache.
`g' means \"I do not trust what I see\", so this prefix's cached copy goes
first.  With a prefix argument WHOLE-BUCKET, drop every cached prefix of
the bucket."
  (interactive "P")
  (s3-manager--ensure-s3-buffer)
  (if whole-bucket
      (let ((n (s3-manager--cache-purge s3-manager--profile
                                        s3-manager--bucket)))
        (message "S3: dropped %s" (s3-manager--count n "cached listing")))
    (s3-manager--cache-invalidate (s3-manager--cache-key)))
  (s3-manager--reload))

(defun s3-manager-load-more (&optional count)
  "Fetch the next COUNT pages of the current listing and append them.
COUNT is the numeric prefix argument; nil or below 1 means one page."
  (interactive "p")
  (s3-manager--ensure-s3-buffer)
  (unless s3-manager--bucket
    (user-error "The bucket list is never paginated"))
  (when (eq s3-manager--status 'loading)
    (user-error "Still loading"))
  (unless s3-manager--next-token
    (user-error "%s" (if (eq s3-manager--status 'error)
                         (substitute-command-keys
                          "Listing failed; \\[s3-manager-refresh] retries")
                       (substitute-command-keys
                        "Listing is already complete; \\[s3-manager-create-directory] creates a folder"))))
  ;; Left over from a failed reload; `+' keeps point where it is.
  (setq s3-manager--restore-target nil
        s3-manager--restore-key nil)
  ;; Not `s3-manager--cancel': there is nothing worth killing.
  (s3-manager--set-status 'loading)
  (s3-manager--fetch-pages (max 1 (or count 1)) s3-manager--next-token t))

(defun s3-manager--bucket-buffer (profile &optional target)
  "Return a bucket-list buffer for PROFILE, with a fetch under way.
TARGET, when given, is the bucket name to put point on once it lands."
  (let ((buffer (get-buffer-create (s3-manager--buffer-name profile))))
    (with-current-buffer buffer
      (unless (derived-mode-p 's3-manager-mode)
        (s3-manager-mode))
      (setq s3-manager--profile profile
            s3-manager--bucket nil
            s3-manager--prefix "")
      (setq tabulated-list-format s3-manager--bucket-list-format)
      (unless tabulated-list-sort-key
        (setq tabulated-list-sort-key '("Name" . nil)))
      (tabulated-list-init-header)
      (s3-manager--reload target))
    buffer))

;;;; Object listing

(defface s3-manager-directory
  '((t :inherit font-lock-function-name-face))
  "Face for prefixes, which stand in for directories, in an S3 listing."
  :group 's3-manager)

(defconst s3-manager--object-list-format
  [("Size" 10 s3-manager--sort-by-size :right-align t)
   ("Modified (UTC)" 20 s3-manager--sort-by-time)
   ("Name" 44 s3-manager--sort-by-name)]
  "Column layout for the object browser.
Name last because `tabulated-list' does not truncate: a name wider than
its column pushes everything after it out of alignment, and S3 keys are
often long.  With the fixed-width columns first it can only run off the
right-hand end.")

(defun s3-manager--directory-rank (entry)
  "Return a sort rank for ENTRY placing directories before objects."
  (if (eq (s3-manager-entry-type entry) 'directory) 0 1))

(defun s3-manager--sort-by (a b accessor predicate)
  "Order rows A and B by ACCESSOR under PREDICATE, directories first.
A and B are whole `tabulated-list-entries' elements, but only their ids
are read: the displayed strings sort wrongly -- \"9 B\" comes after
\"1.8 GiB\" lexicographically.

Directories lead regardless of the column's sort direction: reversing a
column swaps the arguments `tabulated-list-mode' calls this with, which
would otherwise reverse the directory ranking along with everything
else, so the ranking counters that swap whenever it decides the order."
  (let* ((ea (car a))
         (eb (car b))
         (ra (s3-manager--directory-rank ea))
         (rb (s3-manager--directory-rank eb)))
    (if (/= ra rb)
        (if (cdr tabulated-list-sort-key) (> ra rb) (< ra rb))
      (funcall predicate (funcall accessor ea) (funcall accessor eb)))))

(defun s3-manager--sort-by-name (a b)
  "Order rows A and B by name, directories first."
  (s3-manager--sort-by a b #'s3-manager-entry-display-name #'string<))

(defun s3-manager--sort-by-size (a b)
  "Order rows A and B by size, directories first."
  (s3-manager--sort-by a b
                       (lambda (entry) (or (s3-manager-entry-size entry) -1))
                       #'<))

(defun s3-manager--sort-by-time (a b)
  "Order rows A and B by modification time, directories first.
The timestamps are ISO-8601, so they order correctly as strings."
  (s3-manager--sort-by a b
                       (lambda (entry)
                         (or (s3-manager-entry-last-modified entry) ""))
                       #'string<))

(defun s3-manager--entry-row (entry)
  "Return the `tabulated-list-entries' element for ENTRY."
  (let ((directory (eq (s3-manager-entry-type entry) 'directory)))
    (list entry
          (vector (if directory "-" (s3-manager--format-size
                                     (s3-manager-entry-size entry)))
                  (if directory "-" (s3-manager--format-datetime
                                     (s3-manager-entry-last-modified entry)))
                  (if directory
                      (propertize (s3-manager-entry-display-name entry)
                                  'face 's3-manager-directory)
                    (s3-manager-entry-display-name entry))))))

(defun s3-manager--goto-entry (id)
  "Put point on the row whose id is `equal' to ID, else on the first entry."
  (goto-char (point-min))
  (let ((found nil))
    (while (and (not found) (not (eobp)))
      (if (equal id (tabulated-list-get-id))
          (setq found t)
        (forward-line 1)))
    (unless found (s3-manager--goto-first-entry))))

(defun s3-manager--goto-key (key)
  "Put point on the row whose entry has KEY, or leave point alone.
No first-entry fallback, unlike `s3-manager--goto-entry': a key absent
from a truncated listing is ordinary, and jumping to the top is worse."
  (let ((found nil))
    (save-excursion
      (goto-char (point-min))
      (while (and (not found) (not (eobp)))
        (let ((id (tabulated-list-get-id)))
          ;; Bucket-list ids are bare strings.
          (if (and (s3-manager-entry-p id)
                   (equal key (s3-manager-entry-key id)))
              (setq found (point))
            (forward-line 1)))))
    (when found (goto-char found))))

(defun s3-manager--render-objects (response &optional append)
  "Render a `list-objects-v2' RESPONSE into the current buffer.
With APPEND, add to what is already shown instead of replacing it."
  (s3-manager--render-pages
   (list (s3-manager--entries-from-listing response s3-manager--prefix))
   ;; S3's own cursor, present exactly when IsTruncated is true.
   (alist-get 'NextContinuationToken response)
   append))

(defun s3-manager--render-pages (pages token append)
  "Show PAGES, lists of entries newest first, with TOKEN to resume from.
With APPEND, add them to what is already shown."
  (let* ((count (length pages))
         (new (mapcan #'identity (reverse pages))))
    (setq s3-manager--entries (if append (append s3-manager--entries new) new)
          s3-manager--pages (if append (+ s3-manager--pages count) count)
          s3-manager--next-token token))
  (setq tabulated-list-entries
        (mapcar #'s3-manager--entry-row s3-manager--entries))
  ;; Token included, so returning to a partly-loaded prefix resumes rather
  ;; than starting over.
  (s3-manager--cache-put (s3-manager--cache-key)
                         s3-manager--entries
                         s3-manager--next-token
                         s3-manager--pages)
  (s3-manager--set-status nil)
  (s3-manager--print-list)
  (s3-manager--update-header-line))

(defun s3-manager--list-objects-args (&optional continuation-token)
  "Return the service arguments listing the current bucket and prefix.
CONTINUATION-TOKEN, when given, resumes a truncated listing.

`--no-paginate' makes one invocation exactly one S3 request.  See
`s3-manager-page-size' for why `--max-items' cannot replace MaxKeys."
  (s3-manager--s3api-args
   "list-objects-v2"
   `((Bucket . ,s3-manager--bucket)
     ;; Omitted at the bucket root: an empty prefix says nothing.
     ,@(unless (string-empty-p s3-manager--prefix)
         `((Prefix . ,s3-manager--prefix)))
     (Delimiter . "/")
     (MaxKeys . ,s3-manager-page-size)
     ,@(when continuation-token
         `((ContinuationToken . ,continuation-token))))
   "--no-paginate"))


;;;; Navigation

(defun s3-manager--object-buffer (profile bucket prefix &optional target)
  "Return a buffer browsing BUCKET at PREFIX for PROFILE, fetching now.
TARGET, when given, is the entry to put point on once the listing lands."
  (let ((buffer (get-buffer-create (s3-manager--buffer-name profile bucket))))
    (with-current-buffer buffer
      (unless (derived-mode-p 's3-manager-mode)
        (s3-manager-mode))
      (setq s3-manager--profile profile
            s3-manager--bucket bucket)
      (s3-manager--set-prefix prefix)
      (setq tabulated-list-format s3-manager--object-list-format)
      ;; Newest first.
      (unless tabulated-list-sort-key
        (setq tabulated-list-sort-key '("Modified (UTC)" . t)))
      (tabulated-list-init-header)
      (s3-manager--reload target))
    buffer))

(defun s3-manager-open ()
  "Enter the directory at point, or open the bucket at point."
  (interactive)
  (let ((id (s3-manager--entry-at-point)))
    (cond
     ;; In the bucket list the id is the bucket name.
     ((null s3-manager--bucket)
      (pop-to-buffer-same-window (s3-manager--object-buffer s3-manager--profile id "")))
     ((eq (s3-manager-entry-type id) 'directory)
      ;; So `s3-manager-up' can put point back on this row rather than at the
      ;; top of the parent listing.
      (push (cons s3-manager--prefix id) s3-manager--history)
      (s3-manager--set-prefix (s3-manager-entry-key id))
      (s3-manager--reload))
     (t
      (s3-manager-view)))))

(defun s3-manager-beginning-of-listing (&optional count)
  "Move to the first row of the listing, or to line COUNT.
Bound to `gg', and takes a count as Evil's own does, so `5gg' still goes
to line 5.

Without a count it does not go to line 1, which is what makes
`beginning-of-buffer' wrong here: the column names are a real line in
the buffer with no entry behind them, and every command in this map
refuses such a row."
  (interactive "P")
  (if (null count)
      (s3-manager--goto-first-entry)
    (goto-char (point-min))
    (forward-line (1- (prefix-numeric-value count)))))

(defun s3-manager-up ()
  "Move to the parent prefix, or back to the bucket list."
  (interactive)
  (s3-manager--ensure-s3-buffer)
  (cond
   ((null s3-manager--bucket)
    (user-error "Already at the bucket list"))
   ((string-empty-p s3-manager--prefix)
    (let ((bucket s3-manager--bucket))
      (pop-to-buffer-same-window (s3-manager--bucket-buffer s3-manager--profile bucket))))
   (t
    (let* ((parent (s3-manager--parent-prefix s3-manager--prefix))
           (remembered (and (equal (caar s3-manager--history) parent)
                            (cdr (pop s3-manager--history))))
           ;; Arriving by any route but descending -- a refresh in the child,
           ;; say -- leaves no history, so synthesize the entry.  Structural
           ;; `equal' is what makes it match the real row.
           (target (or remembered
                       (s3-manager--directory-entry s3-manager--prefix
                                                    parent))))
      (s3-manager--set-prefix parent)
      (s3-manager--reload target)))))


;;;; Marks
;;
;; The hash table is authoritative, not the characters in the buffer:
;; `tabulated-list-print' erases everything and its UPDATE argument leaves
;; *stale* tags on unchanged rows.  Marks are keyed by S3 key so they survive
;; a re-sort, and live outside the entry struct because that struct is an
;; entry id compared with `equal'.

(defun s3-manager--put-tag (mark &optional advance)
  "Write MARK, a character or nil, in the padding column.
With ADVANCE, move down a line afterwards.  The one place that knows how
a mark renders."
  (tabulated-list-put-tag (if mark (char-to-string mark) "") advance))

(defun s3-manager--print-row (id cols)
  "Print the row for ID and COLS, then its mark.
The `tabulated-list-printer', so every repaint path keeps the marks."
  (let ((start (point)))
    (tabulated-list-print-entry id cols)
    ;; Bucket-list ids are plain strings and carry no mark.
    (when-let* (((s3-manager-entry-p id))
                (mark (gethash (s3-manager-entry-key id) s3-manager--marks)))
      (save-excursion
        (goto-char start)
        (s3-manager--put-tag mark)))))

(defun s3-manager--entries-marked (mark)
  "Return the objects carrying MARK, in listing order.
Directories are filtered out rather than merely never marked: a
zero-byte object whose key ends in a slash appears in `Contents' as well
as `CommonPrefixes', so the table can hold one."
  (seq-filter (lambda (entry)
                (and (eq (s3-manager-entry-type entry) 'object)
                     (eql mark (gethash (s3-manager-entry-key entry)
                                        s3-manager--marks))))
              s3-manager--entries))

(defun s3-manager--marked-keys ()
  "Return the S3 keys flagged for deletion, in listing order.
No fallback to point, unlike `s3-manager--marked-entries': `x' commits
to what was flagged, so an unflagged listing must refuse rather than
delete the row the cursor happens to be on."
  (mapcar #'s3-manager-entry-key
          (s3-manager--entries-marked s3-manager--delete-char)))

(defun s3-manager--marked-entries ()
  "Return the marked objects, or the entry at point when none are marked.
`dired-get-marked-files' fallback, which is what lets one key mean both
\"act on these\" and \"act on this\".  What is at point comes back
whatever it is, a prefix included."
  (or (s3-manager--entries-marked s3-manager--mark-char)
      (list (s3-manager--entry-at-point))))

(defun s3-manager--clear-marks ()
  "Forget every mark in this buffer.
Called whenever the prefix changes: carrying marks into another listing
would leave invisible ones that `x' would still act on."
  (when s3-manager--marks (clrhash s3-manager--marks))
  (s3-manager--update-header-line))

(defun s3-manager--set-prefix (prefix)
  "Show PREFIX in this buffer, discarding what belonged to the old one."
  (unless (equal prefix s3-manager--prefix)
    (s3-manager--clear-marks)
    ;; The buffer is not erased: old rows stay readable while loading.
    (setq s3-manager--entries nil
          s3-manager--next-token nil
          s3-manager--pages 1
          tabulated-list-entries nil
          s3-manager--rows-stale t))
  (setq s3-manager--prefix prefix))

(defun s3-manager--markable-entry-at-point ()
  "Return the object at point, refusing anything that cannot be marked."
  (let ((entry (s3-manager--entry-at-point)))
    (unless (s3-manager-entry-p entry)
      (user-error "Marks apply to objects, not buckets"))
    (unless (eq (s3-manager-entry-type entry) 'object)
      (user-error
       "%s" (substitute-command-keys
             "Prefixes cannot be marked; commands act on the prefix at point")))
    entry))

(defun s3-manager--mark-hint (mark count)
  "Return the echo-area hint after COUNT objects carry MARK.
The operation a general mark feeds is named *afterwards*, so the keys
that name one have to be said out loud.  `substitute-command-keys', not
the characters spelled out, so a user who has rebound any of them --
which under Evil a global prefix can force for `m' -- is told their own."
  (substitute-command-keys
   (if (eql mark s3-manager--delete-char)
       (format "%d flagged -- \\[s3-manager-execute] deletes, \\[s3-manager-unmark] unmarks"
               count)
     (format (concat "%d marked -- \\[s3-manager-copy] to the other window,"
                     " \\[s3-manager-copy-to] copy, \\[s3-manager-rename] move,"
                     " \\[s3-manager-unmark] unmarks")
             count))))

(defun s3-manager--mark (mark)
  "Give the object at point MARK, then move down."
  (let ((entry (s3-manager--markable-entry-at-point)))
    (puthash (s3-manager-entry-key entry) mark s3-manager--marks)
    (s3-manager--put-tag mark t)
    (s3-manager--update-header-line)
    (message "S3: %s"
             (s3-manager--mark-hint
              mark (length (s3-manager--entries-marked mark))))))

(defun s3-manager-mark ()
  "Mark the object at point, then move down.
The transfer commands act on this mark; `s3-manager-execute' does not."
  (interactive)
  (s3-manager--mark s3-manager--mark-char))

(defun s3-manager-mark-delete ()
  "Flag the object at point for deletion, then move down."
  (interactive)
  (s3-manager--mark s3-manager--delete-char))

(defun s3-manager-unmark ()
  "Remove whichever mark the object at point carries, then move down."
  (interactive)
  (let ((entry (s3-manager--entry-at-point)))
    (when (s3-manager-entry-p entry)
      (remhash (s3-manager-entry-key entry) s3-manager--marks))
    (s3-manager--put-tag nil t)
    (s3-manager--update-header-line)))

(defun s3-manager-unmark-all ()
  "Remove every mark in this buffer."
  (interactive)
  (s3-manager--clear-marks)
  (save-excursion
    (goto-char (point-min))
    (while (not (eobp))
      (s3-manager--put-tag nil)
      (forward-line 1)))
  (message "S3: marks cleared"))

(defun s3-manager--entry-at-point ()
  "Return the entry on the current line, or signal a `user-error'.
The only supported way to obtain one: a placeholder row carries a nil
id, and every command must refuse it."
  (when (and s3-manager--rows-stale (eq s3-manager--status 'loading))
    (user-error "Still loading"))
  (or (and (not s3-manager--rows-stale) (tabulated-list-get-id))
      (user-error "No S3 entry on this line")))

(provide 's3-manager-ui)

;;; s3-manager-ui.el ends here
