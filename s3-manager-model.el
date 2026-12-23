;;; s3-manager-model.el --- Entries and the listing cache  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Minh Nguyen

;; Author: Minh Nguyen <nqminhuit@gmail.com>
;; URL: https://github.com/nqminhuit/s3-manager.el

;; This file is not part of GNU Emacs.
;; Part of s3-manager.el.  GPL-3.0-or-later; see LICENSE.

;;; Commentary:

;; Entries and the listing cache.  `s3-manager-entry' instances double as
;; `tabulated-list' ids compared with `equal', so every slot must be a pure
;; function of the S3 response.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 's3-manager-core)

;;;; Data model

(cl-defstruct (s3-manager-entry (:constructor s3-manager-entry--create)
                                (:copier nil))
  "One row of an S3 listing: a prefix or an object.

IMPORTANT: instances are `tabulated-list' entry ids, compared with
`equal'.  Never add mutable state -- a mark, a progress figure, a fetch
timestamp -- because changing a slot changes the entry's identity and
point restoration across a refresh silently stops working.  Marks live
in a separate table for this reason.

`s3-manager-up' synthesizes a directory entry and relies on it comparing
`equal' to the real one, so directory entries leave SIZE, LAST-MODIFIED
and STORAGE-CLASS nil."
  type            ; `directory' or `object'
  key             ; full S3 key; a directory's key ends in "/"
  display-name    ; KEY with the parent prefix removed
  size            ; integer bytes, or nil for a directory
  last-modified   ; ISO-8601 string, or nil for a directory
  storage-class)  ; string, or nil

(defun s3-manager--directory-entry (key prefix)
  "Return a directory entry for KEY as displayed under PREFIX.
Used both when parsing a listing and when synthesizing the entry to put
point on after moving up a level; the two must stay identical, since
they are compared with `equal'."
  (s3-manager-entry--create
   :type 'directory
   :key key
   :display-name (s3-manager--strip-prefix key prefix)))

(defun s3-manager--entries-from-listing (response prefix)
  "Convert a `list-objects-v2' RESPONSE taken at PREFIX into entries.
`CommonPrefixes' and `Contents' are absent rather than empty when they
do not apply, so neither key may be assumed to exist."
  (append
   (mapcar (lambda (common)
             (s3-manager--directory-entry (alist-get 'Prefix common) prefix))
           (alist-get 'CommonPrefixes response))
   (mapcar
    (lambda (object)
      (s3-manager-entry--create
       :type 'object
       :key (alist-get 'Key object)
       :display-name (s3-manager--strip-prefix (alist-get 'Key object) prefix)
       :size (alist-get 'Size object)
       :last-modified (alist-get 'LastModified object)
       :storage-class (alist-get 'StorageClass object)))
    ;; A zero-byte "directory marker" object -- created by the S3 console and
    ;; by several S3-compatible servers -- has a key equal to the prefix
    ;; itself.  Left in, every directory shows a phantom blank-named file.
    (seq-remove (lambda (object) (equal (alist-get 'Key object) prefix))
                (alist-get 'Contents response)))))


;;;; Listing cache
;;
;; Keyed on the resolved endpoint as well as the profile: the same bucket name
;; on MinIO and on AWS are different buckets.
;;
;; Invalidation is explicit only.  A listing that disagrees with itself
;; depending on wall-clock time is worse than one stale until asked, and `g'
;; is one keystroke.

(cl-defstruct (s3-manager-page (:constructor s3-manager-page--create)
                               (:copier nil))
  "A cached listing: what was listed, and where it stopped."
  entries       ; list of `s3-manager-entry', nil for a bucket list
  buckets       ; `Buckets' of a `list-buckets' response, else nil
  next-token    ; continuation token, or nil when the listing is complete
  pages         ; number of pages loaded
  time)         ; `float-time' of caching; orders eviction, never expires

(defvar s3-manager--cache (make-hash-table :test #'equal)
  "Maps (PROFILE ENDPOINT BUCKET PREFIX) to a `s3-manager-page'.
Global rather than buffer-local, so quitting a listing and coming back
is instant.")

(defun s3-manager--cache-key-for (profile bucket prefix)
  "Return the cache key for PREFIX in BUCKET under PROFILE.
The shape lives here alone, so a listing cached from one buffer is found
from another -- which a copy's destination needs."
  (list profile (s3-manager--endpoint-for profile) bucket prefix))

(defun s3-manager--cache-key (&optional prefix)
  "Return the cache key for this buffer, at PREFIX if given."
  (s3-manager--cache-key-for s3-manager--profile
                             s3-manager--bucket
                             (or prefix s3-manager--prefix)))

(defun s3-manager--cache-get (key)
  "Return the cached page for KEY, or nil."
  (gethash key s3-manager--cache))

(defun s3-manager--page-rows-count (page)
  "Return the number of rows PAGE renders to."
  (+ (length (s3-manager-page-entries page))
     (length (s3-manager-page-buckets page))))

(defun s3-manager--cache-evict (keep)
  "Drop the oldest cached pages, never KEEP, until both caps hold."
  (let ((rows 0))
    (maphash (lambda (_key page)
               (setq rows (+ rows (s3-manager--page-rows-count page))))
             s3-manager--cache)
    (while (and (> (hash-table-count s3-manager--cache) 1)
                (or (> (hash-table-count s3-manager--cache)
                       s3-manager-cache-max-entries)
                    (> rows s3-manager-cache-max-rows)))
      (let ((oldest nil) (oldest-page nil))
        (maphash (lambda (key page)
                   (when (and (not (equal key keep))
                              (or (null oldest-page)
                                  (< (s3-manager-page-time page)
                                     (s3-manager-page-time oldest-page))))
                     (setq oldest key oldest-page page)))
                 s3-manager--cache)
        (setq rows (- rows (s3-manager--page-rows-count oldest-page)))
        (remhash oldest s3-manager--cache)))))

(defun s3-manager--cache-put (key entries next-token &optional pages buckets)
  "Cache ENTRIES, NEXT-TOKEN, PAGES loaded and BUCKETS under KEY."
  (puthash key (s3-manager-page--create :entries entries
                                        :buckets buckets
                                        :next-token next-token
                                        :pages (or pages 1)
                                        :time (float-time))
           s3-manager--cache)
  (s3-manager--cache-evict key))

(defun s3-manager--cache-invalidate (key)
  "Forget the cached listing for KEY."
  (remhash key s3-manager--cache))

(defun s3-manager--cache-drop (predicate)
  "Forget every cached listing whose key satisfies PREDICATE.  Return the count.
Keys are collected before removal: `remhash' during `maphash' is not
documented as safe."
  (let ((doomed nil))
    (maphash (lambda (key _page)
               (when (funcall predicate key) (push key doomed)))
             s3-manager--cache)
    (mapc (lambda (key) (remhash key s3-manager--cache)) doomed)
    (length doomed)))

(defun s3-manager--cache-purge-profile (profile)
  "Forget every cached listing belonging to PROFILE.  Return the count."
  (s3-manager--cache-drop (lambda (key) (equal (nth 0 key) profile))))

(defun s3-manager--cache-purge (profile bucket &optional prefix)
  "Forget cached listings for BUCKET under PROFILE.
With PREFIX, forget only that prefix and everything beneath it.  Return
the number of entries dropped."
  (let ((endpoint (s3-manager--endpoint-for profile)))
    (s3-manager--cache-drop
     (lambda (key)
       (and (equal (nth 0 key) profile)
            (equal (nth 1 key) endpoint)
            (equal (nth 2 key) bucket)
            (or (null prefix) (string-prefix-p prefix (nth 3 key))))))))

;;;###autoload
(defun s3-manager-clear-cache ()
  "Forget every cached S3 listing."
  (interactive)
  (let ((n (hash-table-count s3-manager--cache)))
    (clrhash s3-manager--cache)
    (message "S3: cleared %s" (s3-manager--count n "cached listing"))))

(provide 's3-manager-model)

;;; s3-manager-model.el ends here
