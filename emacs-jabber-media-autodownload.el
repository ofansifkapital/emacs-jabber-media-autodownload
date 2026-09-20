;;; emacs-jabber-media-autodownload.el --- auto-save jabber.el media attachments  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  OfansifKapital

;; Author: OfansifKapital <ofansifkapital@riseup.net>
;; Maintainer: OfansifKapital <ofansifkapital@riseup.net>
;; Package-Requires: ((emacs "29.1"))
;; URL: https://codeberg.org/ofansifkapital/jabber-media-autodownload
;; Keywords: comm

;; This file is not part of GNU Emacs or jabber.el.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;;; Commentary:

;; External companion package for jabber.el: automatically save media
;; file attachments to a local directory so they survive server-side
;; archive flushing and link rot.
;;
;; Attachments are collected from jabber.el's SQLite history, not from
;; the chat display path: `jabber:x:oob' URLs recorded for both live
;; and MAM-archived messages (this is what gateways such as slidge
;; stamp on every attachment) and OMEMO `aesgcm://' links, which only
;; exist in message bodies.  Each message is stored in the history
;; database with the time it was sent (the MAM archive timestamp for
;; catch-up messages, the time of receipt otherwise), so download
;; naming and deduplication never depend on when the message reached a
;; buffer or on the local timezone.
;;
;; Files follow Denote's file-naming scheme (Protesilaos Stavrou,
;; denote.el): "<identifier>==<signature>--<title>".  The identifier
;; is the message's stored UTC timestamp, the signature is a short
;; hash of the URL, and the title is the attachment's base name, e.g.
;; "20260416T071417==2f4a9c8d--photo.jpg".  The name is a pure
;; function of (URL, timestamp), which makes "file already exists" the
;; whole deduplication story: sweeping again never refetches or
;; overwrites, and the download directory lists chronologically.
;;
;; Safety: only http/https/aesgcm URLs are fetched (and aesgcm:// URLs
;; are converted to their https transport by jabber.el before any
;; network access); responses larger than
;; `jabber-media-autodownload-max-bytes' are discarded; a partially
;; downloaded file is written under a temporary name and renamed into
;; place only when complete, so a crash can never leave a half-written
;; file at the destination.
;;
;; Commands:
;;   `jabber-media-autodownload-sweep' - download pending attachments now.
;;
;; When `jabber-media-autodownload-mode' is enabled, a sweep runs
;; after every MAM catch-up completes.

;;; Code:

(require 'url-queue)
(require 'url-parse)

(defconst jabber-media-autodownload--aesgcm-url-re
  "aesgcm://[^ \t\n<>\"#]+#\\(?:[[:xdigit:]]\\{88\\}\\|[[:xdigit:]]\\{96\\}\\)\\'"
  "Regexp matching aesgcm:// URLs with 88 or 96-hex-char fragment.")

(defvar jabber-chat--aesgcm-url-re)     ; jabber-chat.el, when loaded
(defvar jabber-db-path)                 ; jabber-db.el
(defvar jabber-db--connection)          ; jabber-db.el
(defvar jabber-mam-sync-complete-functions) ; jabber-mam.el

(declare-function jabber-db-ensure-open "jabber-db" ())
(declare-function jabber-chat--parse-aesgcm-url "jabber-chat" (url))
(declare-function jabber-chat--download-aesgcm "jabber-chat" (url dest key iv))

(defgroup jabber-media-autodownload nil
  "Automatically save jabber.el media attachments to a local directory."
  :group 'jabber)

(defcustom jabber-media-autodownload-window 30
  "How many days of history a sweep looks back at.
Do not keep it shorter than your server-side MAM retention
period, and connect at least once per retention period so the
sweep can save attachments before the server flushes them."
  :type 'natnum
  :group 'jabber)

(defcustom jabber-media-autodownload-directory
  (locate-user-emacs-file "jabber/media/")
  "Directory where automatically saved attachments are written."
  :type 'directory
  :group 'jabber)

(defcustom jabber-media-autodownload-max-bytes (* 50 1024 1024)
  "Maximum size of a downloaded attachment, in bytes.
Responses larger than this are discarded; nil disables the limit."
  :type '(choice (natnum :tag "Maximum bytes")
                 (const :tag "Unlimited" nil))
  :group 'jabber)

;;; Pure helpers

(defun jabber-media-autodownload--url-basename (url)
  "Return a safe file name component derived from URL."
  (let* ((path (or (url-filename (url-generic-parse-url url)) "/"))
         (name (file-name-nondirectory path))
         (name (replace-regexp-in-string "[?#].*\\'" "" name))
         (name (replace-regexp-in-string "[/\\\r\n\t[:cntrl:]]" "_" name)))
    (if (string-empty-p name) "attachment" name)))

(defun jabber-media-autodownload--filename (url timestamp)
  "Return the local file name for URL archived at TIMESTAMP.
TIMESTAMP is a unix epoch integer: the message's timestamp as
recorded in the history database, i.e. when the message was sent,
not when it reached a buffer.  The name follows Denote's
file-naming scheme: the identifier is that UTC timestamp, the
signature is a short hash of URL, and the title is the
attachment's base name.  The name is deterministic, so repeated
sweeps land on the same file name and existing files are never
refetched or overwritten."
  (format "%s==%s--%s"
          (format-time-string "%Y%m%dT%H%M%S" timestamp t)
          (substring (secure-hash 'sha1 url) 0 8)
          (jabber-media-autodownload--url-basename url)))

(defun jabber-media-autodownload--aesgcm-url-re ()
  "Return the aesgcm URL regexp, preferring jabber.el's own."
  (if (and (boundp 'jabber-chat--aesgcm-url-re)
           (stringp jabber-chat--aesgcm-url-re))
      jabber-chat--aesgcm-url-re
    jabber-media-autodownload--aesgcm-url-re))

;;; Attachment collection

(defun jabber-media-autodownload--pending (db cutoff)
  "Return attachments stored after CUTOFF in DB.
Returns a list of (URL . TIMESTAMP) cons cells.  URLs are
deduplicated, keeping the timestamp of the earliest stored message
carrying the URL; the query orders rows by timestamp so out-of-
order inserts cannot change the selection.  Sources are the
`jabber:x:oob' entries recorded for live and MAM-archived messages,
and `aesgcm://' URLs, which only appear in message bodies."
  (let ((seen (make-hash-table :test #'equal))
        result)
    (dolist (row (sqlite-select
                  db
                  "SELECT o.url, m.timestamp \
FROM message_oob o JOIN message m ON o.message_id = m.id \
WHERE m.timestamp >= ? ORDER BY m.timestamp, o.id"
                  (list cutoff)))
      (let ((url (nth 0 row)))
        (when (and url (not (gethash url seen)))
          (puthash url t seen)
          (push (cons url (nth 1 row)) result))))
    (dolist (row (sqlite-select
                  db
                  "SELECT body, timestamp FROM message \
WHERE body LIKE '%aesgcm://%' AND timestamp >= ? ORDER BY timestamp"
                  (list cutoff)))
      (let ((body (nth 0 row))
            (timestamp (nth 1 row))
            (pos 0))
        (while (and body
                    (string-match (jabber-media-autodownload--aesgcm-url-re)
                                  body pos))
          (let ((url (match-string-no-properties 0 body)))
            (when (not (gethash url seen))
              (puthash url t seen)
              (push (cons url timestamp) result)))
          (setq pos (match-end 0)))))
    (nreverse result)))

;;; Downloading

(defvar jabber-media-autodownload--in-flight
  (make-hash-table :test #'equal)
  "Destinations with a download currently in flight.
Prevents two sweeps from queueing the same file; the entry is
removed when the download finishes or fails.")

(defun jabber-media-autodownload--write-callback (status dest)
  "Write the response body of the current buffer to DEST.
STATUS follows `url-retrieve' conventions.  Failures are reported
and left to a later sweep to retry.  The file is completed by
renaming a temporary file, so an interrupted download never leaves
a truncated file at DEST."
  (let ((url-buffer (current-buffer)))
    (unwind-protect
        (if (plist-get status :error)
            (message "jabber-media-autodownload: failed %s: %s"
                     dest (plist-get status :error))
          (goto-char (point-min))
          (if (re-search-forward "\r?\n\r?\n" nil t)
              (let ((coding-system-for-write 'no-conversion)
                    (body (buffer-substring-no-properties
                           (point) (point-max))))
                (if (and jabber-media-autodownload-max-bytes
                         (> (string-bytes body)
                            jabber-media-autodownload-max-bytes))
                    (message "jabber-media-autodownload: discarded %s (over %d bytes)"
                             dest jabber-media-autodownload-max-bytes)
                  (let ((tmp (make-temp-file
                              (concat dest ".part"))))
                    (with-temp-file tmp
                      (set-buffer-multibyte nil)
                      (insert body))
                    (rename-file tmp dest t))
                  (message "jabber-media-autodownload: saved %s" dest)))
            (message "jabber-media-autodownload: no response body for %s"
                     dest)))
      (remhash dest jabber-media-autodownload--in-flight)
      (when (buffer-live-p url-buffer)
        (kill-buffer url-buffer)))))

(defun jabber-media-autodownload--download (url dest)
  "Download URL to DEST.
`aesgcm://' URLs are fetched via their HTTPS transport and
decrypted; other URLs are fetched through `url-queue', which
throttles bulk catch-up downloads.  Existing files and downloads
already in flight are never touched."
  (unless (or (file-exists-p dest)
              (gethash dest jabber-media-autodownload--in-flight))
    (puthash dest t jabber-media-autodownload--in-flight)
    (condition-case err
        (if-let* (((string-prefix-p "aesgcm://" url))
                  (parsed (progn (require 'jabber-chat)
                                 (jabber-chat--parse-aesgcm-url url))))
            (progn
              (require 'jabber-omemo)
              (jabber-chat--download-aesgcm (plist-get parsed :https-url) dest
                                            (plist-get parsed :key)
                                            (plist-get parsed :iv)))
          (url-queue-retrieve url #'jabber-media-autodownload--write-callback
                              (list dest) 'silent 'inhibit-cookies))
      (error (remhash dest jabber-media-autodownload--in-flight)
             (message "jabber-media-autodownload: failed %s: %s"
                      dest (error-message-string err))))))

;;; Sweeping

;;;###autoload
(defun jabber-media-autodownload-sweep ()
  "Save media attachments received within the sweep window.
Collects attachments stored in the last
`jabber-media-autodownload-window' days and downloads the ones
whose deterministic destination file does not exist yet."
  (interactive)
  (unless (and (fboundp 'jabber-db-ensure-open)
               (boundp 'jabber-db-path) (stringp jabber-db-path)
               (file-exists-p jabber-db-path))
    (user-error "No jabber.el history database available"))
  (let* ((cutoff (- (floor (float-time))
                    (* 86400 jabber-media-autodownload-window)))
         (directory (file-name-as-directory
                     (or jabber-media-autodownload-directory
                         default-directory)))
         (db (progn
               (require 'jabber-db)
               (jabber-db-ensure-open)))
         (queued 0))
    (make-directory directory 'parents)
    (dolist (entry (jabber-media-autodownload--pending db cutoff))
      (let* ((url (car entry))
             (dest (expand-file-name
                    (jabber-media-autodownload--filename
                     url (cdr entry))
                    directory)))
        (unless (or (file-exists-p dest)
                    (gethash dest jabber-media-autodownload--in-flight))
          (cl-incf queued)
          (jabber-media-autodownload--download url dest))))
    (if (zerop queued)
        (message "jabber-media-autodownload: nothing to download")
      (message "jabber-media-autodownload: queued %d download(s)" queued))
    queued))

(defun jabber-media-autodownload--on-sync-complete (_peers)
  "Sweep after MAM catch-up completes.  PEERS is ignored."
  (when (and (boundp 'jabber-media-autodownload-mode)
             jabber-media-autodownload-mode)
    (ignore-errors (jabber-media-autodownload-sweep))))

;;; Mode

(defvar jabber-media-autodownload-mode nil
  "Non-nil when automatic saving of jabber.el media is active.
Toggle with the function `jabber-media-autodownload-mode'.")

(defun jabber-media-autodownload-mode (&optional arg)
  "Toggle automatic saving of jabber.el media attachments.
Enable with a positive ARG, disable with zero or negative, toggle
interactively.  When enabled, a sweep runs after every MAM
catch-up completes."
  (interactive "P")
  (setq jabber-media-autodownload-mode
        (if arg (> (prefix-numeric-value arg) 0)
          (not jabber-media-autodownload-mode)))
  (cond
   (jabber-media-autodownload-mode
    (require 'jabber-mam)
    (add-hook 'jabber-mam-sync-complete-functions
              #'jabber-media-autodownload--on-sync-complete))
   (t
    (remove-hook 'jabber-mam-sync-complete-functions
                 #'jabber-media-autodownload--on-sync-complete))))

(provide 'jabber-media-autodownload)
;;; emacs-jabber-media-autodownload.el ends here
