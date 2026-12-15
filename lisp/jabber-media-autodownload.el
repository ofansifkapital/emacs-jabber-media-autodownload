;;; jabber-media-autodownload.el --- auto-save jabber.el media attachments  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  OfansifKapital

;; Author: OfansifKapital <ofansifkapital@riseup.net>
;; Maintainer: OfansifKapital <ofansifkapital@riseup.net>
;; Package-Requires: ((emacs "29.1"))
;; URL: https://github.com/ofansifkapital/emacs-jabber-media-autodownload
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
;; overwrites, and the download directory lists chronologically.  A
;; title that would push the name past
;; `jabber-media-autodownload-max-file-name-length' bytes is cut from
;; its end (the extension is kept), so an attachment with a long name
;; is saved instead of failing on every sweep.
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
  "aesgcm://[^ \t\n<>\"#]+#\\(?:[[:xdigit:]]\\{88\\}\\|[[:xdigit:]]\\{96\\}\\)\\b"
  "Regexp matching aesgcm:// URLs with 88 or 96-hex-char fragment.
Kept in sync with jabber.el's `jabber-chat--aesgcm-url-re' (the
word boundary, not end-of-string: attachment URLs usually appear
in the middle of a message body).")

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

(defcustom jabber-media-autodownload-max-file-name-length 255
  "Longest file name this package writes, in bytes.
Set it to the download directory's per-name limit (NAME_MAX):
255 on ext4, XFS, Btrfs, tmpfs, APFS and NTFS; smaller on some
encrypted or network file systems.  A title that would make a
name longer is cut from its end, keeping its extension; the
timestamp and signature are never shortened."
  :type 'natnum
  :group 'jabber)

(defcustom jabber-media-autodownload-interval 15
  "Minutes between automatic sweeps while the mode is enabled.
Sweeps are cheap: they read the local history database and skip
files that already exist.  nil disables the periodic sweep."
  :type '(choice (natnum :tag "Minutes")
                 (const :tag "Off" nil))
  :group 'jabber)

(defcustom jabber-media-autodownload-trusted-hosts nil
  "Hosts whose body URLs are harvested as attachments.
Gateway loops (e.g. a Signal message you sent arriving back
through slidgnal) and some storage paths record the attachment
URL only in the message body, without OOB metadata.  When a
message body contains an http(s) URL whose host matches one of
these entries (a domain suffix, so \"example.onion\" matches
\"signal.example.onion\"), it is collected like an OOB
attachment.  Keep this list narrow: only hosts you control."
  :type '(repeat (string :tag "Host suffix"))
  :group 'jabber)

;;; Pure helpers

(defun jabber-media-autodownload--url-basename (url)
  "Return a safe file name component derived from URL."
  (let* ((path (or (url-filename (url-generic-parse-url url)) "/"))
         (name (file-name-nondirectory path))
         (name (replace-regexp-in-string "[?#].*\\'" "" name))
         (name (replace-regexp-in-string "[/\\\r\n\t[:cntrl:]]" "_" name)))
    (if (string-empty-p name) "attachment" name)))

(defconst jabber-media-autodownload--temp-name-overhead
  (+ (length ".part") 6)
  "Bytes the temporary download name adds to the destination name.
The temporary file is created by `make-temp-file' from the
destination name plus \".part\", and `make-temp-file' appends a
six-character random string (Emacs 29 and 30).  The title budget
reserves these bytes, so the temporary name fits the file system
limit exactly as the final name does.")

(defun jabber-media-autodownload--cut-title (title budget)
  "Return TITLE cut from its end to at most BUDGET bytes.
The cut falls on a character boundary: BUDGET counts bytes
\(`string-bytes'), and a multibyte character is never split.
Titles keep their URL percent-encoding, so a cut landing inside an
escape (\"Searc%2\") drops that incomplete escape as well."
  (let ((end (length title)))
    (while (> (string-bytes (substring title 0 end)) budget)
      (setq end (1- end)))
    (if (= end (length title))
        title
      (replace-regexp-in-string "%[0-9a-f]?\\'" "" (substring title 0 end)))))

(defun jabber-media-autodownload--fit-title (title budget)
  "Return TITLE cut from its end to at most BUDGET bytes.
TITLE is left alone when it already fits.  Otherwise its extension
is kept whole and the cut comes from the end of the stem, so
viewers that go by the extension (image types Emacs has no magic
bytes for, such as AVIF; `xdg-open') still recognise the file.  An
extension that does not fit the budget is not kept."
  (if (<= (string-bytes title) budget)
      title
    (let* ((extension (file-name-extension title))
           (stem-length (- (length title) (length extension)
                           (if extension 1 0)))
           (extension-bytes (if extension (1+ (string-bytes extension)) 0)))
      (if (or (not extension) (>= extension-bytes budget))
          (jabber-media-autodownload--cut-title title budget)
        (concat (jabber-media-autodownload--cut-title
                 (substring title 0 stem-length)
                 (- budget extension-bytes))
                (substring title stem-length))))))

(defun jabber-media-autodownload--filename (url timestamp)
  "Return the local file name for URL archived at TIMESTAMP.
TIMESTAMP is a unix epoch integer: the message's timestamp as
recorded in the history database, i.e. when the message was sent,
not when it reached a buffer.  The name follows Denote's
file-naming scheme: the identifier is that UTC timestamp, the
signature is a short hash of URL, and the title is the
attachment's base name, cut from its end when the whole name
would exceed `jabber-media-autodownload-max-file-name-length'
bytes.  The name is deterministic, so repeated sweeps land on the
same file name and existing files are never refetched or
overwritten."
  (let* ((prefix (format "%s==%s--"
                         (format-time-string "%Y%m%dT%H%M%S" timestamp t)
                         (substring (secure-hash 'sha1 url) 0 8)))
         (budget (max 0 (- jabber-media-autodownload-max-file-name-length
                           (string-bytes prefix)
                           jabber-media-autodownload--temp-name-overhead))))
    (concat prefix
            (jabber-media-autodownload--fit-title
             (jabber-media-autodownload--url-basename url)
             budget))))

(defun jabber-media-autodownload--aesgcm-url-re ()
  "Return the aesgcm URL regexp, preferring jabber.el's own."
  (if (and (boundp 'jabber-chat--aesgcm-url-re)
           (stringp jabber-chat--aesgcm-url-re))
      jabber-chat--aesgcm-url-re
    jabber-media-autodownload--aesgcm-url-re))

(defun jabber-media-autodownload--host-trusted-p (host)
  "Return non-nil when HOST matches a trusted host suffix.
See `jabber-media-autodownload-trusted-hosts'."
  (and (stringp host)
       (cl-some (lambda (suffix)
                  (and (string-suffix-p suffix host)
                       (or (string-empty-p (substring host
                                                      0 (- (length host)
                                                           (length suffix))))
                           (eq (aref host (- (length host) (length suffix) 1))
                               ?.))))
                jabber-media-autodownload-trusted-hosts)))

(defconst jabber-media-autodownload--body-url-re
  "https?://[^ \t\n<>\"#]+"
  "Regexp for http(s) URLs in message bodies.")

(defun jabber-media-autodownload--body-urls (body)
  "Return trusted http(s) URLs found in BODY, in order."
  (let (urls)
    (when body
      (let ((pos 0))
        (while (string-match jabber-media-autodownload--body-url-re body pos)
          ;; Capture the match bounds immediately: url-generic-parse-url
          ;; and the host checks below run their own regexp matches,
          ;; which clobber the global match data.
          (let* ((end (match-end 0))
                 (url (match-string-no-properties 0 body))
                 (host (url-host (url-generic-parse-url url))))
            (when (jabber-media-autodownload--host-trusted-p host)
              (cl-pushnew url urls :test #'equal))
            (setq pos end))))
      (nreverse urls))))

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
    ;; Gateway loops and some storage paths (e.g. carbon copies) record
    ;; the attachment URL only in the body, without OOB metadata; harvest
    ;; body URLs on trusted hosts.
    (when jabber-media-autodownload-trusted-hosts
      (dolist (row (sqlite-select
                    db
                    "SELECT body, timestamp FROM message \
WHERE (body LIKE '%http://%' OR body LIKE '%https://%') \
AND timestamp >= ? ORDER BY timestamp"
                    (list cutoff)))
        (let ((timestamp (nth 1 row)))
          (dolist (url (jabber-media-autodownload--body-urls (nth 0 row)))
            (when (not (gethash url seen))
              (puthash url t seen)
              (push (cons url timestamp) result))))))
    (nreverse result)))

;;; Downloading

(defvar jabber-media-autodownload--in-flight
  (make-hash-table :test #'equal)
  "Destinations with a download currently in flight.
Prevents two sweeps from queueing the same file; the entry is
removed when the download finishes or fails.")

;;; URL safety

(defconst jabber-media-autodownload--forbidden-host-re
  (concat "\\`\\(?:"
          "localhost"                          ; loopback name
          "\\|.*\\.localhost"                  ; *.localhost
          "\\|127\\.[0-9]+\\.[0-9]+\\.[0-9]+"  ; IPv4 loopback
          "\\|0\\.0\\.0\\.0"
          "\\|::1"                             ; IPv6 loopback (bare or bracketed)
          "\\|\\[::1\\]"
          "\\|10\\.[0-9]+\\.[0-9]+\\.[0-9]+"   ; RFC1918 private
          "\\|192\\.168\\.[0-9]+\\.[0-9]+"
          "\\|172\\.\\(1[6-9]\\|2[0-9]\\|3[01]\\)\\.[0-9]+\\.[0-9]+"
          "\\|169\\.254\\.[0-9]+\\.[0-9]+"     ; link-local
          "\\|\\[?fe80"                        ; IPv6 link-local (bracketed or not)
          "\\)")
  "Hosts this package must not make network requests to.
Matched against the downcased host at admission (before any
connection) and again against the downcased host of the FINAL
post-redirect URL, so a hostile server cannot redirect an
innocent attachment fetch onto the local network.  Note this
filters hostnames only; a hostname outside these patterns that
resolves to a private address is still blocked by the post-fetch
check refusing what actually arrived.")

(defun jabber-media-autodownload--url-allowed-p (url)
  "Return non-nil when URL may be fetched.
http and https are fetched directly; `aesgcm://' URLs are
accepted here and converted to their https transport by
jabber.el's parser before any network access.  A sender can
attach arbitrary URLs to a message, and url.el also handles
schemes like `file:' that would read local files, so everything
else is refused.  Hosts resolving to loopback or private network
addresses are refused at admission and again at the completed
fetch."
  (let* ((parsed (url-generic-parse-url url))
         (type (url-type parsed))
         (host (url-host parsed)))
    (and (member type '("http" "https" "aesgcm"))
         host (not (string-empty-p host))
         (or (equal type "aesgcm")
             (not (string-match-p
                   jabber-media-autodownload--forbidden-host-re
                   (downcase host)))))))

(defun jabber-media-autodownload--url-final-allowed-p (url)
  "Check the FINAL URL of a completed fetch (post-redirect).
URL is a parsed url struct from `url-current-object'.  Refuses
non-http(s) schemes and loopback/private hosts, which a hostile
server could otherwise reach by redirecting an innocent-looking
attachment URL."
  (let* ((type (and (url-p url) (url-type url)))
         (host (and (url-p url) (url-host url))))
    (and (member type '("http" "https"))
         host (not (string-empty-p host))
         (not (string-match-p
               jabber-media-autodownload--forbidden-host-re
               (downcase host))))))

(defun jabber-media-autodownload--write-callback (status dest)
  "Write the response body of the current buffer to DEST.
STATUS follows `url-retrieve' conventions.  Failures are reported
and left to a later sweep to retry.  The file is completed by
renaming a temporary file, so an interrupted download never leaves
a truncated file at DEST; the temporary file is removed even when
the rename fails.  The FINAL URL of the fetch (after any
redirects) is re-validated: a hostile server must not be able to
redirect an attachment fetch onto a local or private host, and a
`file:' redirect must never be written to disk."
  (let ((url-buffer (current-buffer))
        tmp)
    (unwind-protect
        (cond
         ((plist-get status :error)
          (message "jabber-media-autodownload: failed %s: %s"
                   dest (plist-get status :error)))
         ((not (jabber-media-autodownload--url-final-allowed-p
                url-current-object))
          (message "jabber-media-autodownload: refused %s (redirected to forbidden URL %S)"
                   dest (and (url-p url-current-object)
                             (url-recreate-url url-current-object))))
         (t
          (goto-char (point-min))
          (if (re-search-forward "\r?\n\r?\n" nil t)
              (let ((coding-system-for-write 'no-conversion)
                    (body-bytes (- (point-max) (point))))
                (if (and jabber-media-autodownload-max-bytes
                         (> body-bytes jabber-media-autodownload-max-bytes))
                    (message "jabber-media-autodownload: discarded %s (over %d bytes)"
                             dest jabber-media-autodownload-max-bytes)
                  ;; Copy the body only after the size check, into a
                  ;; temporary file next to DEST, then rename: the
                  ;; rename is atomic within the filesystem, so DEST is
                  ;; never seen half-written; the temporary file is
                  ;; removed on any failure path below.
                  (condition-case err
                      (progn
                        ;; Creating the temporary file is inside the
                        ;; handler too: a name the file system rejects
                        ;; must be reported, not signalled out of the
                        ;; process filter.
                        (setq tmp (make-temp-file (concat dest ".part")))
                        ;; Write directly from the response buffer; the
                        ;; buffer is already unibyte (raw bytes).  The
                        ;; temporary file is private to this download, so
                        ;; it is not locked: its lock name (".#" plus the
                        ;; file name) would be the one name past the limit.
                        (let ((create-lockfiles nil))
                          (write-region (point) (point-max) tmp nil 'silent))
                        (rename-file tmp dest t)
                        (setq tmp nil)
                        (message "jabber-media-autodownload: saved %s" dest))
                    (error
                     (when (and tmp (file-exists-p tmp))
                       (delete-file tmp))
                     (message "jabber-media-autodownload: failed %s: %s"
                              dest (error-message-string err))))))
            (message "jabber-media-autodownload: no response body for %s"
                     dest))))
      (when (and tmp (file-exists-p tmp))
        (ignore-errors (delete-file tmp)))
      (remhash dest jabber-media-autodownload--in-flight)
      (when (buffer-live-p url-buffer)
        (kill-buffer url-buffer)))))

(defun jabber-media-autodownload--download (url dest)
  "Download URL to DEST.
`aesgcm://' URLs are fetched via their HTTPS transport and
decrypted; other URLs are fetched through `url-queue', which
throttles bulk catch-up downloads.  Only http and https URLs are
accepted; anything else a sender attaches (e.g. `file:', which
url.el would happily serve from the local filesystem) is refused.
Existing files and downloads already in flight are never touched."
  (unless (or (file-exists-p dest)
              (gethash dest jabber-media-autodownload--in-flight))
    (if (not (jabber-media-autodownload--url-allowed-p url))
        (message "jabber-media-autodownload: refused %s (forbidden URL)"
                 url)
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
                        dest (error-message-string err)))))))

;;; Sweeping

(defun jabber-media-autodownload--existing-signatures (directory)
  "Return a hash set of URL signatures already saved in DIRECTORY.
A signature is the 8-hex-character field of a saved file's name;
checking it instead of the full file name keeps deduplication
stable when a stored timestamp is later corrected by MAM
reconciliation or when the naming scheme changes."
  (let ((sigs (make-hash-table :test #'equal)))
    (dolist (file (directory-files directory nil
                                   "\\`[0-9]\\{8\\}T[0-9]\\{6\\}==[0-9a-f]\\{8\\}--"))
      (when (string-match
              "\\`[0-9]\\{8\\}T[0-9]\\{6\\}==\\([0-9a-f]\\{8\\}\\)--" file)
        (puthash (match-string 1 file) t sigs)))
    sigs))

;;;###autoload
(defun jabber-media-autodownload-sweep ()
  "Save media attachments received within the sweep window.
Collects attachments stored in the last
`jabber-media-autodownload-window' days and downloads the ones
whose URL signature is not present in the download directory yet:
an attachment is skipped when a file with the same signature
exists under any timestamp, so filename drift (timestamp
corrections, naming changes) never causes refetches or duplicates."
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
    (let ((saved (jabber-media-autodownload--existing-signatures directory)))
      (dolist (entry (jabber-media-autodownload--pending db cutoff))
        (let* ((url (car entry))
               (signature (substring (secure-hash 'sha1 url) 0 8))
               (dest (expand-file-name
                      (jabber-media-autodownload--filename
                       url (cdr entry))
                      directory)))
          (unless (or (file-exists-p dest)
                      (gethash dest jabber-media-autodownload--in-flight)
                      (gethash signature saved))
            (cl-incf queued)
            (jabber-media-autodownload--download url dest)))))
    (if (zerop queued)
        (message "jabber-media-autodownload: nothing to download")
      (message "jabber-media-autodownload: queued %d download(s)" queued))
    queued))

(defun jabber-media-autodownload--on-sync-complete (_peers)
  "Sweep after MAM catch-up completes.  PEERS is ignored."
  (when (and (boundp 'jabber-media-autodownload-mode)
             jabber-media-autodownload-mode)
    (condition-case err
        (jabber-media-autodownload-sweep)
      (error (message "jabber-media-autodownload: sweep failed: %s"
                      (error-message-string err))))))

(defun jabber-media-autodownload--maybe-sweep ()
  "Run a sweep when the history database is available.
Called from the periodic timer; a missing database is not an
error here (jabber.el may simply not have connected yet), but
genuine sweep failures are reported."
  (when (and (boundp 'jabber-db-path) (stringp jabber-db-path)
             (file-exists-p jabber-db-path))
    (condition-case err
        (jabber-media-autodownload-sweep)
      (error (message "jabber-media-autodownload: sweep failed: %s"
                      (error-message-string err))))))

;;; Mode

(defvar jabber-media-autodownload-mode nil
  "Non-nil when automatic saving of jabber.el media is active.
Toggle with the function `jabber-media-autodownload-mode'.")

(defvar jabber-media-autodownload--timer nil
  "Periodic sweep timer, live while the mode is enabled.")

(defun jabber-media-autodownload-mode (&optional arg)
  "Toggle automatic saving of jabber.el media attachments.
Enable with a positive ARG, disable with zero or negative, toggle
interactively.  When enabled, a sweep runs after every MAM
catch-up completes and every `jabber-media-autodownload-interval'
minutes."
  (interactive "P")
  (setq jabber-media-autodownload-mode
        (if arg (> (prefix-numeric-value arg) 0)
          (not jabber-media-autodownload-mode)))
  (cond
   (jabber-media-autodownload-mode
    (require 'jabber-mam)
    (add-hook 'jabber-mam-sync-complete-functions
              #'jabber-media-autodownload--on-sync-complete)
    (when jabber-media-autodownload-interval
      (setq jabber-media-autodownload--timer
            (run-with-timer (* 60 jabber-media-autodownload-interval)
                            (* 60 jabber-media-autodownload-interval)
                            #'jabber-media-autodownload--maybe-sweep))))
   (t
    (when jabber-media-autodownload--timer
      (cancel-timer jabber-media-autodownload--timer)
      (setq jabber-media-autodownload--timer nil))
    (remove-hook 'jabber-mam-sync-complete-functions
                 #'jabber-media-autodownload--on-sync-complete))))

(provide 'jabber-media-autodownload)
;;; jabber-media-autodownload.el ends here
