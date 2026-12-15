;;; jabber-test-media-autodownload.el --- tests for emacs-jabber-media-autodownload  -*- coding: utf-8; lexical-binding: t; -*-

;;; Commentary:

;; Tests for the pure helpers (naming, sanitizing), the SQL collection
;; layer against a temporary jabber.el history database, the URL safety
;; gates, and the in-flight/atomic-write deduplication.  Network
;; effects are stubbed throughout.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'url-parse)
(require 'jabber-db)
;; The package file lives in ../lisp/ and provides the feature
;; jabber-media-autodownload; a plain require works via load-path
;; (the Makefile adds lisp/), and this explicit load keeps the test
;; runnable from any directory.
(load (expand-file-name "../lisp/jabber-media-autodownload.el"
                        (file-name-directory load-file-name)))
(require 'jabber-media-autodownload)

(defvar jabber-test-media--dir)
(defvar jabber-test-media--downloads)

(defmacro jabber-test-media-with-db (&rest body)
  "Run BODY with a fresh temporary jabber.el history database."
  (declare (indent 0) (debug t))
  `(let* ((jabber-test-media--dir (make-temp-file "jabber-media-test" t))
          (jabber-db-path
           (expand-file-name "test.sqlite" jabber-test-media--dir))
          (jabber-db--connection nil))
     (unwind-protect
         (progn
           (require 'jabber-db)
           (jabber-db-ensure-open)
           ,@body)
       (jabber-db-close)
       (when (file-directory-p jabber-test-media--dir)
         (delete-directory jabber-test-media--dir t)))))

(defmacro jabber-test-media-with-stubs (&rest body)
  "Run BODY with downloads stubbed to record destinations.
Recorded (URL . DEST) entries are collected in
`jabber-test-media--downloads'; the stub also writes the
destination file, mirroring what the real download completes with,
and the in-flight table is fresh."
  `(let ((jabber-test-media--downloads nil)
         (jabber-media-autodownload--in-flight
          (make-hash-table :test #'equal)))
     (cl-letf (((symbol-function 'jabber-media-autodownload--download)
                (lambda (url dest)
                  (make-directory (file-name-directory dest) 'parents)
                  (write-region "stub" nil dest nil 'silent)
                  (puthash dest t jabber-media-autodownload--in-flight)
                  (push (cons url dest)
                        jabber-test-media--downloads))))
       ,@body)))

;;; Naming

(ert-deftest jabber-test-media-filename-deterministic ()
  "The same URL and timestamp always map to the same file name."
  (let ((url "http://signal.example.onion:5280/files/message/uuid/photo.gif")
        (timestamp 1775922857))
    (should (equal (jabber-media-autodownload--filename url timestamp)
                   (jabber-media-autodownload--filename url timestamp)))))

(ert-deftest jabber-test-media-filename-composition ()
  "The file name is Denote style: <UTC timestamp>==<hash>--<basename>."
  (let* ((url "https://example.org/files/photo.jpg")
         (timestamp 1775922857)
         (expected (concat (format-time-string "%Y%m%dT%H%M%S" timestamp t)
                           "==d520f345--photo.jpg")))
    (should (equal (file-name-nondirectory
                    (jabber-media-autodownload--filename url timestamp))
                   expected))))

(ert-deftest jabber-test-media-filename-utc ()
  "The identifier is UTC, immune to the local timezone setting."
  (let* ((timestamp 1775922857)          ; 2026-04-11 15:54:17 UTC
         (name (jabber-media-autodownload--filename
                "https://example.org/files/photo.jpg" timestamp)))
    (should (string-prefix-p "20260411T155417==" name))))

(ert-deftest jabber-test-media-filename-collision ()
  "Different URLs stored in the same second get different signatures."
  (let* ((timestamp 1775922857)
         (name-1 (file-name-nondirectory
                  (jabber-media-autodownload--filename
                   "https://example.org/a/image.png" timestamp)))
         (name-2 (file-name-nondirectory
                  (jabber-media-autodownload--filename
                   "https://example.org/b/image.png" timestamp))))
    (should-not (equal name-1 name-2))
    ;; Same identifier and title; only the signature (hash) differs.
    (should (equal (substring name-1 0 15) (substring name-2 0 15)))
    (should-not (equal (substring name-1 16 24) (substring name-2 16 24)))))

(ert-deftest jabber-test-media-filename-denote-anchors ()
  "Delimiters appear exactly once, where the scheme puts them.
The signature field is pure hex, so it can never contain the
delimiters; extra delimiters inside the title are inert."
  (let* ((url "https://example.org/files/a==b--c.png")
         (name (file-name-nondirectory
                (jabber-media-autodownload--filename url 1775922857))))
    (should (string-match
             "\\`\\([0-9]\\{8\\}T[0-9]\\{6\\}\\)==\\([0-9a-f]\\{8\\}\\)--\\(.+\\)\\'"
             name))
    (should (equal (match-string 1 name)
                   (format-time-string "%Y%m%dT%H%M%S" 1775922857 t)))
    (should (equal (match-string 2 name) "d773b227"))))

(ert-deftest jabber-test-media-basename-strips-queries ()
  "Query strings and fragments are stripped from the base name."
  (dolist (url '("https://example.org/files/photo.jpg?v=2#frag"
                 "https://example.org/files/photo.jpg"
                 "https://example.org/files/photo.jpg?x=1"))
    (should (equal (file-name-nondirectory
                    (jabber-media-autodownload--filename url 0))
                   (format "%s==%s--photo.jpg"
                           (format-time-string "%Y%m%dT%H%M%S" 0 t)
                           (pcase url
                             ("https://example.org/files/photo.jpg?v=2#frag"
                              "1afcf9f9")
                             ("https://example.org/files/photo.jpg"
                              "d520f345")
                             ("https://example.org/files/photo.jpg?x=1"
                              "17f1c03c")))))))

(ert-deftest jabber-test-media-basename-empty ()
  "URLs without a file name component fall back to a fixed name."
  (should (equal (file-name-nondirectory
                  (jabber-media-autodownload--filename
                   "https://example.org/" 0))
                 (format "%s==166d9d91--attachment"
                         (format-time-string "%Y%m%dT%H%M%S" 0 t)))))

;;; Long file names

(defconst jabber-test-media-long-title
  "Screenshot%202026-12-01%20at%2010-20-37%20Quasi-polynomial%20quantum%20algorithms%20for%20integral%20lattices%20and%20module%20lattices%20of%20small%20rank%20over%20power-of-two%20cyclotomic%20rings%20-%20Google%20Search.avif"
  "The title of a real attachment whose name overflowed NAME_MAX.
It is 225 bytes: the destination name came to 252 bytes, but the
temporary name (destination + \".part\" + six random characters)
to 263, so `make-temp-file' failed and the download was retried
on every sweep.")

(defconst jabber-test-media-long-url
  (concat "https://example.org/" jabber-test-media-long-title))

(defun jabber-test-media--title-of (name)
  "Return the title part of the file NAME `--filename' produced."
  (substring name (+ 2 (string-match "--" name))))

(defun jabber-test-media--prefix-length (url)
  "Return the byte length of the timestamp==signature-- prefix for URL."
  (+ 2 (string-match "--" (jabber-media-autodownload--filename url 0))))

(defun jabber-test-media--title-budget (url)
  "Return the byte budget the title of URL gets under the limit."
  (- jabber-media-autodownload-max-file-name-length
     (jabber-test-media--prefix-length url)
     jabber-media-autodownload--temp-name-overhead))

(ert-deftest jabber-test-media-filename-long-title-cut ()
  "An over-long title is cut from its end; anchors and extension stay."
  (let* ((name (jabber-media-autodownload--filename jabber-test-media-long-url 0))
         (title (jabber-test-media--title-of name))
         (stem (file-name-sans-extension jabber-test-media-long-title)))
    ;; The Denote anchors are untouched.
    (should (string-match-p "\\`[0-9]\\{8\\}T[0-9]\\{6\\}==[0-9a-f]\\{8\\}--" name))
    ;; The cut comes from the end of the stem and the extension survives.
    (should (string-suffix-p ".avif" title))
    (should (string-prefix-p (substring title 0 -5) stem))
    ;; The cut landed inside "%20"; the incomplete escape is dropped.
    (should (string-suffix-p "Google.avif" title))
    (should (< (string-bytes title) (string-bytes jabber-test-media-long-title)))
    ;; The final name and the temporary name both fit the limit.
    (should (<= (string-bytes name)
                jabber-media-autodownload-max-file-name-length))
    (should (<= (+ (string-bytes name)
                   jabber-media-autodownload--temp-name-overhead)
                jabber-media-autodownload-max-file-name-length))))

(ert-deftest jabber-test-media-filename-boundary ()
  "A title that fits the budget exactly is kept whole; one byte more is cut."
  (let* ((budget (jabber-test-media--title-budget "https://example.org/x.png"))
         (fits (concat (make-string (- budget 4) ?a) ".png"))
         (over (concat (make-string (- budget 3) ?a) ".png")))
    (should (equal (jabber-test-media--title-of
                    (jabber-media-autodownload--filename
                     (concat "https://example.org/" fits) 0))
                   fits))
    (let ((title (jabber-test-media--title-of
                  (jabber-media-autodownload--filename
                   (concat "https://example.org/" over) 0))))
      (should (= (string-bytes title) budget))
      (should (string-suffix-p ".png" title)))))

(ert-deftest jabber-test-media-filename-no-extension ()
  "An over-long title without an extension is cut at the budget."
  (let* ((budget (jabber-test-media--title-budget "https://example.org/x"))
         (title (jabber-test-media--title-of
                 (jabber-media-autodownload--filename
                  (concat "https://example.org/" (make-string (+ budget 20) ?b))
                  0))))
    (should (= (string-bytes title) budget))))

(ert-deftest jabber-test-media-filename-cut-is-byte-exact ()
  "The cut counts bytes and never splits a multibyte character."
  (let* ((url (concat "https://example.org/" (make-string 150 ?é) ".png"))
         (budget (jabber-test-media--title-budget url))
         (title (jabber-test-media--title-of
                 (jabber-media-autodownload--filename url 0))))
    (should (> (string-bytes (jabber-media-autodownload--url-basename url))
               budget))
    (should (<= (string-bytes title) budget))
    ;; Within one character (two bytes) of the budget.
    (should (> (string-bytes title) (- budget 2)))
    (should (string-suffix-p ".png" title))
    ;; Every kept stem character is intact: a split would leave a raw byte.
    (should (cl-every (lambda (c) (eq c ?é)) (substring title 0 -4)))))

(ert-deftest jabber-test-media-cut-title ()
  "`--cut-title' is byte-exact and never splits a character."
  (should (equal (jabber-media-autodownload--cut-title "abcdef" 10)
                 "abcdef"))
  (should (equal (jabber-media-autodownload--cut-title "abcdef" 6)
                 "abcdef"))
  (should (equal (jabber-media-autodownload--cut-title "abcdef" 3)
                 "abc"))
  (should (equal (jabber-media-autodownload--cut-title "abcdef" 0)
                 ""))
  ;; "é" is two bytes and "€" three, "😀" four.
  (should (equal (jabber-media-autodownload--cut-title "xééé" 3) "xé"))
  (should (equal (jabber-media-autodownload--cut-title "xééé" 2) "x"))
  (should (equal (jabber-media-autodownload--cut-title "xééé" 1) "x"))
  (should (equal (jabber-media-autodownload--cut-title "€😀" 3) "€"))
  (should (equal (jabber-media-autodownload--cut-title "€😀" 4) "€"))
  (should (equal (jabber-media-autodownload--cut-title "€😀" 7) "€😀"))
  ;; An incomplete percent-escape at the cut is dropped.
  (should (equal (jabber-media-autodownload--cut-title "Searc%20x" 6) "Searc"))
  (should (equal (jabber-media-autodownload--cut-title "Searc%20x" 7) "Searc"))
  ;; A complete escape at the cut is kept, as is an uncut title.
  (should (equal (jabber-media-autodownload--cut-title "Searc%20x" 8) "Searc%20"))
  (should (equal (jabber-media-autodownload--cut-title "100%" 4) "100%"))
  (should (equal (jabber-media-autodownload--cut-title "100%" 3) "100")))

;;; Collection

(ert-deftest jabber-test-media-pending-oob ()
  "OOB entries are collected with their stored message timestamp."
  (jabber-test-media-with-db
    (let ((now (floor (float-time))))
      (jabber-db-store-message
       "me@example.org" "room@conference.example.org" "in" "groupchat"
       "here is the file" now nil nil nil nil
       (list (cons "http://matrix.example.onion:5280/files/image.png" nil)))
      (should (equal (jabber-media-autodownload--pending
                      jabber-db--connection (- now 60))
                     (list (cons "http://matrix.example.onion:5280/files/image.png"
                                 now)))))))

(ert-deftest jabber-test-media-pending-aesgcm ()
  "aesgcm:// URLs are collected from message bodies."
  (jabber-test-media-with-db
    (let ((now (floor (float-time)))
          (url (concat "aesgcm://share.example.onion:5281/file_share/uuid/image.avif#"
                       (make-string 88 ?a))))
      (jabber-db-store-message
       "me@example.org" "friend@example.org" "in" "chat"
       (format "encrypted file %s please" url) now)
      (should (equal (jabber-media-autodownload--pending
                      jabber-db--connection (- now 60))
                     (list (cons url now)))))))

(ert-deftest jabber-test-media-pending-dedupes ()
  "A URL stored twice is collected once, with the earliest timestamp."
  (jabber-test-media-with-db
    (let ((first (floor (float-time)))
          (second (+ 5 (floor (float-time))))
          (url "https://share.example.onion:5281/file_share/uuid/image.avif"))
      (jabber-db-store-message
       "me@example.org" "friend@example.org" "in" "chat" "one" first
       nil nil nil nil (list (cons url nil)))
      (jabber-db-store-message
       "me@example.org" "friend@example.org" "in" "chat" "two" second
       nil nil nil nil (list (cons url nil)))
      (should (equal (jabber-media-autodownload--pending
                      jabber-db--connection (- first 60))
                     (list (cons url first)))))))

(ert-deftest jabber-test-media-pending-out-of-order-insert ()
  "Out-of-order insertion cannot change which timestamp is selected.
Rows are ordered by timestamp in the query, so the earliest stored
timestamp wins regardless of the order rows were inserted."
  (jabber-test-media-with-db
    (let* ((early (- (floor (float-time)) 300))
           (late (floor (float-time)))
           (url "https://share.example.onion:5281/file_share/uuid/image.avif"))
      ;; Insert the LATER message first.
      (jabber-db-store-message
       "me@example.org" "friend@example.org" "in" "chat" "late" late
       nil nil nil nil (list (cons url nil)))
      (jabber-db-store-message
       "me@example.org" "friend@example.org" "in" "chat" "early" early
       nil nil nil nil (list (cons url nil)))
      (should (equal (jabber-media-autodownload--pending
                      jabber-db--connection (- early 60))
                     (list (cons url early)))))))

(ert-deftest jabber-test-media-pending-respects-cutoff ()
  "Messages older than the cutoff are not collected."
  (jabber-test-media-with-db
    (let ((old (- (floor (float-time)) (* 86400 90))))
      (jabber-db-store-message
       "me@example.org" "room@conference.example.org" "in" "groupchat"
       "old file" old nil nil nil nil
       (list (cons "https://example.org/files/old.png" nil)))
      (should-not (jabber-media-autodownload--pending
                   jabber-db--connection
                   (- (floor (float-time)) (* 86400 30)))))))

;;; Body harvesting (trusted hosts)

(ert-deftest jabber-test-media-host-trusted-p ()
  "Trusted host matching is by domain suffix on a dot boundary."
  (let ((jabber-media-autodownload-trusted-hosts '("example.onion")))
    (should (jabber-media-autodownload--host-trusted-p
             "example.onion"))                       ; the host itself
    (should (jabber-media-autodownload--host-trusted-p
             "signal.example.onion"))                ; a subdomain
    (should-not (jabber-media-autodownload--host-trusted-p
                 "notexample.onion"))                ; suffix, not domain
    (should-not (jabber-media-autodownload--host-trusted-p
                 "example.onion.evil.example"))))

(ert-deftest jabber-test-media-body-urls ()
  "Body harvesting extracts only trusted-host URLs."
  (let ((jabber-media-autodownload-trusted-hosts '("example.onion")))
    (should (equal (jabber-media-autodownload--body-urls
                    "look: http://signal.example.onion:5280/files/a/b/c.jpg end")
                   '("http://signal.example.onion:5280/files/a/b/c.jpg")))
    (should-not (jabber-media-autodownload--body-urls
                 "untrusted: https://example.org/files/photo.jpg"))
    (should (equal (jabber-media-autodownload--body-urls
                    "two: http://share.example.onion:5281/f/a.png and
http://signal.example.onion:5280/files/m/d.jpg")
                   '("http://share.example.onion:5281/f/a.png"
                     "http://signal.example.onion:5280/files/m/d.jpg")))
    (should-not (jabber-media-autodownload--body-urls nil))))

(ert-deftest jabber-test-media-pending-body-harvest ()
  "Body URLs on trusted hosts are collected without OOB metadata.
This covers gateway-looped sends and carbon-path storage, which
record the URL only in the body."
  (jabber-test-media-with-db
    (let ((jabber-media-autodownload-trusted-hosts '("example.onion"))
          (now (floor (float-time)))
          (url "http://signal.example.onion:5280/files/message/4ac0/99ec/81b7d7e7.jpg"))
      ;; Carbon-path store: body only, no oob entries.
      (jabber-db-store-message
       "me@example.org" "contact@signal.example.onion" "out" "chat"
       url now)
      ;; Untrusted body URL is ignored.
      (jabber-db-store-message
       "me@example.org" "friend@example.org" "in" "chat"
       "see https://example.org/files/other.jpg" (+ now 5))
      (should (equal (jabber-media-autodownload--pending
                      jabber-db--connection (- now 60))
                     (list (cons url now)))))))

;;; URL safety

(ert-deftest jabber-test-media-url-scheme-gate ()
  "Only http, https, and aesgcm URLs pass the scheme gate."
  (dolist (case '(("http://example.org/photo.jpg" . t)
                  ("https://example.org/photo.jpg" . t)
                  ("aesgcm://example.org/x#123" . t)   ; decrypted locally later
                  ("file:///etc/passwd" . nil)
                  ("ftp://example.org/a.zip" . nil)
                  ("data:text/html,hi" . nil)
                  ("gopher://example.org/1x" . nil)))
    (should (eq (jabber-media-autodownload--url-allowed-p (car case))
                (cdr case)))))

(ert-deftest jabber-test-media-url-host-gate ()
  "Loopback, private, and link-local hosts are refused at admission."
  (dolist (case '(("https://example.org/x.png" . t)
                  ("https://media.matrix.org/x.png" . t)
                  ("http://127.0.0.1/x" . nil)
                  ("http://localhost/x" . nil)
                  ("http://x.localhost/x" . nil)
                  ("http://10.0.0.5/x" . nil)
                  ("http://192.168.1.4/x" . nil)
                  ("http://172.16.0.9/x" . nil)
                  ("http://172.31.255.1/x" . nil)
                  ("http://172.15.0.1/x" . t)      ; public: below RFC1918
                  ("http://172.32.0.1/x" . t)      ; public: above RFC1918
                  ("http://169.254.169.254/x" . nil)
                  ("http://[::1]/x" . nil)
                  ("http://[fe80::1]/x" . nil)))
    (should (eq (jabber-media-autodownload--url-allowed-p (car case))
                (cdr case)))))

(ert-deftest jabber-test-media-callback-refuses-file-redirect ()
  "A fetch whose final URL is file: writes nothing to disk."
  (let* ((dir (make-temp-file "jabber-media-rt" t))
         (dest (expand-file-name "out.png" dir))
         (jabber-media-autodownload--in-flight (make-hash-table :test #'equal))
         (url-current-object (url-generic-parse-url "file:///etc/passwd")))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert "HTTP/1.1 200 OK\r\n\r\n")
            (jabber-media-autodownload--write-callback nil dest))
          (should-not (file-exists-p dest)))
      (delete-directory dir t))))

(ert-deftest jabber-test-media-callback-refuses-loopback-redirect ()
  "A fetch redirected to a loopback host writes nothing to disk."
  (let* ((dir (make-temp-file "jabber-media-rt" t))
         (dest (expand-file-name "out.png" dir))
         (jabber-media-autodownload--in-flight (make-hash-table :test #'equal))
         (url-current-object (url-generic-parse-url "http://127.0.0.1:9200/secret")))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert "HTTP/1.1 200 OK\r\n\r\nsecret-data")
            (jabber-media-autodownload--write-callback nil dest))
          (should-not (file-exists-p dest)))
      (delete-directory dir t))))

;;; Sweep and dedup

(ert-deftest jabber-test-media-sweep-queues-missing-files ()
  "Sweep downloads every pending attachment that has no local file yet."
  (jabber-test-media-with-stubs
    (jabber-test-media-with-db
      (let* ((jabber-media-autodownload-directory
              (expand-file-name "media" jabber-test-media--dir))
             (now (floor (float-time)))
             (url-1 "https://example.org/files/one.png")
             (url-2 "https://example.org/files/two.png"))
        (jabber-db-store-message
         "me@example.org" "room@conference.example.org" "in" "groupchat"
         "attachments" now nil nil nil nil
         (list (cons url-1 nil) (cons url-2 nil)))
        (should (= (jabber-media-autodownload-sweep) 2))
        (should (= (length jabber-test-media--downloads) 2))
        (should (equal (sort (mapcar #'car
                                     jabber-test-media--downloads)
                             #'string<)
                       (list url-1 url-2)))
        (should (cl-every
                 (lambda (entry)
                   (string-prefix-p
                    (expand-file-name "media/"
                                      jabber-test-media--dir)
                    (cdr entry)))
                 jabber-test-media--downloads))))))

(ert-deftest jabber-test-media-sweep-skips-existing ()
  "Sweep never refetches an attachment whose file already exists."
  (jabber-test-media-with-stubs
    (jabber-test-media-with-db
      (let* ((jabber-media-autodownload-directory
              (expand-file-name "media" jabber-test-media--dir))
             (now (floor (float-time)))
             (directory (expand-file-name
                         "media" jabber-test-media--dir))
             (url "https://example.org/files/one.png"))
        (jabber-db-store-message
         "me@example.org" "room@conference.example.org" "in" "groupchat"
         "attachments" now nil nil nil nil (list (cons url nil)))
        (let ((dest (expand-file-name
                     (jabber-media-autodownload--filename url now)
                     (file-name-as-directory directory))))
          (make-directory (file-name-directory dest) 'parents)
          (write-region "" nil dest nil 'silent)
          (should (= (jabber-media-autodownload-sweep) 0))
          (should-not jabber-test-media--downloads))))))

(ert-deftest jabber-test-media-sweep-skips-corrected-timestamp ()
  "Sweep deduplicates by URL signature, not by full file name.
When MAM reconciliation corrects a stored timestamp after the
attachment was already saved, the same URL must not be refetched
under a new name."
  (jabber-test-media-with-stubs
    (jabber-test-media-with-db
      (let* ((jabber-media-autodownload-directory
              (expand-file-name "media" jabber-test-media--dir))
             (now (floor (float-time)))
             (directory (file-name-as-directory
                         (expand-file-name
                          "media" jabber-test-media--dir)))
             (url "https://example.org/files/one.png"))
        (jabber-db-store-message
         "me@example.org" "friend@example.org" "in" "chat"
         "attachments" now nil nil nil nil (list (cons url nil)))
        ;; First sweep saves it under the stored timestamp.
        (should (= (jabber-media-autodownload-sweep) 1))
        (should (= (length jabber-test-media--downloads) 1))
        ;; MAM reconciliation corrects the timestamp (+93s), as
        ;; jabber-db--update-duplicate-ids does.
        (let ((corrected (+ now 93)))
          (sqlite-select jabber-db--connection
                         (concat "UPDATE message SET timestamp = ? "
                                 "WHERE account = ? AND peer = ?")
                         (list corrected "me@example.org"
                               "friend@example.org"))
          ;; Second sweep must NOT refetch: the signature already exists.
          (should (= (jabber-media-autodownload-sweep) 0))
          (should (= (length jabber-test-media--downloads) 1))
          ;; And no second file appeared under the corrected timestamp.
          (should (= (length (directory-files
                              (expand-file-name "media"
                                                jabber-test-media--dir)
                              nil "\\.png\\'"))
                     1)))))))

(ert-deftest jabber-test-media-sweep-in-flight-dedup ()
  "A second sweep cannot queue a destination that is in flight."
  (let ((jabber-media-autodownload--in-flight (make-hash-table :test #'equal))
        (calls 0)
        (dest "/tmp/jabber-media-test-dest.png"))
    (unwind-protect
        (progn
          ;; Real --download: queues once, then refuses while in flight.
          (jabber-media-autodownload--download "https://example.org/a.png" dest)
          (should (gethash dest jabber-media-autodownload--in-flight))
          (jabber-media-autodownload--download "https://example.org/a.png" dest)
          (should (= (hash-table-count jabber-media-autodownload--in-flight) 1))
          ;; And the callback cleanup releases the entry for retries.
          (jabber-media-autodownload--write-callback
           (list :error 'test) dest)
          (should-not (gethash dest jabber-media-autodownload--in-flight)))
      (ignore-errors (delete-file dest)))))

(ert-deftest jabber-test-media-callback-atomic-write ()
  "The callback writes via a temporary file and renames into place."
  (let* ((dir (make-temp-file "jabber-media-atomic" t))
         (dest (expand-file-name "out.png" dir))
         (jabber-media-autodownload--in-flight (make-hash-table :test #'equal))
         (url-current-object (url-generic-parse-url
                              "https://example.org/x.png"))
         (body "\x89PNG\r\n\x1a\nraw-image-bytes"))
    (unwind-protect
        (progn
          ;; The callback reads the response from the current buffer,
          ;; exactly as url-queue invokes it: inside that buffer,
          ;; unibyte (raw response bytes), as in real url-retrieve.
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert "HTTP/1.1 200 OK\r\nContent-Type: image/png\r\n\r\n")
            (insert body)
            (jabber-media-autodownload--write-callback nil dest))
          (should (file-exists-p dest))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents dest)
            (should (equal (buffer-string) body)))
          ;; No temporary file litter; no trailing .part.
          (should-not (directory-files dir nil "\\.part")))
      (delete-directory dir t))))

(ert-deftest jabber-test-media-callback-writes-long-name ()
  "The real over-long attachment is saved under a cut name.
Reproduces the original failure: the destination name fitted
NAME_MAX, the temporary name did not, so `make-temp-file' signalled
from the process filter, nothing was written, and the sweep retried
the download on every run."
  (let* ((dir (make-temp-file "jabber-media-long" t))
         (dest (expand-file-name
                (jabber-media-autodownload--filename
                 jabber-test-media-long-url 0)
                dir))
         (jabber-media-autodownload--in-flight (make-hash-table :test #'equal))
         (url-current-object (url-generic-parse-url jabber-test-media-long-url))
         (body "avif-bytes")
         (warnings nil))
    (unwind-protect
        (cl-letf (((symbol-function 'display-warning)
                   (lambda (&rest args) (push args warnings))))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert "HTTP/1.1 200 OK\r\n\r\n" body)
            (jabber-media-autodownload--write-callback nil dest))
          (should (file-exists-p dest))
          (with-temp-buffer
            (insert-file-contents dest)
            (should (equal (buffer-string) body)))
          ;; The sweep's signature deduplication still sees the file.
          (should (gethash (substring (secure-hash 'sha1 jabber-test-media-long-url)
                                      0 8)
                           (jabber-media-autodownload--existing-signatures dir)))
          ;; No temporary or lock file litter: the temporary name is
          ;; exactly NAME_MAX long here, so locking it would fail.
          (should-not (directory-files dir nil "\\.\\(part\\|#\\)"))
          (should-not warnings)
          (should-not (gethash dest jabber-media-autodownload--in-flight)))
      (delete-directory dir t))))

(ert-deftest jabber-test-media-callback-reports-temp-file-errors ()
  "A temporary name the file system rejects is reported, not signalled."
  (let* ((dir (make-temp-file "jabber-media-tmp" t))
         (dest (expand-file-name "out.png" dir))
         (jabber-media-autodownload--in-flight (make-hash-table :test #'equal))
         (url-current-object (url-generic-parse-url
                              "https://example.org/x.png"))
         (messages nil))
    (unwind-protect
        (cl-letf (((symbol-function 'make-temp-file)
                   (lambda (&rest _)
                     (signal 'file-error
                             '("Creating file with prefix"
                               "File name too long"))))
                  ((symbol-function 'message)
                   (lambda (format-string &rest args)
                     (push (apply #'format format-string args) messages))))
          (with-temp-buffer
            (insert "HTTP/1.1 200 OK\r\n\r\nbody")
            (jabber-media-autodownload--write-callback nil dest))
          (should-not (file-exists-p dest))
          (should-not (directory-files dir nil "\\.part"))
          (should-not (gethash dest jabber-media-autodownload--in-flight))
          (should (cl-some (lambda (m)
                             (and (string-match-p "failed" m)
                                  (string-match-p "File name too long" m)))
                           messages)))
      (delete-directory dir t))))

(ert-deftest jabber-test-media-callback-size-cap ()
  "Responses over `jabber-media-autodownload-max-bytes' are discarded."
  (let* ((dir (make-temp-file "jabber-media-cap" t))
         (dest (expand-file-name "out.bin" dir))
         (jabber-media-autodownload--in-flight (make-hash-table :test #'equal))
         (jabber-media-autodownload-max-bytes 8))
    (unwind-protect
        (progn
          (with-temp-buffer
            (insert "HTTP/1.1 200 OK\r\n\r\n0123456789abc")
            (jabber-media-autodownload--write-callback nil dest))
          (should-not (file-exists-p dest)))
      (delete-directory dir t))))

(ert-deftest jabber-test-media-sync-complete-hook ()
  "A completed MAM catch-up triggers a sweep when the mode is on."
  (jabber-test-media-with-stubs
    (jabber-test-media-with-db
      (let* ((jabber-media-autodownload-mode t)
             (now (floor (float-time)))
             (jabber-media-autodownload-directory
              (expand-file-name "media" jabber-test-media--dir))
             (url "https://example.org/files/one.png"))
        (jabber-db-store-message
         "me@example.org" "room@conference.example.org" "in" "groupchat"
         "attachments" now nil nil nil nil (list (cons url nil)))
        ;; Simulate the mode having been enabled: the hook wired.
        (add-hook 'jabber-mam-sync-complete-functions
                  #'jabber-media-autodownload--on-sync-complete)
        (unwind-protect
            (progn
              (run-hook-with-args
               'jabber-mam-sync-complete-functions nil)
              (should (equal (mapcar #'car
                                     jabber-test-media--downloads)
                             (list url))))
          (remove-hook 'jabber-mam-sync-complete-functions
                       #'jabber-media-autodownload--on-sync-complete)))))
  ;; Mode off: the hook must not sweep.
  (let ((jabber-media-autodownload-mode nil))
    (run-hook-with-args 'jabber-mam-sync-complete-functions nil)))

(provide 'jabber-test-media-autodownload)
;;; jabber-test-media-autodownload.el ends here
