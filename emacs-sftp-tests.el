;;; emacs-sftp-tests.el --- Tests for emacs-sftp -*- lexical-binding: t; -*-

;;; Commentary:
;; Unit tests for the pure (non-networking) parts of emacs-sftp.
;; Run with:  emacs -Q --batch -L . -l emacs-sftp-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'emacs-sftp)

;;;; URL parsing -----------------------------------------------------------

(ert-deftest emacs-sftp-test-parse-full ()
  (let ((loc (emacs-sftp-parse "sftp:/knubo@ftp.vikingmud.org#2022:/home/knubo/x")))
    (should (equal (emacs-sftp-loc-user loc) "knubo"))
    (should (equal (emacs-sftp-loc-host loc) "ftp.vikingmud.org"))
    (should (equal (emacs-sftp-loc-port loc) "2022"))
    (should (equal (emacs-sftp-loc-path loc) "/home/knubo/x"))))

(ert-deftest emacs-sftp-test-parse-no-port ()
  (let ((loc (emacs-sftp-parse "sftp:/knubo@example.com:/etc")))
    (should (equal (emacs-sftp-loc-port loc) nil))
    (should (equal (emacs-sftp-loc-path loc) "/etc"))))

(ert-deftest emacs-sftp-test-parse-no-user ()
  (let ((loc (emacs-sftp-parse "sftp:/example.com:.")))
    (should (equal (emacs-sftp-loc-user loc) nil))
    (should (equal (emacs-sftp-loc-host loc) "example.com"))
    (should (equal (emacs-sftp-loc-path loc) "."))))

(ert-deftest emacs-sftp-test-parse-dot-path ()
  (let ((loc (emacs-sftp-parse "sftp:/knubo@ftp.vikingmud.org#2022:.")))
    (should (equal (emacs-sftp-loc-path loc) "."))))

(ert-deftest emacs-sftp-test-roundtrip ()
  (let* ((url "sftp:/knubo@ftp.vikingmud.org#2022:/a/b")
         (loc (emacs-sftp-parse url)))
    (should (equal (emacs-sftp--loc-name loc) url))))

(ert-deftest emacs-sftp-test-url-p ()
  (should (emacs-sftp--url-p "sftp:/a@b:."))
  ;; recognised even when a local prefix precedes it (C-x C-f scenario)
  (should (emacs-sftp--url-p "/Users/me/code/sftp:/a@b:/x"))
  (should-not (emacs-sftp--url-p "/local/path"))
  (should-not (emacs-sftp--url-p "~/foo"))
  (should-not (emacs-sftp--url-p "/tmp/emacs-sftpXXXX"))  ; temp file, not a URL
  (should-not (emacs-sftp--url-p nil)))

(ert-deftest emacs-sftp-test-strip-prefix ()
  (should (equal (emacs-sftp--strip-prefix "sftp:/a@b:/x") "sftp:/a@b:/x"))
  (should (equal (emacs-sftp--strip-prefix
                  "/Users/me/code/sftp:/knubo@h#2022:/players/knubo/arcade/")
                 "sftp:/knubo@h#2022:/players/knubo/arcade/"))
  (should (equal (emacs-sftp--strip-prefix "/plain/local") "/plain/local")))

(ert-deftest emacs-sftp-test-parse-with-prefix ()
  ;; parsing must tolerate a leading local prefix
  (let ((loc (emacs-sftp-parse "/Users/me/sftp:/knubo@h#2022:/players/knubo")))
    (should (equal (emacs-sftp-loc-host loc) "h"))
    (should (equal (emacs-sftp-loc-path loc) "/players/knubo"))))

(ert-deftest emacs-sftp-test-expand-strips-local-prefix ()
  ;; the exact C-x C-f failure: local default-dir + typed sftp URL
  (should (equal (emacs-sftp-handle-expand-file-name
                  "/Users/me/code/sftp:/knubo@h#2022:/players/knubo/arcade/")
                 "sftp:/knubo@h#2022:/players/knubo/arcade/"))
  ;; substitute-in-file-name recovers it too
  (should (equal (emacs-sftp-handle-substitute-in-file-name
                  "/Users/me/code/sftp:/knubo@h#2022:/players/knubo/arcade/")
                 "sftp:/knubo@h#2022:/players/knubo/arcade/")))

;;;; Path helpers ----------------------------------------------------------

(ert-deftest emacs-sftp-test-simplify-path ()
  (should (equal (emacs-sftp--simplify-path "/a/b/../c") "/a/c"))
  (should (equal (emacs-sftp--simplify-path "/a/./b//c") "/a/b/c"))
  (should (equal (emacs-sftp--simplify-path "/a/b/..") "/a"))
  (should (equal (emacs-sftp--simplify-path "/..") "/"))
  (should (equal (emacs-sftp--simplify-path "/") "/"))
  (should (equal (emacs-sftp--simplify-path "a/b/../c") "a/c"))
  ;; trailing slash is preserved (expand-file-name semantics; Dired needs it)
  (should (equal (emacs-sftp--simplify-path "/a/b/") "/a/b/"))
  (should (equal (emacs-sftp--simplify-path "/a/./b/../c/") "/a/c/")))

(ert-deftest emacs-sftp-test-expand-preserves-trailing-slash ()
  (should (equal (emacs-sftp-handle-expand-file-name "sftp:/u@h#2022:/a/b/")
                 "sftp:/u@h#2022:/a/b/"))
  (should (equal (emacs-sftp-handle-file-name-nondirectory
                  (emacs-sftp-handle-expand-file-name "sftp:/u@h#2022:/a/b/"))
                 "")))

(ert-deftest emacs-sftp-test-parent-path ()
  (should (equal (emacs-sftp--parent-path "/a/b/c") "/a/b"))
  (should (equal (emacs-sftp--parent-path "/a") "/"))
  (should (equal (emacs-sftp--parent-path "/a/b/") "/a"))
  (should (equal (emacs-sftp--parent-path "/") "/")))

(ert-deftest emacs-sftp-test-basename ()
  (should (equal (emacs-sftp--basename "/a/b/c") "c"))
  (should (equal (emacs-sftp--basename "/a/b/") "b"))
  (should (equal (emacs-sftp--basename "/") ""))
  (should (equal (emacs-sftp--basename "file.txt") "file.txt")))

(ert-deftest emacs-sftp-test-strip-trailing-slash ()
  (should (equal (emacs-sftp--strip-trailing-slash "/a/b/") "/a/b"))
  (should (equal (emacs-sftp--strip-trailing-slash "/") "/"))
  (should (equal (emacs-sftp--strip-trailing-slash "/a") "/a")))

;;;; Name-manipulation handlers (no network) -------------------------------

(ert-deftest emacs-sftp-test-file-name-directory ()
  (should (equal (emacs-sftp-handle-file-name-directory
                  "sftp:/u@h#2022:/a/b/c.txt")
                 "sftp:/u@h#2022:/a/b/"))
  (should (equal (emacs-sftp-handle-file-name-directory
                  "sftp:/u@h:/a/")
                 "sftp:/u@h:/a/")))

(ert-deftest emacs-sftp-test-file-name-nondirectory ()
  (should (equal (emacs-sftp-handle-file-name-nondirectory
                  "sftp:/u@h#2022:/a/b/c.txt")
                 "c.txt"))
  ;; standard semantics: trailing slash -> empty nondirectory part
  (should (equal (emacs-sftp-handle-file-name-nondirectory
                  "sftp:/u@h:/a/")
                 ""))
  (should (equal (emacs-sftp-handle-file-name-nondirectory
                  "sftp:/u@h:/a/b")
                 "b")))

(ert-deftest emacs-sftp-test-directory-file-name ()
  (should (equal (emacs-sftp-handle-directory-file-name "sftp:/u@h:/a/b/")
                 "sftp:/u@h:/a/b")))

(ert-deftest emacs-sftp-test-file-name-as-directory ()
  (should (equal (emacs-sftp-handle-file-name-as-directory "sftp:/u@h:/a/b")
                 "sftp:/u@h:/a/b/")))

(ert-deftest emacs-sftp-test-expand-absolute-in-remote-dir ()
  ;; relative name expanded against a remote default-directory
  (should (equal (emacs-sftp-handle-expand-file-name
                  "sub/x" "sftp:/u@h#2022:/home/u/")
                 "sftp:/u@h#2022:/home/u/sub/x"))
  ;; ".." handling
  (should (equal (emacs-sftp-handle-expand-file-name
                  "../y" "sftp:/u@h#2022:/home/u/")
                 "sftp:/u@h#2022:/home/y"))
  ;; an ABSOLUTE local path in a remote dir must stay LOCAL (no sftp prefix)
  (should (equal (emacs-sftp-handle-expand-file-name
                  "/var/tmp/emacs-sftpXXXX" "sftp:/u@h#2022:/home/u/")
                 "/var/tmp/emacs-sftpXXXX")))

(ert-deftest emacs-sftp-test-file-remote-p ()
  (should (equal (emacs-sftp-handle-file-remote-p "sftp:/u@h#2022:/x" 'method) "sftp"))
  (should (equal (emacs-sftp-handle-file-remote-p "sftp:/u@h#2022:/x" 'user) "u"))
  (should (equal (emacs-sftp-handle-file-remote-p "sftp:/u@h#2022:/x" 'host) "h"))
  (should (equal (emacs-sftp-handle-file-remote-p "sftp:/u@h#2022:/x" 'localname) "/x"))
  (should (equal (emacs-sftp-handle-file-remote-p "sftp:/u@h#2022:/x")
                 "sftp:/u@h#2022:")))

;;;; ls parsing ------------------------------------------------------------

(ert-deftest emacs-sftp-test-parse-ls ()
  (let* ((out (concat
               "drwxr-xr-x    2 knubo    knubo        4096 Jul  6 15:04 subdir\n"
               "-rw-r--r--    1 knubo    knubo         123 Jul  7 09:12 file.txt\n"
               "lrwxrwxrwx    1 knubo    knubo           7 Jul  1  2024 link -> file.txt\n"
               "-rw-r--r--    1 knubo    knubo           0 Jul  7 09:12 .hidden\n"))
         (entries (emacs-sftp--parse-ls out)))
    (should (= (length entries) 4))
    (let ((dir (assoc "subdir" entries))
          (file (assoc "file.txt" entries))
          (link (assoc "link" entries))
          (hidden (assoc ".hidden" entries)))
      (should dir)
      (should (eq (nth 1 dir) t))               ; car of attrs = t for dir
      (should file)
      (should (null (nth 1 file)))              ; regular file
      (should (= (nth 8 file) 123))             ; size
      (should link)
      (should (equal (nth 1 link) "file.txt"))  ; symlink target
      (should hidden))))

(ert-deftest emacs-sftp-test-parse-ls-spaces-in-name ()
  (let* ((out "-rw-r--r--    1 knubo    knubo         10 Jul  7 09:12 my file.txt\n")
         (entries (emacs-sftp--parse-ls out)))
    (should (assoc "my file.txt" entries))))

(ert-deftest emacs-sftp-test-check-error-ignores-filenames ()
  ;; A listing whose file names contain error keywords (e.g. "parse_failure.txt")
  ;; must NOT be mistaken for an sftp error -- even with case-fold-search on.
  (let ((case-fold-search t)
        (listing (concat
                  "-rw-rw----    1 1000 1000  28635 Jan  1  2025 parse_failure.txt\n"
                  "-rw-rw----    1 1000 1000    123 Jul  7 09:12 Invalid.c\n"
                  "-rw-rw----    1 1000 1000    123 Jul  7 09:12 not_found.txt\n")))
    (should-not (emacs-sftp--check-error listing "listing")))
  ;; A genuine error line (not an ls entry) still signals.
  (should-error (emacs-sftp--check-error
                 "Couldn't stat remote file: No such file or directory" "get")))

(ert-deftest emacs-sftp-test-normalize-ls-line ()
  ;; single-digit day gets right-justified to two columns for Dired
  (should (equal (emacs-sftp--normalize-ls-line
                  "-rw-rw----    1 1000 1000  102 Jul 7 15:13 .authorized_keys")
                 "-rw-rw----    1 1000 1000  102 Jul  7 15:13 .authorized_keys"))
  (should (equal (emacs-sftp--normalize-ls-line
                  "-rw-rw----    1 1000 1000  10 Apr 2  2018 .signature")
                 "-rw-rw----    1 1000 1000  10 Apr  2  2018 .signature"))
  ;; two-digit day left unchanged
  (should (equal (emacs-sftp--normalize-ls-line
                  "-rw-rw----    1 1000 1000  10 May 17  2017 .gitignore")
                 "-rw-rw----    1 1000 1000  10 May 17  2017 .gitignore"))
  ;; non-listing lines pass through untouched
  (should (equal (emacs-sftp--normalize-ls-line "") ""))
  (should (equal (emacs-sftp--normalize-ls-line "total 42") "total 42")))

(ert-deftest emacs-sftp-test-mode-string-to-int ()
  (should (= (emacs-sftp--mode-string-to-int "-rw-r--r--") #o644))
  (should (= (emacs-sftp--mode-string-to-int "-rwxr-xr-x") #o755))
  (should (= (emacs-sftp--mode-string-to-int "drwx------") #o700))
  (should (= (emacs-sftp--mode-string-to-int "-rwsr-xr-x") #o4755))
  (should (= (emacs-sftp--mode-string-to-int "drwxrwxrwt") #o1777)))

;;;; id conversion ---------------------------------------------------------

(ert-deftest emacs-sftp-test-id-to-int ()
  (should (equal (emacs-sftp--id-to-int "1000") 1000))
  (should (equal (emacs-sftp--id-to-int 1000) 1000))
  (should (equal (emacs-sftp--id-to-int "knubo") "knubo")))  ; names kept as-is

;;;; sftp quoting ----------------------------------------------------------

(ert-deftest emacs-sftp-test-quote ()
  (should (equal (emacs-sftp--quote "/a/b") "\"/a/b\""))
  (should (equal (emacs-sftp--quote "a b") "\"a b\""))
  (should (equal (emacs-sftp--quote "a\"b") "\"a\\\"b\"")))

(provide 'emacs-sftp-tests)
;;; emacs-sftp-tests.el ends here
