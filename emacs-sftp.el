;;; emacs-sftp.el --- Edit remote files over the sftp binary -*- lexical-binding: t; -*-

;; Author: Knut Erik Borgen
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: files, comm, unix

;;; Commentary:

;; A pure Elisp remote-file backend, in the spirit of the old `ange-ftp'
;; but driving the OpenSSH `sftp' command-line client instead of `ftp'.
;;
;; It installs a `file-name-handler-alist' entry so that file names of
;; the form
;;
;;     sftp:/USER@HOST#PORT:/absolute/path
;;     sftp:/USER@HOST#PORT:relative/path      (relative to remote $HOME)
;;     sftp:/USER@HOST#PORT:.                   (the remote home directory)
;;     sftp:/USER@HOST:/path                    (default port 22)
;;
;; can be opened with `C-x C-f', edited, saved, listed in Dired, completed
;; in the minibuffer, and so on.  Under the hood a single persistent `sftp'
;; subprocess is kept alive per USER@HOST#PORT and driven over a pseudo
;; terminal, exactly like ange-ftp drove `ftp'.
;;
;; Usage:
;;
;;     (require 'emacs-sftp)          ; installs the handler
;;
;; then
;;
;;     C-x C-f sftp:/knubo@ftp.vikingmud.org#2022:.  RET
;;
;; NOTE on the minibuffer: the name must START with "sftp:/", so if the
;; minibuffer already shows a local directory when you begin typing, clear
;; it first with `C-a C-k'.  (`M-x emacs-sftp-find-file' does this for you
;; by reading the URL as a plain string.)
;;
;; Authentication uses your normal ssh setup (keys/agent).  If the server
;; asks for a password or key passphrase you will be prompted in the
;; minibuffer; unknown host keys are auto-accepted after asking ssh.

;;; Code:

(require 'cl-lib)
;; Emacs' connection-local machinery kicks in for any buffer whose
;; `file-remote-p' is non-nil (as ours are).  Dired and others read
;; `connection-local-default-application' through an inlined defsubst/macro
;; baked into dired.elc/files.elc, which does NOT autoload files-x; without
;; this require the variable is void ("Symbol's value as variable is void:
;; connection-local-default-application").  TRAMP happens to load files-x;
;; we must do it ourselves.
(require 'files-x)

(defgroup emacs-sftp nil
  "Edit remote files through the sftp command."
  :group 'files
  :prefix "emacs-sftp-")

(defcustom emacs-sftp-program "sftp"
  "Name of (or path to) the sftp executable."
  :type 'string)

(defcustom emacs-sftp-extra-args '("-oForwardAgent=no")
  "Extra command-line arguments passed to every sftp invocation.
The port option and the USER@HOST target are appended automatically."
  :type '(repeat string))

(defcustom emacs-sftp-timeout 30
  "Seconds to wait for a single sftp command to complete."
  :type 'number)

(defcustom emacs-sftp-connect-timeout 60
  "Seconds to wait for a new sftp connection to become ready."
  :type 'number)

(defcustom emacs-sftp-cache-ttl 3
  "Seconds a cached directory listing is considered fresh.
Directory listings are cached to avoid re-querying the server for
every `file-attributes' call (e.g. while Dired paints a buffer)."
  :type 'number)

(defconst emacs-sftp-file-name-regexp "\\(?:\\`\\|/\\)sftp:/"
  "Regexp matching file names handled by emacs-sftp.
The scheme is matched at the start of the name OR right after a slash, so
that a URL typed after `C-x C-f' pre-filled the local `default-directory'
\(yielding e.g. \"/home/you/sftp:/host:/path\") is still recognised; the
local prefix is then stripped by `emacs-sftp--strip-prefix'.")

(defconst emacs-sftp--parse-regexp
  "\\`sftp:/\\(?:\\([^@/#]+\\)@\\)?\\([^:/#]+\\)\\(?:#\\([0-9]+\\)\\)?:\\(.*\\)\\'"
  "Regexp decomposing an sftp URL into user, host, port and path.")


;;;; URL / location objects -------------------------------------------------

(cl-defstruct (emacs-sftp-loc (:constructor emacs-sftp--make-loc))
  user host port path)

(defun emacs-sftp--url-p (name)
  "Return non-nil when NAME contains an sftp URL string."
  (and (stringp name) (string-match-p emacs-sftp-file-name-regexp name)))

(defun emacs-sftp--strip-prefix (name)
  "Return NAME with any local directory prefix before the sftp URL removed.
`C-x C-f' pre-fills the local `default-directory'; typing an sftp URL after
it yields e.g. \"/home/you/sftp:/host:/path\".  Recover the \"sftp:/...\"
part so the URL still works."
  (if (and (stringp name) (string-match emacs-sftp-file-name-regexp name))
      ;; The match ends with "sftp:/"; back up to the start of "sftp:/".
      (substring name (- (match-end 0) 6))
    name))

(defun emacs-sftp-parse (name)
  "Parse the sftp URL NAME into an `emacs-sftp-loc' structure."
  (setq name (emacs-sftp--strip-prefix name))
  (if (string-match emacs-sftp--parse-regexp name)
      (emacs-sftp--make-loc
       :user (match-string 1 name)
       :host (match-string 2 name)
       :port (match-string 3 name)
       :path (match-string 4 name))
    (error "Not an sftp URL: %s" name)))

(defun emacs-sftp--make-name (user host port path)
  "Build an sftp URL string from USER HOST PORT PATH."
  (concat "sftp:/"
          (when user (concat user "@"))
          host
          (when port (concat "#" port))
          ":" path))

(defun emacs-sftp--loc-name (loc &optional path)
  "Render LOC as an sftp URL, overriding its path with PATH when given."
  (emacs-sftp--make-name (emacs-sftp-loc-user loc)
                         (emacs-sftp-loc-host loc)
                         (emacs-sftp-loc-port loc)
                         (or path (emacs-sftp-loc-path loc))))

(defun emacs-sftp--loc-key (loc)
  "Return the connection key (user host port) for LOC."
  (list (emacs-sftp-loc-user loc)
        (emacs-sftp-loc-host loc)
        (emacs-sftp-loc-port loc)))


;;;; Path helpers -----------------------------------------------------------

(defun emacs-sftp--strip-trailing-slash (path)
  "Remove a trailing slash from PATH, unless PATH is \"/\"."
  (if (and (> (length path) 1) (string-suffix-p "/" path))
      (substring path 0 -1)
    path))

(defun emacs-sftp--parent-path (path)
  "Return the parent directory (no trailing slash) of remote PATH."
  (setq path (emacs-sftp--strip-trailing-slash path))
  (if (string-match "\\`\\(.*\\)/[^/]*\\'" path)
      (let ((p (match-string 1 path)))
        (if (string-empty-p p) "/" p))
    "/"))

(defun emacs-sftp--basename (path)
  "Return the last component of remote PATH."
  (setq path (emacs-sftp--strip-trailing-slash path))
  (if (string-match "[^/]*\\'" path) (match-string 0 path) ""))

(defun emacs-sftp--simplify-path (path)
  "Collapse \".\", \"..\" and duplicate slashes in remote PATH.
A trailing slash is preserved, matching `expand-file-name' semantics
\(Dired relies on it to recognise a directory listing)."
  (let ((abs (string-prefix-p "/" path))
        (trailing (and (> (length path) 1) (string-suffix-p "/" path)))
        (parts (split-string path "/" t))
        out)
    (dolist (p parts)
      (cond
       ((string= p "."))
       ((string= p "..")
        (if (and out (not (string= (car out) "..")))
            (pop out)
          (unless abs (push p out))))
       (t (push p out))))
    (let* ((joined (string-join (nreverse out) "/"))
           (slash (if trailing "/" "")))
      (cond ((and abs (string-empty-p joined)) "/")
            (abs (concat "/" joined slash))
            ((string-empty-p joined) ".")
            (t (concat joined slash))))))

(defun emacs-sftp--abs-path (loc path)
  "Resolve remote PATH for LOC into an absolute remote path.
Relative paths and \".\"/\"~\" are resolved against the remote home
directory, which requires (and may trigger) a live connection."
  (cond
   ((or (string-empty-p path) (string= path "."))
    (emacs-sftp--home loc))
   ((string= path "~") (emacs-sftp--home loc))
   ((string-prefix-p "~/" path)
    (concat (emacs-sftp--home loc) (substring path 1)))
   ((string-prefix-p "/" path) path)
   (t (concat (emacs-sftp--home loc) "/" path))))

(defun emacs-sftp--canonicalize (name)
  "Return the canonical (absolute-path) sftp URL for NAME."
  (let* ((loc (emacs-sftp-parse name))
         (path (emacs-sftp--simplify-path
                (emacs-sftp--abs-path loc (emacs-sftp-loc-path loc)))))
    (emacs-sftp--loc-name loc path)))


;;;; Connection management --------------------------------------------------

(cl-defstruct (emacs-sftp-conn (:constructor emacs-sftp--make-conn))
  process user host port home)

(defvar emacs-sftp--connections (make-hash-table :test 'equal)
  "Map of (user host port) -> `emacs-sftp-conn'.")

(defun emacs-sftp--conn-target (conn)
  "Return the USER@HOST string (or HOST) for CONN."
  (let ((u (emacs-sftp-conn-user conn))
        (h (emacs-sftp-conn-host conn)))
    (if u (concat u "@" h) h)))

(defun emacs-sftp--open-connection (loc)
  "Start and return a new `emacs-sftp-conn' for LOC."
  (let* ((user (emacs-sftp-loc-user loc))
         (host (emacs-sftp-loc-host loc))
         (port (emacs-sftp-loc-port loc))
         (target (if user (concat user "@" host) host))
         (buf (generate-new-buffer (format " *sftp %s*" target)))
         (args (append emacs-sftp-extra-args
                       (when port (list (concat "-oPort=" port)))
                       (list target)))
         (process-connection-type t)      ; pty, so sftp prints its prompt
         (proc (apply #'start-process (concat "sftp-" target) buf
                      emacs-sftp-program args)))
    (set-process-query-on-exit-flag proc nil)
    (let ((conn (emacs-sftp--make-conn :process proc :user user
                                       :host host :port port)))
      (condition-case err
          (progn
            (emacs-sftp--wait-for-prompt conn emacs-sftp-connect-timeout)
            (setf (emacs-sftp-conn-home conn)
                  (or (emacs-sftp--remote-home conn) "/")))
        (error
         (ignore-errors (delete-process proc))
         (ignore-errors (kill-buffer buf))
         (signal (car err) (cdr err))))
      conn)))

(defun emacs-sftp--get-connection (loc)
  "Return a live connection for LOC, opening one if necessary."
  (let* ((key (emacs-sftp--loc-key loc))
         (conn (gethash key emacs-sftp--connections)))
    (unless (and conn (process-live-p (emacs-sftp-conn-process conn)))
      (setq conn (emacs-sftp--open-connection loc))
      (puthash key conn emacs-sftp--connections))
    conn))

(defun emacs-sftp--wait-for-prompt (conn &optional timeout)
  "Wait until CONN's sftp process shows its prompt.
Handle password, passphrase and host-key prompts along the way."
  (let* ((proc (emacs-sftp-conn-process conn))
         (buf (process-buffer proc))
         (target (emacs-sftp--conn-target conn))
         (deadline (+ (float-time) (or timeout emacs-sftp-timeout)))
         (auth-at -1)
         done)
    (with-current-buffer buf
      (while (not done)
        (unless (process-live-p proc)
          (error "sftp: connection to %s closed unexpectedly" target))
        (goto-char (point-max))
        (let ((bol (max (point-min) (- (point) 256)))
              (size (buffer-size)))
          (cond
           ((looking-back "sftp> +" bol)
            (setq done t))
           ((and (> size auth-at) (looking-back "[Pp]assword: *" bol))
            (setq auth-at size)
            (process-send-string
             proc (concat (read-passwd (format "Password for %s: " target)) "\n")))
           ((and (> size auth-at) (looking-back "Enter passphrase[^:]*: *" bol))
            (setq auth-at size)
            (process-send-string
             proc (concat (read-passwd (format "Passphrase (%s): " target)) "\n")))
           ((and (> size auth-at) (looking-back "(yes/no[^)]*)\\??[ ]*" bol))
            (setq auth-at size)
            (process-send-string proc "yes\n"))
           (t
            (unless (accept-process-output proc 0.3)
              (when (> (float-time) deadline)
                (error "sftp: timed out talking to %s" target))))))))))

(defun emacs-sftp--send (conn command &optional timeout)
  "Send COMMAND to CONN's sftp process and return its output as a string.
The echoed command line and the trailing prompt are stripped."
  (let* ((proc (emacs-sftp-conn-process conn))
         (buf (process-buffer proc)))
    (with-current-buffer buf
      (erase-buffer)
      (process-send-string proc (concat command "\n"))
      (emacs-sftp--wait-for-prompt conn timeout)
      (let ((raw (buffer-string)))
        (setq raw (replace-regexp-in-string "\r" "" raw))
        (setq raw (replace-regexp-in-string "sftp> *\\'" "" raw))
        (when (string-prefix-p (concat command "\n") raw)
          (setq raw (substring raw (1+ (length command)))))
        raw))))

(defun emacs-sftp--remote-home (conn)
  "Query CONN for its initial (home) working directory."
  (let ((out (emacs-sftp--send conn "pwd")))
    (when (string-match "Remote working directory: *\\(.*\\)" out)
      (string-trim (match-string 1 out)))))

(defun emacs-sftp--home (loc)
  "Return the remote home directory for LOC's connection."
  (or (emacs-sftp-conn-home (emacs-sftp--get-connection loc)) "/"))


;;;; Low-level sftp operations -----------------------------------------------

(defconst emacs-sftp--error-regexp
  (concat "\\(No such file\\|Permission denied\\|not found\\|Couldn't"
          "\\|does not exist\\|not a regular file\\|remote open\\|Invalid"
          "\\|Cannot download\\|Failure\\)")
  "Regexp matching sftp error messages in command output.")

(defun emacs-sftp--check-error (output context)
  "Signal an error when sftp OUTPUT looks like a failure.
CONTEXT is a human-readable description used in the message.

Match case-sensitively (sftp's own error wording is fixed-case) and
ignore lines that are valid `ls -l' entries, whose file names may
legitimately contain words like \"Failure\" or \"Invalid\" -- e.g. a
file called \"parse_failure.txt\" must not be mistaken for an error."
  (let ((case-fold-search nil))
    (dolist (line (split-string output "\n" t))
      (when (and (string-match-p emacs-sftp--error-regexp line)
                 (not (string-match-p emacs-sftp--ls-line-regexp line)))
        (error "sftp: %s: %s" context (string-trim line))))))

(defun emacs-sftp--quote (s)
  "Quote S for the sftp command line."
  (concat "\"" (replace-regexp-in-string "\\([\"\\]\\)" "\\\\\\1" s) "\""))

(defun emacs-sftp--get (loc localfile)
  "Download the remote file at LOC into LOCALFILE."
  (let* ((conn (emacs-sftp--get-connection loc))
         (remote (emacs-sftp-loc-path loc))
         (out (emacs-sftp--send
               conn (format "get %s %s"
                            (emacs-sftp--quote remote)
                            (emacs-sftp--quote localfile)))))
    (condition-case err
        (emacs-sftp--check-error out (format "downloading %s" remote))
      (error
       (ignore-errors (delete-file localfile))
       (signal 'file-missing (list "Opening input file"
                                   (error-message-string err)))))
    localfile))

(defun emacs-sftp--put (localfile loc)
  "Upload LOCALFILE to the remote path at LOC."
  (let* ((conn (emacs-sftp--get-connection loc))
         (remote (emacs-sftp-loc-path loc))
         (out (emacs-sftp--send
               conn (format "put %s %s"
                            (emacs-sftp--quote localfile)
                            (emacs-sftp--quote remote)))))
    (emacs-sftp--check-error out (format "uploading to %s" remote))
    remote))


;;;; Directory listing + attributes -----------------------------------------

(defconst emacs-sftp--ls-line-regexp
  (concat "^\\([bcdlps-][-rwxsStT]\\{9\\}[.+@]?\\)" ; 1 modes
          "[[:space:]]+\\([0-9]+\\)"                ; 2 nlink
          "[[:space:]]+\\([^[:space:]]+\\)"         ; 3 owner
          "[[:space:]]+\\([^[:space:]]+\\)"         ; 4 group
          "[[:space:]]+\\([0-9]+\\)"                ; 5 size
          "[[:space:]]+\\([A-Za-z]+[[:space:]]+[0-9]+[[:space:]]+[0-9:]+\\)" ; 6 date
          "[[:space:]]+\\(.*\\)$")                  ; 7 name
  "Regexp parsing one line of sftp `ls -l' output.")

(defun emacs-sftp--normalize-ls-line (line)
  "Right-justify the day in LINE's date column to two columns for Dired.
Some sftp servers print single-digit days with a single leading space
\(\"Jul 7 15:13\"); Dired's `directory-listing-before-filename-regexp'
expects the GNU two-column form \(\"Jul  7 15:13\") and otherwise fails
to locate the file name, leaving the line unparsable in the buffer.
Lines that are not `ls -l' entries are returned unchanged."
  (if (string-match emacs-sftp--ls-line-regexp line)
      (let ((b (match-beginning 6))
            (e (match-end 6))
            (date (match-string 6 line)))
        (if (string-match
             "\\`\\([A-Za-z]+\\)[[:space:]]+\\([0-9]+\\)\\([[:space:]].*\\)\\'"
             date)
            (concat (substring line 0 b)
                    (match-string 1 date) " "
                    (format "%2s" (match-string 2 date))
                    (match-string 3 date)
                    (substring line e))
          line))
    line))

(defun emacs-sftp--parse-date (s)
  "Best-effort parse of an ls date string S into an Emacs time value."
  (or (ignore-errors
        (let ((d (parse-time-string s)))
          (setq d (mapcar (lambda (x) (or x 0)) d))
          (when (= (nth 5 d) 0)
            (setf (nth 5 d) (nth 5 (decode-time))))
          (encode-time d)))
      (current-time)))

(defun emacs-sftp--parse-ls (output)
  "Parse OUTPUT of sftp `ls -l' into an alist (NAME . ATTRS).
ATTRS is in `file-attributes' format."
  (let (result)
    (dolist (line (split-string output "\n" t))
      (when (string-match emacs-sftp--ls-line-regexp line)
        (let* ((modes (match-string 1 line))
               (nlink (string-to-number (match-string 2 line)))
               (owner (match-string 3 line))
               (group (match-string 4 line))
               (size  (string-to-number (match-string 5 line)))
               (time  (emacs-sftp--parse-date (match-string 6 line)))
               (name  (string-trim (match-string 7 line)))
               (kind  (aref modes 0))
               target)
          (when (and (eq kind ?l) (string-match "\\(.*\\) -> \\(.*\\)\\'" name))
            (setq target (match-string 2 name)
                  name (string-trim (match-string 1 name))))
          ;; Keep only the base component (defensive; sftp prints basenames).
          (setq name (emacs-sftp--basename name))
          (unless (or (string= name "") (string= name ".") (string= name ".."))
            (push (cons name
                        (list (cond ((eq kind ?d) t)
                                    ((eq kind ?l) (or target t))
                                    (t nil))
                              nlink owner group
                              time time time
                              size modes t 0 0))
                  result)))))
    (nreverse result)))

(defvar emacs-sftp--dir-cache (make-hash-table :test 'equal)
  "Cache of directory listings: key -> (TIMESTAMP . ENTRIES).")

(defun emacs-sftp--fetch-directory (loc)
  "Run `ls -la' for the directory at LOC and return parsed entries."
  (let* ((conn (emacs-sftp--get-connection loc))
         (out (emacs-sftp--send
               conn (format "ls -la %s"
                            (emacs-sftp--quote (emacs-sftp-loc-path loc))))))
    (emacs-sftp--check-error out (format "listing %s" (emacs-sftp-loc-path loc)))
    (emacs-sftp--parse-ls out)))

(defun emacs-sftp--list-directory (loc)
  "Return cached directory entries for LOC (an alist NAME . ATTRS)."
  (let* ((key (cons (emacs-sftp--loc-key loc) (emacs-sftp-loc-path loc)))
         (cached (gethash key emacs-sftp--dir-cache)))
    (if (and cached (< (- (float-time) (car cached)) emacs-sftp-cache-ttl))
        (cdr cached)
      (let ((entries (emacs-sftp--fetch-directory loc)))
        (puthash key (cons (float-time) entries) emacs-sftp--dir-cache)
        entries))))

(defun emacs-sftp--invalidate (name)
  "Drop cached listings that might be affected by a change to NAME."
  (ignore-errors
    (let* ((loc (emacs-sftp-parse (emacs-sftp--canonicalize name)))
           (path (emacs-sftp-loc-path loc))
           (key (emacs-sftp--loc-key loc)))
      (dolist (p (list path (emacs-sftp--parent-path path)))
        (remhash (cons key p) emacs-sftp--dir-cache)))))

(defun emacs-sftp--attributes (loc)
  "Return `file-attributes' for LOC, or nil if the path does not exist."
  (let ((path (emacs-sftp--strip-trailing-slash (emacs-sftp-loc-path loc))))
    (if (string= path "")
        ;; root directory
        (list t 1 0 0 nil nil nil 0 "drwxr-xr-x" t 0 0)
      (condition-case nil
          (let* ((parent (emacs-sftp--parent-path path))
                 (base (emacs-sftp--basename path))
                 (entries (emacs-sftp--list-directory
                           (emacs-sftp--make-loc
                            :user (emacs-sftp-loc-user loc)
                            :host (emacs-sftp-loc-host loc)
                            :port (emacs-sftp-loc-port loc)
                            :path parent))))
            (cdr (assoc base entries)))
        (error nil)))))


;;;; file-name-handler operations -------------------------------------------

(defvar emacs-sftp--handler-alist nil
  "Alist of (OPERATION . FUNCTION) implemented by emacs-sftp.")

;; --- name manipulation ---

(defun emacs-sftp-handle-expand-file-name (name &optional dir)
  (cond
   ((emacs-sftp--url-p name)
    ;; A partially typed URL (e.g. "sftp:/host" before the ":path") is not
    ;; yet parseable -- return it stripped rather than erroring mid-completion.
    (condition-case nil
        (emacs-sftp--canonicalize name)
      (error (emacs-sftp--strip-prefix name))))
   ;; A remote DIR only governs *relative* NAMEs.  An absolute or "~" name is
   ;; a LOCAL path and must stay local -- otherwise the local temp files that
   ;; `write-region'/`file-local-copy' hand back get re-tagged as remote and
   ;; recurse forever.  (This mirrors how Tramp treats "/tmp/x" as local.)
   ((and (emacs-sftp--url-p dir)
         (not (string-prefix-p "/" name))
         (not (string-prefix-p "~" name)))
    (let* ((base (emacs-sftp-parse (emacs-sftp--canonicalize dir)))
           (path (concat (emacs-sftp-loc-path base) "/" name)))
      (emacs-sftp--loc-name base (emacs-sftp--simplify-path path))))
   (t
    (emacs-sftp-run-real-handler
     'expand-file-name (list name (if (emacs-sftp--url-p dir) "/" dir))))))

(defun emacs-sftp-handle-substitute-in-file-name (name)
  ;; Strip any local prefix left by the minibuffer, and do NOT apply the
  ;; // or ~ shortcuts to the sftp URL itself.
  (emacs-sftp--strip-prefix name))

(defun emacs-sftp-handle-file-truename (name)
  (condition-case nil
      (emacs-sftp--canonicalize name)
    (error (emacs-sftp--strip-prefix name))))

(defun emacs-sftp-handle-abbreviate-file-name (name)
  (emacs-sftp--strip-prefix name))

(defun emacs-sftp-handle-file-name-directory (name)
  (let* ((loc (emacs-sftp-parse name))
         (path (emacs-sftp-loc-path loc)))
    (if (string-match "\\`\\(.*/\\)[^/]*\\'" path)
        (emacs-sftp--loc-name loc (match-string 1 path))
      (emacs-sftp--loc-name loc "/"))))

(defun emacs-sftp-handle-file-name-nondirectory (name)
  ;; Standard semantics: a trailing slash means an empty nondirectory part
  ;; (Dired relies on this to recognise a whole-directory listing).  Do NOT
  ;; use `emacs-sftp--basename', which strips the trailing slash.
  (let ((path (emacs-sftp-loc-path (emacs-sftp-parse name))))
    (if (string-match "[^/]*\\'" path) (match-string 0 path) "")))

(defun emacs-sftp-handle-directory-file-name (name)
  (let ((loc (emacs-sftp-parse name)))
    (emacs-sftp--loc-name
     loc (emacs-sftp--strip-trailing-slash (emacs-sftp-loc-path loc)))))

(defun emacs-sftp-handle-file-name-as-directory (name)
  (let* ((loc (emacs-sftp-parse name))
         (path (emacs-sftp-loc-path loc)))
    (emacs-sftp--loc-name
     loc (if (string-suffix-p "/" path) path (concat path "/")))))

(defun emacs-sftp-handle-unhandled-file-name-directory (&rest _)
  temporary-file-directory)

(defun emacs-sftp-handle-file-remote-p (file &optional identification _connected)
  (let ((loc (emacs-sftp-parse (if (emacs-sftp--url-p file)
                                   file
                                 (expand-file-name file)))))
    (pcase identification
      ('method "sftp")
      ('user (emacs-sftp-loc-user loc))
      ('host (emacs-sftp-loc-host loc))
      ('localname (emacs-sftp-loc-path loc))
      (_ (emacs-sftp--make-name (emacs-sftp-loc-user loc)
                                (emacs-sftp-loc-host loc)
                                (emacs-sftp-loc-port loc) "")))))

;; --- predicates & attributes ---

(defun emacs-sftp--id-to-int (id)
  "Convert a numeric uid/gid string ID to an integer; leave names as-is."
  (cond ((integerp id) id)
        ((and (stringp id) (string-match-p "\\`[0-9]+\\'" id))
         (string-to-number id))
        (t id)))

(defun emacs-sftp-handle-file-attributes (filename &optional id-format)
  ;; ATTRS from the ls listing carry uid/gid as strings.  With the default
  ;; \\='integer id-format (used e.g. by `backup-buffer', which does
  ;; `(<= (file-attribute-user-id attr) N)') callers require *numbers*, so
  ;; convert numeric ids unless the caller explicitly asked for \\='string.
  (let ((attrs (emacs-sftp--attributes
                (emacs-sftp-parse (expand-file-name filename)))))
    (when attrs
      (if (eq id-format 'string)
          attrs
        (let ((a (copy-sequence attrs)))
          (setf (nth 2 a) (emacs-sftp--id-to-int (nth 2 a)))
          (setf (nth 3 a) (emacs-sftp--id-to-int (nth 3 a)))
          a)))))

(defun emacs-sftp-handle-file-exists-p (filename)
  (and (emacs-sftp-handle-file-attributes filename) t))

(defun emacs-sftp-handle-file-directory-p (filename)
  (eq (car (emacs-sftp-handle-file-attributes filename)) t))

(defun emacs-sftp-handle-file-regular-p (filename)
  (let ((a (emacs-sftp-handle-file-attributes filename)))
    (and a (null (car a)))))

(defun emacs-sftp-handle-file-symlink-p (filename)
  (let ((a (emacs-sftp-handle-file-attributes filename)))
    (and a (stringp (car a)) (car a))))

(defun emacs-sftp-handle-file-readable-p (filename)
  (emacs-sftp-handle-file-exists-p filename))

(defun emacs-sftp-handle-file-executable-p (filename)
  (let ((m (emacs-sftp-handle-file-modes filename)))
    (and m (/= 0 (logand m #o111)))))

(defun emacs-sftp-handle-file-accessible-directory-p (filename)
  (emacs-sftp-handle-file-directory-p filename))

(defun emacs-sftp-handle-file-writable-p (filename)
  (let ((name (expand-file-name filename)))
    (if (emacs-sftp-handle-file-exists-p name)
        t
      (emacs-sftp-handle-file-directory-p
       (file-name-directory (directory-file-name name))))))

(defun emacs-sftp--mode-string-to-int (s)
  "Convert a 10-character mode string S into an integer mode."
  (let ((m 0) (perms (substring s 1 10)))
    (dotimes (i 9)
      (when (memq (aref perms i) '(?r ?w ?x ?s ?t))
        (setq m (logior m (ash 1 (- 8 i))))))
    (when (memq (aref perms 2) '(?s ?S)) (setq m (logior m #o4000)))
    (when (memq (aref perms 5) '(?s ?S)) (setq m (logior m #o2000)))
    (when (memq (aref perms 8) '(?t ?T)) (setq m (logior m #o1000)))
    m))

(defun emacs-sftp-handle-file-modes (filename &optional _flag)
  (let ((a (emacs-sftp-handle-file-attributes filename)))
    (when a (emacs-sftp--mode-string-to-int (nth 8 a)))))

(defun emacs-sftp-handle-set-file-modes (filename mode &optional _flag)
  (let* ((loc (emacs-sftp-parse (expand-file-name filename)))
         (conn (emacs-sftp--get-connection loc))
         (out (emacs-sftp--send
               conn (format "chmod %o %s"
                            (logand mode #o7777)
                            (emacs-sftp--quote (emacs-sftp-loc-path loc))))))
    (emacs-sftp--check-error out (format "chmod %s" filename))
    (emacs-sftp--invalidate filename)
    nil))

;; ACL / SELinux are not carried over sftp; report "none" so the
;; extended-attribute machinery (used by `backup-buffer') no-ops cleanly
;; and falls back to `set-file-modes'.
(defun emacs-sftp-handle-file-acl (_filename) nil)
(defun emacs-sftp-handle-file-selinux-context (_filename) (list nil nil nil nil))
(defun emacs-sftp-handle-set-file-acl (_filename _acl) nil)
(defun emacs-sftp-handle-set-file-selinux-context (_filename _context) nil)

(defun emacs-sftp-handle-file-newer-than-file-p (a b)
  (let ((ta (nth 5 (ignore-errors (emacs-sftp-handle-file-attributes a))))
        (tb (nth 5 (ignore-errors (emacs-sftp-handle-file-attributes b)))))
    (cond ((null ta) nil)
          ((null tb) t)
          (t (time-less-p tb ta)))))

(defun emacs-sftp-handle-vc-registered (_file) nil)
(defun emacs-sftp-handle-verify-visited-file-modtime (&optional _buf) t)
(defun emacs-sftp-handle-set-visited-file-modtime (&optional _time) nil)
(defun emacs-sftp-handle-file-name-case-insensitive-p (_file) nil)

(defun emacs-sftp-handle-dired-uncache (dir)
  (emacs-sftp--invalidate (file-name-as-directory (expand-file-name dir))))

(defun emacs-sftp-handle-access-file (filename string)
  (unless (emacs-sftp-handle-file-exists-p filename)
    (signal 'file-missing (list string filename)))
  nil)

;; --- directory contents & completion ---

(defun emacs-sftp--entries (dir)
  "Return the parsed listing for directory name DIR (an sftp URL)."
  (emacs-sftp--list-directory (emacs-sftp-parse (expand-file-name dir))))

(defun emacs-sftp-handle-directory-files
    (dir &optional full match nosort &rest _)
  (let* ((edir (file-name-as-directory (expand-file-name dir)))
         (names (append '("." "..") (mapcar #'car (emacs-sftp--entries dir)))))
    (when match
      (setq names (cl-remove-if-not (lambda (n) (string-match-p match n)) names)))
    (unless nosort
      (setq names (sort names #'string<)))
    (if full (mapcar (lambda (n) (concat edir n)) names) names)))

(defun emacs-sftp-handle-directory-files-and-attributes
    (dir &optional full match nosort id-format &rest _)
  (mapcar (lambda (n)
            (cons n (emacs-sftp-handle-file-attributes
                     (concat (file-name-as-directory (expand-file-name dir)) n)
                     id-format)))
          (emacs-sftp-handle-directory-files dir full match nosort)))

(defun emacs-sftp-handle-file-name-all-completions (file dir)
  (let (result)
    (dolist (entry (emacs-sftp--entries dir))
      (let ((name (car entry)))
        (when (string-prefix-p file name)
          (push (if (eq (car (cdr entry)) t) (concat name "/") name) result))))
    (nreverse result)))

(defun emacs-sftp-handle-file-name-completion (file dir &optional predicate)
  ;; Pass the candidates as a plain list of strings, so PREDICATE (which
  ;; `read-file-name' supplies) is applied to each *string* -- not to an
  ;; alist cons, which would fail with e.g. (stringp ("aboutroom.c")).
  (try-completion
   file
   (emacs-sftp-handle-file-name-all-completions file dir)
   predicate))

(defun emacs-sftp-handle-insert-directory
    (file switches &optional _wildcard full-directory-p)
  (let* ((name (expand-file-name file))
         (loc (emacs-sftp-parse name)))
    (if full-directory-p
        (let* ((conn (emacs-sftp--get-connection loc))
               (out (emacs-sftp--send
                     conn (format "ls -la %s"
                                  (emacs-sftp--quote (emacs-sftp-loc-path loc))))))
          (emacs-sftp--check-error out "listing directory")
          (setq out (replace-regexp-in-string "\r" "" out))
          (setq out (mapconcat #'emacs-sftp--normalize-ls-line
                               (split-string out "\n") "\n"))
          (insert out)
          (unless (bolp) (insert "\n")))
      ;; single-file (non -d) listing
      (let ((a (emacs-sftp--attributes loc)))
        (when a
          (insert (format "%s %3d %-8s %-8s %8d %s %s\n"
                          (nth 8 a) (nth 1 a) (nth 2 a) (nth 3 a) (nth 7 a)
                          (format-time-string "%b %e %H:%M" (nth 5 a))
                          (emacs-sftp--basename (emacs-sftp-loc-path loc)))))))
    (ignore switches)))

;; --- reading & writing ---

(defun emacs-sftp-handle-file-local-copy (filename)
  (let* ((loc (emacs-sftp-parse (expand-file-name filename)))
         (tmp (make-temp-file "emacs-sftp")))
    (condition-case err
        (progn (emacs-sftp--get loc tmp) tmp)
      (error (ignore-errors (delete-file tmp))
             (signal (car err) (cdr err))))))

(defun emacs-sftp-handle-insert-file-contents
    (filename &optional visit beg end replace)
  (barf-if-buffer-read-only)
  (let (local)
    (condition-case err
        (setq local (emacs-sftp-handle-file-local-copy filename))
      (file-missing
       ;; Visiting a nonexistent file.  The C primitive sets up the buffer
       ;; as visiting FILENAME *before* signalling, and `find-file-noselect'
       ;; relies on `buffer-file-name' being set when it handles the error
       ;; (otherwise `(file-truename nil)' blows up).  Mirror that.
       (when visit
         (setq buffer-file-name filename)
         (set-buffer-modified-p nil))
       (signal (car err) (cdr err))))
    (unwind-protect
        (let ((result (let ((jka-compr-inhibit t))
                        (insert-file-contents local visit beg end replace))))
          (when visit
            (setq buffer-file-name filename)
            (set-buffer-modified-p nil))
          (list filename (nth 1 result)))
      (ignore-errors (delete-file local)))))

(defun emacs-sftp-handle-write-region
    (start end filename &optional append visit lockname mustbenew)
  (setq filename (expand-file-name filename))
  (when (and mustbenew (emacs-sftp-handle-file-exists-p filename)
             (or (eq mustbenew 'excl)
                 (not (y-or-n-p (format "File %s exists; overwrite? " filename)))))
    (signal 'file-already-exists (list "File exists" filename)))
  (let ((loc (emacs-sftp-parse filename))
        (tmp (make-temp-file "emacs-sftp")))
    (unwind-protect
        (progn
          (when (and append (emacs-sftp-handle-file-exists-p filename))
            (emacs-sftp--get loc tmp))
          (let ((coding-system-for-write
                 (or coding-system-for-write buffer-file-coding-system)))
            (write-region start end tmp append 'quiet))
          (emacs-sftp--put tmp loc))
      (ignore-errors (delete-file tmp)))
    (emacs-sftp--invalidate filename)
    (when (stringp visit)
      (setq buffer-file-name visit))
    (when (or (eq visit t) (stringp visit))
      (set-buffer-modified-p nil))
    (when (and (null visit) (not (called-interactively-p 'interactive)))
      (message "Wrote %s" filename))
    (ignore lockname)
    nil))

;; --- mutating operations ---

(defun emacs-sftp-handle-make-directory (dir &optional parents)
  (let* ((name (expand-file-name dir))
         (loc (emacs-sftp-parse name))
         (conn (emacs-sftp--get-connection loc)))
    (when parents
      (let ((path "") (comps (split-string (emacs-sftp-loc-path loc) "/" t)))
        (dolist (c comps)
          (setq path (concat path "/" c))
          (emacs-sftp--send conn (format "mkdir %s" (emacs-sftp--quote path))))))
    (unless parents
      (let ((out (emacs-sftp--send
                  conn (format "mkdir %s"
                               (emacs-sftp--quote (emacs-sftp-loc-path loc))))))
        (emacs-sftp--check-error out (format "creating %s" name))))
    (emacs-sftp--invalidate name)
    nil))

(defun emacs-sftp-handle-delete-file (filename &optional _trash)
  (let* ((name (expand-file-name filename))
         (loc (emacs-sftp-parse name))
         (conn (emacs-sftp--get-connection loc))
         (out (emacs-sftp--send
               conn (format "rm %s"
                            (emacs-sftp--quote (emacs-sftp-loc-path loc))))))
    (emacs-sftp--check-error out (format "deleting %s" name))
    (emacs-sftp--invalidate name)
    nil))

(defun emacs-sftp-handle-delete-directory (dir &optional recursive _trash)
  (let* ((name (file-name-as-directory (expand-file-name dir)))
         (loc (emacs-sftp-parse name))
         (conn (emacs-sftp--get-connection loc)))
    (when recursive
      (dolist (entry (emacs-sftp--entries name))
        (let ((child (concat name (car entry))))
          (if (eq (car (cdr entry)) t)
              (emacs-sftp-handle-delete-directory child t)
            (emacs-sftp-handle-delete-file child)))))
    (let ((out (emacs-sftp--send
                conn (format "rmdir %s"
                             (emacs-sftp--quote
                              (emacs-sftp--strip-trailing-slash
                               (emacs-sftp-loc-path loc)))))))
      (emacs-sftp--check-error out (format "removing directory %s" name)))
    (emacs-sftp--invalidate name)
    nil))

(defun emacs-sftp-handle-rename-file (from to &optional ok-if-exists)
  (let* ((from* (expand-file-name from))
         (to* (expand-file-name to))
         (from-loc (and (emacs-sftp--url-p from*) (emacs-sftp-parse from*)))
         (to-loc (and (emacs-sftp--url-p to*) (emacs-sftp-parse to*))))
    (when (and (not ok-if-exists)
               (emacs-sftp--url-p to*)
               (emacs-sftp-handle-file-exists-p to*))
      (signal 'file-already-exists (list "File exists" to*)))
    (if (and from-loc to-loc
             (equal (emacs-sftp--loc-key from-loc) (emacs-sftp--loc-key to-loc)))
        ;; same server: a real server-side rename
        (let* ((conn (emacs-sftp--get-connection from-loc))
               (out (emacs-sftp--send
                     conn (format "rename %s %s"
                                  (emacs-sftp--quote (emacs-sftp-loc-path from-loc))
                                  (emacs-sftp--quote (emacs-sftp-loc-path to-loc))))))
          (emacs-sftp--check-error out (format "renaming %s" from*)))
      ;; cross-machine: copy then delete the source
      (emacs-sftp-handle-copy-file from* to* ok-if-exists t)
      (if from-loc
          (emacs-sftp-handle-delete-file from*)
        (delete-file from*)))
    (emacs-sftp--invalidate from*)
    (emacs-sftp--invalidate to*)
    nil))

(defun emacs-sftp-handle-copy-file
    (from to &optional ok-if-exists _keep-time _preserve-uid _preserve-perm)
  (let* ((from* (expand-file-name from))
         (to* (expand-file-name to))
         (from-r (emacs-sftp--url-p from*))
         (to-r (emacs-sftp--url-p to*)))
    (when (and (not ok-if-exists)
               (if to-r (emacs-sftp-handle-file-exists-p to*) (file-exists-p to*)))
      (signal 'file-already-exists (list "File exists" to*)))
    (cond
     ((and from-r to-r)
      (let ((tmp (make-temp-file "emacs-sftp")))
        (unwind-protect
            (progn (emacs-sftp--get (emacs-sftp-parse from*) tmp)
                   (emacs-sftp--put tmp (emacs-sftp-parse to*)))
          (ignore-errors (delete-file tmp)))))
     (from-r (emacs-sftp--get (emacs-sftp-parse from*) to*))
     (to-r   (emacs-sftp--put from* (emacs-sftp-parse to*))))
    (when to-r (emacs-sftp--invalidate to*))
    nil))


;;;; Dispatcher & registration ----------------------------------------------

(setq emacs-sftp--handler-alist
      '((expand-file-name . emacs-sftp-handle-expand-file-name)
        (substitute-in-file-name . emacs-sftp-handle-substitute-in-file-name)
        (file-truename . emacs-sftp-handle-file-truename)
        (abbreviate-file-name . emacs-sftp-handle-abbreviate-file-name)
        (file-name-directory . emacs-sftp-handle-file-name-directory)
        (file-name-nondirectory . emacs-sftp-handle-file-name-nondirectory)
        (directory-file-name . emacs-sftp-handle-directory-file-name)
        (file-name-as-directory . emacs-sftp-handle-file-name-as-directory)
        (unhandled-file-name-directory
         . emacs-sftp-handle-unhandled-file-name-directory)
        (file-remote-p . emacs-sftp-handle-file-remote-p)
        (file-attributes . emacs-sftp-handle-file-attributes)
        (file-exists-p . emacs-sftp-handle-file-exists-p)
        (file-directory-p . emacs-sftp-handle-file-directory-p)
        (file-regular-p . emacs-sftp-handle-file-regular-p)
        (file-symlink-p . emacs-sftp-handle-file-symlink-p)
        (file-readable-p . emacs-sftp-handle-file-readable-p)
        (file-executable-p . emacs-sftp-handle-file-executable-p)
        (file-accessible-directory-p
         . emacs-sftp-handle-file-accessible-directory-p)
        (file-writable-p . emacs-sftp-handle-file-writable-p)
        (file-modes . emacs-sftp-handle-file-modes)
        (set-file-modes . emacs-sftp-handle-set-file-modes)
        (file-acl . emacs-sftp-handle-file-acl)
        (file-selinux-context . emacs-sftp-handle-file-selinux-context)
        (set-file-acl . emacs-sftp-handle-set-file-acl)
        (set-file-selinux-context . emacs-sftp-handle-set-file-selinux-context)
        (file-newer-than-file-p . emacs-sftp-handle-file-newer-than-file-p)
        (file-name-case-insensitive-p
         . emacs-sftp-handle-file-name-case-insensitive-p)
        (vc-registered . emacs-sftp-handle-vc-registered)
        (verify-visited-file-modtime
         . emacs-sftp-handle-verify-visited-file-modtime)
        (set-visited-file-modtime . emacs-sftp-handle-set-visited-file-modtime)
        (dired-uncache . emacs-sftp-handle-dired-uncache)
        (access-file . emacs-sftp-handle-access-file)
        (directory-files . emacs-sftp-handle-directory-files)
        (directory-files-and-attributes
         . emacs-sftp-handle-directory-files-and-attributes)
        (file-name-all-completions
         . emacs-sftp-handle-file-name-all-completions)
        (file-name-completion . emacs-sftp-handle-file-name-completion)
        (insert-directory . emacs-sftp-handle-insert-directory)
        (file-local-copy . emacs-sftp-handle-file-local-copy)
        (insert-file-contents . emacs-sftp-handle-insert-file-contents)
        (write-region . emacs-sftp-handle-write-region)
        (make-directory . emacs-sftp-handle-make-directory)
        (delete-file . emacs-sftp-handle-delete-file)
        (delete-directory . emacs-sftp-handle-delete-directory)
        (rename-file . emacs-sftp-handle-rename-file)
        (copy-file . emacs-sftp-handle-copy-file)))

(defun emacs-sftp-run-real-handler (operation args)
  "Run OPERATION with ARGS, bypassing the emacs-sftp handler."
  (let ((inhibit-file-name-handlers
         (cons 'emacs-sftp-handler
               (and (eq inhibit-file-name-operation operation)
                    inhibit-file-name-handlers)))
        (inhibit-file-name-operation operation))
    (apply operation args)))

;;;###autoload
(defun emacs-sftp-handler (operation &rest args)
  "Dispatch file OPERATION with ARGS to the appropriate emacs-sftp handler."
  (let ((entry (assq operation emacs-sftp--handler-alist)))
    (if entry
        (save-match-data (apply (cdr entry) args))
      (emacs-sftp-run-real-handler operation args))))


;;;; Public entry points ----------------------------------------------------

;;;###autoload
(defun emacs-sftp-setup ()
  "Install the emacs-sftp file-name handler."
  (interactive)
  (unless (rassq 'emacs-sftp-handler file-name-handler-alist)
    (add-to-list 'file-name-handler-alist
                 (cons emacs-sftp-file-name-regexp #'emacs-sftp-handler))))

;;;###autoload
(defun emacs-sftp-unload ()
  "Remove the emacs-sftp file-name handler."
  (interactive)
  (setq file-name-handler-alist
        (rassq-delete-all 'emacs-sftp-handler file-name-handler-alist)))

;;;###autoload
(defun emacs-sftp-find-file (url)
  "Prompt for an sftp URL and visit it.
Reads URL as a plain string, so you need not clear a local directory
out of the minibuffer first."
  (interactive "ssftp URL (e.g. sftp:/user@host#port:.): ")
  (find-file url))

;;;###autoload
(defun emacs-sftp-cleanup-connections ()
  "Close all open sftp connections."
  (interactive)
  (maphash (lambda (_key conn)
             (ignore-errors
               (let ((proc (emacs-sftp-conn-process conn)))
                 (when (process-live-p proc)
                   (process-send-string proc "bye\n"))
                 (delete-process proc)
                 (kill-buffer (process-buffer proc)))))
           emacs-sftp--connections)
  (clrhash emacs-sftp--connections)
  (clrhash emacs-sftp--dir-cache)
  (message "emacs-sftp: closed all connections"))

;;;###autoload
(emacs-sftp-setup)

(provide 'emacs-sftp)

;;; emacs-sftp.el ends here
