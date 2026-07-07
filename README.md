# emacs-sftp

Edit remote files in Emacs over the OpenSSH `sftp` command — a pure Elisp
backend in the spirit of the old `ange-ftp`, but driving `sftp` instead of
`ftp`.

No TRAMP involved. A single persistent `sftp` subprocess is kept alive per
`user@host#port` and driven over a pseudo-terminal, exactly the way ange-ftp
drove `ftp`.

## Install

Put `emacs-sftp.el` on your `load-path` and:

```elisp
(require 'emacs-sftp)   ;; installs the file-name handler automatically
```

Requires the `sftp` binary (OpenSSH) on your `PATH` and Emacs 27.1+.

## Use for port 1234

```
C-x C-f sftp:/username@host.com#1234:.  RET
```

URL syntax (single slash, `sftp:/` — no `//`):

| Form | Meaning |
|------|---------|
| `sftp:/USER@HOST#PORT:/abs/path` | absolute remote path |
| `sftp:/USER@HOST#PORT:rel/path`  | relative to remote `$HOME` |
| `sftp:/USER@HOST#PORT:.`         | the remote home directory |
| `sftp:/USER@HOST:/path`          | default port 22 (omit `#PORT`) |

`.` opens the home directory in Dired; a file opens for editing. Save with
`C-x C-s` as usual. Dired, minibuffer completion (`TAB`), copy/rename/delete,
and `make-directory` all work.

### Minibuffer note

Just `C-x C-f` and type the `sftp:/…` URL. When `C-x C-f` opens with the
current local directory pre-filled, you can type the URL right after it —
`sftp:/` is recognised even mid-string (e.g. `/home/you/sftp:/host:/path`) and
the local prefix is stripped automatically, so you don't need to clear the
line first. `M-x emacs-sftp-find-file` also works and reads the URL as a plain
string.

The single-slash form deliberately avoids `//`, so Emacs' "double slash = jump
to root" minibuffer shortcut never interferes.

## Authentication

Uses your normal ssh setup. Key/agent auth works transparently. If the server
asks for a password or key passphrase you are prompted in the minibuffer
(once per connection per session). Unknown host keys are auto-accepted after
asking ssh. `ftp.vikingmud.org` uses password auth, so expect one password
prompt the first time you open a file there in a session.

## Commands

| Command | Action |
|---------|--------|
| `M-x emacs-sftp-find-file` | Visit an sftp URL (mangle-proof prompt) |
| `M-x emacs-sftp-cleanup-connections` | Close all open sftp connections |
| `M-x emacs-sftp-setup` / `emacs-sftp-unload` | Install / remove the handler |

## Customization

| Variable | Default | Meaning |
|----------|---------|---------|
| `emacs-sftp-program` | `"sftp"` | Path to the sftp binary |
| `emacs-sftp-extra-args` | `("-oForwardAgent=no")` | Extra sftp args (port and target are appended) |
| `emacs-sftp-timeout` | `30` | Seconds to wait per command |
| `emacs-sftp-connect-timeout` | `60` | Seconds to wait for a new connection |
| `emacs-sftp-cache-ttl` | `3` | Seconds a directory listing stays cached |

## Limitations

* Remote-to-remote copy/rename across *different* hosts goes via a local temp
  file.
* No remote process execution (this is sftp, not ssh) — `shell-command` and
  friends run locally.
* File timestamps come from parsing `ls -l` and are best-effort;
  `verify-visited-file-modtime` always returns `t`, so you won't get spurious
  "file changed on disk" warnings.
* Backups work (a `name~` file is created on the server on save) and file
  modes are preserved via sftp `chmod`.  If you'd rather not write backups
  over the network, keep them local with `backup-directory-alist`, e.g.
  `(add-to-list 'backup-directory-alist '("\\`sftp:/" . "~/.emacs.d/sftp-backups/"))`.
* File times cannot be set over sftp, so `set-file-times` is a no-op.

## Tests

```
emacs -Q --batch -L . -l emacs-sftp-tests.el -f ert-run-tests-batch-and-exit
```

25 unit tests cover URL parsing (including local-prefix stripping), path
canonicalization (trailing-slash and local-vs-remote expansion), `ls -l`
parsing, mode/id conversion, and the name-manipulation handlers (no network
needed).
