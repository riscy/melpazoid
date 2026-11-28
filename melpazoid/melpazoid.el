;;; melpazoid.el --- A MELPA review tool  -*- lexical-binding: t -*-

;; Author: <https://github.com/riscy/melpazoid/graphs/contributors>
;; Maintainer: Chris Rayner <dchrisrayner@gmail.com>
;; Created: June 9 2019
;; Keywords: tools, convenience
;; URL: https://github.com/riscy/melpazoid
;; Package-Requires: ((emacs "28.1") (pkg-info "0.6") (epl "0.9"))
;; SPDX-License-Identifier: GPL-3.0-or-later
;; Version: 0.0.0

;;; Commentary:

;; A MELPA review tool to run the MELPA checklist in addition
;; to some other checks that might point to other issues.

;;; Code:

;; NOTE: avoid top-level "require"s - these can influence `melpazoid-section-byte-compile'

(defconst melpazoid-buffer "*melpazoid*" "Name of the melpazoid buffer.")
(defvar melpazoid-can-modify-buffers nil "Whether melpazoid can modify buffers.")
(defvar melpazoid--pending "" "Text that will (maybe) be appended to the report.")

(defun melpazoid-section-byte-compile (filename)
  "Wrapper for running `byte-compile-file' against FILENAME."
  (melpazoid-insert "\n━ `%s` with byte-compile using Emacs %s:"
                    (file-name-nondirectory filename)
                    emacs-version)
  (melpazoid--remove-no-compile)
  (melpazoid--kill-buffer "*Compile-Log*")
  (setq-default text-quoting-style 'grave)
  (let ((inhibit-message t)
        (load-path (append (melpazoid--package-load-paths) load-path)))
    (byte-compile-file filename))
  (with-current-buffer (get-buffer-create "*Compile-Log*")
    (goto-char (point-min))
    (forward-line 2)  ; skip past the "Compiling file..." log
    (if (eobp)
        (melpazoid-discard-pending)
      (melpazoid-insert "```")
      (melpazoid-insert
       (melpazoid--newline-trim (buffer-substring (point) (point-max))))
      (melpazoid-insert "```")
      (melpazoid-commit-pending))))

(defun melpazoid--remove-no-compile ()
  "Remove `no-byte-compile' directive.
It should only be set to t for themes."
  (save-excursion
    (when melpazoid-can-modify-buffers
      (goto-char (point-min))
      (while (re-search-forward "no-byte-compile:[\s\t]*t" nil t)
        (delete-char -1)
        (insert "nil")
        (melpazoid-insert "- Temporarily ignoring `no-byte-compile` flag")
        (save-buffer)))))

(defun melpazoid--package-load-paths ()
  "Return a list of package load-paths.
Normally these would be resolved by `package-initialize', but
running that function requires bringing in dependencies that can
affect the output of `byte-compile-file'."
  (let ((package-paths nil)
        (package-user-dir (locate-user-emacs-file "elpa")))
    (dolist (subdir (directory-files package-user-dir))
      (unless (member subdir '("." ".." "archives"))
        (push (expand-file-name subdir package-user-dir) package-paths)))
    package-paths))

(defun melpazoid--buffer-almost-empty-p ()
  "Return non-nil if current buffer is almost empty."
  (save-excursion (goto-char (point-min)) (<= (- (point-max) (point)) 3)))

(defvar checkdoc-proper-noun-list)
(defvar checkdoc-verb-check-experimental-flag)
(defun melpazoid-section-checkdoc (filename)
  "Wrapper for running `checkdoc-file' against FILENAME."
  (require 'checkdoc)
  (melpazoid-insert "\n━ `%s` with checkdoc using Emacs %s (fix *within reason*):"
                    (file-name-nondirectory filename)
                    emacs-version)
  (melpazoid--kill-buffer "*Warnings*")
  (let ((sentence-end-double-space nil)  ; be a little more lenient
        (checkdoc-proper-noun-list nil)
        (checkdoc-verb-check-experimental-flag nil)
        (inhibit-message t))
    (checkdoc-file filename))
  (if (not (get-buffer "*Warnings*"))
      (melpazoid-discard-pending)
    (let* ((issues
            (with-current-buffer "*Warnings*"
              (buffer-substring (point-min) (point-max))))
           (issues (melpazoid--newline-trim issues))
           (issues (replace-regexp-in-string "^Warning (emacs): \n" "" issues)))
      (melpazoid-insert "```")
      (melpazoid-insert issues)
      (melpazoid-insert "```")
      (melpazoid-commit-pending))))

(defvar package-archives)
(defvar package-lint-main-file)
(declare-function package-lint-current-buffer "ext:package-lint.el" t t)
(declare-function pkg-info-format-version "ext:pkg-info.el" t t)
(declare-function pkg-info-package-version "ext:pkg-info.el" t t)
(defun melpazoid-section-package-lint ()
  "Wrapper for running `package-lint' against the current buffer."
  (require 'package)
  (add-to-list 'package-archives '("melpa" . "http://melpa.org/packages/"))
  (package-initialize)
  (require 'package-lint)
  (require 'pkg-info)
  (melpazoid--kill-buffer "*Package-Lint*")
  (let ((package-lint-main-file (melpazoid--package-lint-main-file)))
    (melpazoid-insert
     "\n━ `%s` with %s%s:"
     (buffer-name)
     (melpazoid--package-lint-version)
     (if package-lint-main-file
         (format " and `package-lint-main-file` = %S" package-lint-main-file)
       "")
     (ignore-errors (package-lint-current-buffer))))
  (with-current-buffer (get-buffer-create "*Package-Lint*")
    (let ((issues
           (melpazoid--newline-trim (buffer-substring (point-min) (point-max)))))
      (if (or (string= "No issues found." issues) (string= "" issues))
          (melpazoid-discard-pending)
        (melpazoid-insert "```")
        (melpazoid-insert issues)
        (melpazoid-insert "```")
        (melpazoid-commit-pending)))))

(defun melpazoid--package-lint-version ()
  "Determine `package-lint' version number."
  (format "package-lint %s"
          (condition-case nil
              (pkg-info-format-version
               (pkg-info-package-version "package-lint"))
            (error  ; i.e. if package-lint wasn't pkg-installed
             (with-temp-buffer
               (insert-file-contents (symbol-file 'package-lint))
               (lm-version))))))

(defun melpazoid-elint ()
  "Experimental elint call."
  (melpazoid-insert "\nelint (experimental):")
  (melpazoid--kill-buffer "*Elint*")
  (elint-file (buffer-file-name))
  (with-current-buffer "*Elint*"
    (goto-char (point-min))
    (forward-line 3)
    (if (melpazoid--buffer-almost-empty-p)
        (melpazoid-discard-pending)
      (forward-line)
      (melpazoid-insert "```")
      (melpazoid-insert (buffer-substring (point) (point-max)))
      (melpazoid-insert "```")))
  (melpazoid-commit-pending))

(defun melpazoid--package-lint-main-file ()
  "Return suitable value for `package-lint-main-file'."
  (let ((package-main (getenv "PACKAGE_MAIN")))
    (cond
     ((null package-main)
      nil)
     ((string= package-main "")
      nil)
     (t package-main))))

(defun melpazoid-section-check-declare (filename)
  "Wrapper for `check-declare' against FILENAME.
NOTE: this sometimes backfires when running checks automatically inside
a Docker container, e.g. kellyk/emacs does not include the .el files."
  (melpazoid-insert "\n━ `%s` with check-declare-file using Emacs %s:"
                    (file-name-nondirectory filename)
                    emacs-version)
  (melpazoid--kill-buffer "*Check Declarations Warnings*")
  (let ((inhibit-message t))  ; hide "uncompressing xyz.el.gz"
    (check-declare-file filename))
  (with-current-buffer (get-buffer-create "*Check Declarations Warnings*")
    (if (<= (point-max) 3)
        (melpazoid-discard-pending)
      (melpazoid-insert "```")
      (melpazoid-insert
       (string-trim (buffer-substring (point-min) (point-max)) "\n"))
      (melpazoid-insert "```")
      (melpazoid-commit-pending))))

(defun melpazoid-section-miscellaneous ()
  "Section covering miscellaneous melpazoid checks."
  (melpazoid-check-maintainers)
  (melpazoid-check-commentary)
  (melpazoid-check-sharp-quotes)
  (melpazoid-check-common)
  (melpazoid-check-theme)

  (unless (equal melpazoid--pending "")
    (setq melpazoid--pending
          (format
           "\n━ `%s` with [melpazoid](https://github.com/riscy/melpazoid):\n```\n%s```\n"
           (buffer-name)
           melpazoid--pending))
    (melpazoid-commit-pending)))

(defun melpazoid-check-theme ()
  "Check that the name given to autothemer matches the filename."
  ;; autothemer
  (save-excursion
    (goto-char (point-min))
    (and (re-search-forward "(custom-theme-set-faces" nil t)
         (goto-char (point-min))
         (not (re-search-forward "(add-to-list[[:space:]\n]+'custom-theme-load-path" nil t))
         (melpazoid-insert "- Warning: No `add-to-list 'custom-theme-load-path` found"))
    (goto-char (point-min))
    (while (re-search-forward
            "(autothemer-deftheme[[:space:]\n]+\\(\\<\\w+\\>\\)" nil t)
      (let ((autothemer-name (concat (match-string 1) "-theme"))
            (basename (file-name-base (buffer-file-name))))
        (unless (string= autothemer-name basename)
          (melpazoid--annotate-line
           (format "Theme `%s` does not match filename %s.el"
                   autothemer-name basename)))))))

(defun melpazoid-check-maintainers ()
  "Check Authors/Maintainers metadata."
  (require 'lisp-mnt)
  (goto-char (point-min))
  (and (re-search-forward "^;; Author" nil t)
       (not (lm-authors))
       (melpazoid--annotate-line "FYI only: To get `(lm-authors)` to work, write `;; Author: Your Name <email/url/@handle>`"))
  (goto-char (point-min))
  (and (re-search-forward "^;; Maintainer" nil t)
       (not (lm-maintainers))
       (melpazoid--annotate-line "FYI only: To get `(lm-maintainers)` to work, write `;; Maintainer: Your Name <email/url/@handle>`")))

(defun melpazoid-section-forward-declarations ()
  "Section covering correctness of forward declarations."
  ;; forward declaring private functions and variables from an external source:
  (let* ((main-file-el (melpazoid--package-lint-main-file))
         (main-file-base
          (and main-file-el
               (string-trim-right (file-name-base main-file-el) "-mode"))))
    (when main-file-base
      (melpazoid--flag
       "(declare-function \\([^[:space:]\n]+--[^[:space:]\n]+\\)"
       "`declare-function` on external private function: compiler won't see breaking changes"
       nil nil nil nil main-file-base)
      (melpazoid--flag
       "(defvar \\([^[:space:]\n]+--[^[:space:]\n)]+\\)"
       "`defvar` on external private variable: compiler won't see breaking changes"
       nil nil nil nil main-file-base)))
  ;; forward declaring functions from a file that is already loaded:
  (goto-char (point-min))
  (while (re-search-forward "^(require[ \t\n]+'\\([^ \t\n)]+\\))" nil t)
    (let ((dependency (match-string-no-properties 1)))
      (melpazoid--flag
       (format
        "^(declare-function \\([^[:space:]\n]+\\) \"\\(?:ext:\\)?%s\\(?:[.]el\\)?\""
        (regexp-quote dependency))
       (format "Forward declaration may be unneeded given `(require '%s)`" dependency))))
  (goto-char (point-min))
  (unless (equal melpazoid--pending "")
    (setq melpazoid--pending
          (format
           "\n━ `%s` forward declarations:\n```\n%s```\n"
           (buffer-name)
           melpazoid--pending))
    (melpazoid-commit-pending)))

(defun melpazoid-check-commentary ()
  "Check the commentary."
  (require 'lisp-mnt)
  (let ((filename (file-name-nondirectory (buffer-file-name)))
        (commentary (lm-commentary)))
    (when commentary
      (when (and
             (< (length commentary) 20)
             (string= filename (or (melpazoid--package-lint-main-file) filename)))
        (melpazoid-insert "- `;;; Commentary` in main file should not be a stub"))
      (when (and
             (< (length commentary) 80)
             (let ((case-fold-search t))
               (string-match "See .*README" commentary)))
        (melpazoid-insert "- `;;; Commentary` should not just redirect to a README"))
      (when (and
             (< (length commentary) 80)
             (let ((case-fold-search t))
               (string-match "See https://*" commentary)))
        (melpazoid-insert "- `;;; Commentary` should not just redirect to a URL"))
      (with-temp-buffer
        (insert commentary)
        (goto-char 0)
        (if (re-search-forward ".\\{90\\}" nil t)
            (melpazoid-insert
             "- `;;; Commentary` is much wider than 80 characters"))
        (goto-char 0)
        (if (re-search-forward "^T[Oo][Dd][Oo]" nil t)
            (melpazoid-insert
             "- You can separate TODOs from package `;;; Commentary:` with a `;;; TODO:` section"))
        (goto-char 0)
        (if (re-search-forward "^;;;;" nil t)
            (melpazoid-insert
             "- `;;; Commentary` decoration like `;;;;...` will appear downstream"))))))

(defun melpazoid-check-mixed-indentation ()
  "Check for a mix of tabs and spaces."
  (goto-char (point-min))
  (if (re-search-forward "^[\t]+[ ]+" nil t)
      (melpazoid--annotate-line
       "Mixed tab/space indentation, consider `(setq indent-tabs-mode nil)` in your personal config")))

(defun melpazoid-check-sharp-quotes ()
  "Check for missing sharp quotes."
  (melpazoid--flag
   "#'(lambda " "There is no need to quote lambdas (neither #' nor ')")
  (melpazoid--flag
   "[^#]'(lambda " "Quoting this lambda may prevent it from being compiled")
  (let ((msg "It's safer to sharp-quote the names of existing functions; use `#'`"))
    (melpazoid--flag "(apply-on-rectangle '[^,]" msg)
    (melpazoid--flag "(apply-partially '[^,]" msg)
    (melpazoid--flag "(apply '[^,]" msg)
    (melpazoid--flag "(cancel-function-timers '[^,]" msg)
    (melpazoid--flag "(disassemble '" msg)
    (melpazoid--flag "(seq-do '[^,]" msg)
    (melpazoid--flag "(seq-do-indexed '[^,]" msg)
    (melpazoid--flag "(seq-filter '[^,]" msg)
    (melpazoid--flag "(seq-mapcat '[^,]" msg)
    (melpazoid--flag "(seq-map '[^,]" msg)
    (melpazoid--flag "(seq-map-indexed '[^,]" msg)
    (melpazoid--flag "(seq-mapn '[^,]" msg)
    (melpazoid--flag "(mapconcat '[^,]" msg)
    (melpazoid--flag "(setq indent-line-function '[^,]" msg)
    (melpazoid--flag "(setq-local indent-line-function '[^,]" msg)
    (melpazoid--flag "(map-filter '[^,]" msg)
    (melpazoid--flag "(map-remove '[^,]" msg)
    (melpazoid--flag "(mapcar '[^,]" msg)
    (melpazoid--flag "(funcall '[^,]" msg)
    (melpazoid--flag "(cl-assoc-if '[^,]" msg)
    (melpazoid--flag "(call-interactively '" msg)
    (melpazoid--flag "(callf '[^,]" msg)
    (melpazoid--flag "(run-at-time[^(#]*[^#]'" msg)
    (melpazoid--flag "(seq-find '" msg)
    (melpazoid--flag "(add-hook '[^[:space:]]+ '[^(]" msg)
    (melpazoid--flag "(remove-hook '[^[:space:]]+ '" msg)
    (melpazoid--flag "(advice-add '[^#)]*)" msg)
    (melpazoid--flag "(advice-remove '[^#)]*)" msg)
    (melpazoid--flag "(defalias '[^[:space:]]+ '[^#()]*)" msg)
    (melpazoid--flag "(define-obsolete-function-alias '[[:graph:]]+ '[[:graph:]]" msg)
    (melpazoid--flag "(run-with-idle-timer[^(#]*[^#]'" msg)))

(defun melpazoid-check-picky ()
  "Check for other common issues and antipatterns (noisy/picky edition)."
  (melpazoid-check-mixed-indentation)
  (melpazoid--flag "(format (concat" "Can the `format` and `concat` be combined?") ; nofmt
  (melpazoid--flag "format-time-string .*%H:%M:%S" "FYI only: %T is equivalent to %H:%M:%S in time strings" nil nil t) ; nofmt
  (melpazoid--flag "format-time-string .*%m/%d/%y" "FYI only: %D is equivalent to %m/%d/%y in time strings" nil nil t) ; nofmt
  (melpazoid--flag "format-time-string .*%+4Y-%m-%d" "FYI only: %F is equivalent to %+4Y-%m-%d in time strings" nil nil t) ; nofmt
  (melpazoid--flag "format-time-string .*%Y-%m-%d" "FYI only: %F is equivalent to %Y-%m-%d in time strings" nil nil t) ; nofmt
  (melpazoid--flag "format-time.string .*%H:%M[^:]" "FYI only: %R is equivalent to %H:%M in time strings" nil nil t)
  (melpazoid--flag "^(autoload" "It may be simpler to just `require` this dependency") ; nofmt
  (melpazoid--flag "http://" "Prefer `https` over `http` if possible ([why?](https://news.ycombinator.com/item?id=22933774))" nil t t) ; nofmt
  (melpazoid--flag "(when (not " "Optionally use `unless ...` instead of `when (not ...)`") ; nofmt
  (melpazoid--flag "(when (null " "Optionally use `unless ...` instead of `when (null ...)`") ; nofmt
  (melpazoid--flag "(not (null " "It may be possible to collapse this double negation (`not` aliases `null`)") ; nofmt
  (melpazoid--flag "line-number-at-pos" "line-number-at-pos is surprisingly slow on Emacs<31")
  (melpazoid--flag ")\n\n\n+(" "Prefer one blank line between this top-level form and the next") ; nofmt
  (melpazoid--flag ";; Package-Version" "Prefer `;; Version` over `;; Package-Version` (MELPA automatically adds `Package-Version`)" nil t nil t) ; nofmt
  (melpazoid--flag "^;;; Commentary:\n;;\n" "Use a blank line instead of `;;` by itself under your `;;; Commentary` header"))

(defun melpazoid-check-common ()
  "Check for other common issues and antipatterns."
  ;; comment style
  (melpazoid--flag "^ ;[^;]" "Single-line comments should usually begin with `;;`" t nil) ; nofmt
  (melpazoid--flag "\n\\(;;;\\) .*\n;;; " "Triple semicolons `;;;` are usually for section headings like: `;;; Heading:`" t nil) ; no fmt
  ;; function signatures
  (melpazoid--flag "(defun [^ ,]+(" "No space between the function name and argument list" t)
  (melpazoid--flag "(cl-defun [^ ,]+(" "No space between the function name and argument list" t)
  (melpazoid--flag "(defmacro [^ ,]+(" "No space between the macro name and argument list" t)
  (melpazoid--flag "\n.*\\(lexical-binding\\):" "`lexical-binding` must be on the end of the first line" nil t)
  (melpazoid--flag "(with-temp-buffer (set-buffer " "Either `with-temp-buffer` or `set-buffer` is unnecessary here") ; nofmt
  (melpazoid--flag "Copyright.*Free Software Foundation" "Have you done the paperwork to assign this copyright?  https://www.fsf.org/blogs/licensing/FSF-copyright-handling" nil t nil t) ; nofmt
  (melpazoid--flag "This file is part of GNU Emacs." "This may be a copy-paste error?" nil t nil t)
  (melpazoid--flag "`[A-Z]{2,}'" "Variables in docstrings only need to be capitalized, not back/front-quoted" nil nil t) ; nofmt
  ;; when byte-compiling, `byte-compile-docstring-max-column' is the
  ;; "recommended maximum width of doc string lines" which is overriden by
  ;; `fill-column' if `fill-column' is bigger.  but when running
  ;; `fill-paragraph', `fill-column' is ignored in favor of
  ;; `emacs-lisp-docstring-fill-column'.
  (melpazoid--flag ";; fill-column:" "Prefer `byte-compile-docstring-max-column` over `fill-column`" nil t) ; nofmt
  ;; paths
  (melpazoid--flag "~/.emacs" "Prefer  `user-emacs-directory` over `~/.emacs`" nil nil t) ; nofmt
  (melpazoid--flag "~/.emacs.el" "Prefer `user-emacs-directory` over `~/.emacs.el`" nil nil t) ; nofmt
  (melpazoid--flag "~/.emacs.d/init.el" "Prefer `user-emacs-directory` over `~/.emacs.d/init.el`" nil nil t) ; nofmt
  (melpazoid--flag "~/.config/emacs" "Prefer `user-emacs-directory` over `~/.config/emacs`" nil nil t) ; nofmt
  (melpazoid--flag "\"/tmp/" "Use Emacs 26.1's `(temporary-file-directory)` instead of /tmp in code") ; nofmt
  ;; possible hacks
  (melpazoid--flag "^(fset" "Ensure this top-level `fset` isn't being used as a surrogate `defalias` or `define-obsolete-function-alias`") ; nofmt
  (melpazoid--flag "(fmakunbound" "`fmakunbound` should rarely occur in packages") ; nofmt
  (melpazoid--flag "(with-no-warnings" "Avoid `with-no-warnings` in production code; handle the root cause whenever possible") ; nofmt
  (melpazoid--flag "(with-suppressed-warnings" "Avoid `with-suppressed-warnings` in production code; handle the root cause whenever possible") ; nofmt
  (melpazoid--flag "(ignore-errors" "Avoid `ignore-errors` in production code; handle a specific root cause when possible (q.v. `ignore-error` singular)") ; nofmt
  (melpazoid--flag "([^ ]*read-string \"[^\"]+[^ \"]\")" "`read-string` prompts should often end with a space" t) ; nofmt
  (melpazoid--flag "(string-match[^(](symbol-name" "Prefer to use `eq` on symbols") ; nofmt
  (melpazoid--flag "(defcustom [^ ]*--" "Customizable variables shouldn't be private" t) ; nofmt
  ;; scoping
  (melpazoid--flag "(eval-when-compile (progn" "No `progn` required under `eval-when-compile`") ; nofmt
  (melpazoid--flag "(ignore-errors (progn" "No `progn` required under `ignore-errors`") ; nofmt
  (melpazoid--flag "(unless .+ (progn" "`unless` body does not need to be wrapped in `progn`") ; nofmt
  (melpazoid--flag "(ignore-errors (re-search-[fb]" "Use `re-search-*`'s NOERROR argument") ; nofmt
  (melpazoid--flag "(setq inhibit-read-only t" "Use `(let ((inhibit-read-only t)) ...)`") ; nofmt
  (melpazoid--flag "(ignore-errors (search-[fb]" "Use `search-*`'s NOERROR argument") ; nofmt
  (melpazoid--flag "(ignore-errors (require '" "Use `require`'s NOERROR argument") ; nofmt
  (melpazoid--flag "(ignore-errors (line-move" "Use `line-move`'s NOERROR argument") ; nofmt
  (melpazoid--flag "(ignore-errors (load" "Use `load`'s NOERROR argument") ; nofmt
  (melpazoid--flag "(ignore-errors (word-search-forward" "Use `word-search-forward`'s NOERROR argument") ; nofmt
  ;; simplified conditionals
  (melpazoid--flag "([<>eq/=]+ (point) (line-beginning-position))" "Could this point/line-beginning-position comparison use `bolp`?") ; nofmt
  (melpazoid--flag "([<>eq/=]+ (point) (line-end-position))" "Could this point/line-end-position comparison use `eolp`?") ; nofmt
  (melpazoid--flag "([<>eq/=]+ (point) (point-at-bol))" "Could this `point`/`point-at-bol` comparison use `bolp`?") ; nofmt
  (melpazoid--flag "([<>eq/=]+ (point) (point-at-eol))" "Could this `point`/`point-at-eol` comparison use `eolp`?") ; nofmt
  (melpazoid--flag "([<>eq/=]+ (point) (pos-bol))" "Could this `point`/`pos-bol` comparison use `bolp`?") ; nofmt
  (melpazoid--flag "([<>eq/=]+ (point) (pos-eol))" "Could this `point`/`pos-eol` comparison use `eolp`?") ; nofmt
  (melpazoid--flag "([<>eq/=]+ (point) (point-max))" "Could this `point`/`point-max` comparison use `eobp`?") ; nofmt
  (melpazoid--flag "([<>eq/=]+ (point) (point-min))" "Could this `point`/`point-min` comparison use `bobp`?") ; nofmt
  (melpazoid--flag "(goto-char (point-at-bol))" "Consider `beginning-of-line`")
  (melpazoid--flag "(goto-char (point-at-eol))" "Consider `end-of-line`")
  (melpazoid--flag "(goto-char (line-beginning-position))" "Consider `beginning-of-line`") ; nofmt
  (melpazoid--flag "(goto-char (line-end-position))" "Consider `end-of-line`")
  (melpazoid--flag "(goto-char (pos-bol))" "Consider `beginning-of-line`")
  (melpazoid--flag "(goto-char (pos-eol))" "Consider `end-of-line`")
  (melpazoid--flag "(progn (beginning-of-line) (point))" "Consider `pos-bol`") ; nofmt
  (melpazoid--flag "(progn (end-of-line) (point))" "Consider `pos-eol`") ; nofmt
  ;; boolean expressions
  (melpazoid--flag "(eq [^()]*\\<nil\\>.*)" "You can use `null` (or `not`) instead of `eq`")
  (melpazoid--flag "(not (not " "Collapse this double negation or use `(not (null x))` to disambiguate a bool cast") ; nofmt
  (melpazoid--flag "(null (not " "Collapse this double negation or use `(not (null x))` to disambiguate a bool cast") ; nofmt
  (melpazoid--flag "(unless (not " "Use `when ...` instead of `unless (not ...)`") ; nofmt
  (melpazoid--flag "(unless (null " "Use `when ...` instead of `unless (null ...)`") ; nofmt
  ;; working with modes
  (melpazoid--flag "(defun [^ ]-mode" "Use `define-minor-mode` or `define-derived-mode`" t) ; nofmt
  (melpazoid--flag "(equal major-mode \"" "Prefer e.g. `(derived-mode-p 'xyz)` over string comparison") ; nofmt
  (melpazoid--flag "(eq major-mode '" "You may want to consider `(derived-mode-p 'xyz)`") ; nofmt
  (melpazoid--flag "(setq mode-name \"" "`setq mode-name` is unnecessary if you use `define-derived-mode`") ; nofmt
  (melpazoid--flag "(string-equal major-mode" "Prefer `(derived-mode-p 'xyz)`")
  (melpazoid--flag "(string= major-mode" "Prefer `(derived-mode-p 'xyz)`")
  (melpazoid--flag "lighter \"[^\"]+ \"" "Lighter should start, but not end, with a space" t) ; nofmt
  (melpazoid--flag "lighter \"[^ \"]" "Lighter should start with a space" t)
  (melpazoid--flag "(setq auto-mode-alist" "Prefer `(add-to-list 'auto-mode-alist ...)`") ; nofmt
  (melpazoid--flag "(push '([^)]+) auto-mode-alist)" "Prefer `(add-to-list 'auto-mode-alist ...)`")
  ;; modifying Emacs on load
  ;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Coding-Conventions.html
  (melpazoid--flag "^(add-hook" "Loading a package should rarely add hooks" nil t) ; nofmt
  (melpazoid--flag "(add-to-list 'auto-mode-alist.*\\$" "Terminate auto-mode-alist entries with `\\\\'`") ; nofmt
  (melpazoid--flag "^(advice-add" "Prefer a minor mode to top-level advice. If you can't, ensure you support `(unload-feature)`" nil t) ; nofmt
  (melpazoid--flag "^(defadvice" "Prefer a minor mode to top-level advice. If you can't, ensure you support `(unload-feature)`" nil t) ; nofmt
  (melpazoid--flag "^(setq " "Top-level `setq` should usually be replaced by `defvar` or `defconst`") ; nofmt
  (melpazoid--flag "^(setq-default " "Top-level `setq-default` should usually be replaced by `defvar-local`") ; nofmt
  (melpazoid--flag "^(make-variable-buffer-local" "Prefer `defvar-local`, or `defcustom` with `:local t`") ; nofmt
  ;; Testing at load-time
  (melpazoid--flag "^(cl-assert" "Top-level `cl-assert` should go in a dedicated test suite") ; nofmt
  ;; Keybindings
  ;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Tips-for-Defining.html
  (melpazoid--flag "(global-set-key" "Don't set global bindings; create a global minor-mode map or instruct users in `;;; Commentary`.") ; nofmt
  (melpazoid--flag "^(keymap-set" "Top-level `keymap-set` can overwrite bindings.  Try: `(defvar my-map (let ((km (make-sparse-keymap))) (bind-keys ...) km))`") ; nofmt
  (melpazoid--flag "^(transient-append-suffix" "Top-level `transient-append-suffix': what if a user or package also uses this binding?") ; nofmt
  (melpazoid--flag "^(bind-keys" "Top-level `bind-keys` can overwrite bindings.  Try: `(defvar my-map (let ((km (make-sparse-keymap))) (bind-keys ...) km))`") ; nofmt
  (melpazoid--flag "^(define-key" "Top-level `define-key` can overwrite bindings.  Try: `(defvar my-map (let ((km (make-sparse-keymap))) (define-key ...) km))`") ; nofmt
  ;; f-strings (there are more in `melpazoid-check-picky')
  (melpazoid--flag "format-time-string .*%I:%M:%S %p" "FYI only: %r is equivalent to %I:%M:%S %p in time strings" nil nil t) ; nofmt
  ;; too many false positives e.g. with `condition-case nil`:
  ;; (melpazoid--flag "(error (format " "No `format` required; `error` takes an f-string") ; nofmt
  (melpazoid--flag "(message (format " "No `format` required; `message` takes an f-string") ; nofmt
  (melpazoid--flag "(user-error (format " "No `format` required; `user-error` takes an f-string") ; nofmt
  (melpazoid--flag "(insert (concat" "`concat` may be unneeded; `insert` concatenates its arguments") ; nofmt
  (melpazoid--flag "(warn (format " "No `format` required; `warn` takes an f-string"))

(defun melpazoid--flag (regexp msg &optional
                              no-smart-space
                              include-comments
                              include-strings
                              case-insensitive
                              exclude-pattern)
  "If a search for REGEXP passes, flag it with MSG.
If REGEXP defines any groups, group 1's position is reported.
If NO-SMART-SPACE is nil, use smart spaces -- i.e. replace all
SPC characters in REGEXP with [[:space:]\n]+.  If INCLUDE-COMMENTS
then also scan comments for REGEXP; similar for INCLUDE-STRINGS.
CASE-INSENSITIVE determines the case-sensitivity of the matches.
Matches with EXCLUDE-PATTERN will not be included."
  (unless no-smart-space
    (setq regexp (replace-regexp-in-string " " "[[:space:]\n]+" regexp)))
  (save-excursion
    (goto-char (point-min))
    (let ((case-fold-search case-insensitive))
      (while (re-search-forward regexp nil t)
        (save-excursion
          (goto-char (or (match-beginning 1) (match-beginning 0)))
          (when (and
                 (or include-comments (not (nth 4 (syntax-ppss))))
                 (or include-strings (not (nth 3 (syntax-ppss))))
                 (not (melpazoid-flag--exclude-p exclude-pattern)))
            (melpazoid--annotate-line msg)))))))

(defun melpazoid-flag--exclude-p (exclude-pattern)
  "Return non-nil if match data matches EXCLUDE-PATTERN."
  (when exclude-pattern
    (string-match exclude-pattern (match-string 0) nil 'inhibit-modify)))

(defun melpazoid--annotate-line (msg)
  "Annotate the current line with MSG."
  (melpazoid-insert "- %s:%s:%s: %s"
                    (file-name-nondirectory (buffer-file-name))
                    (line-number-at-pos)
                    (1+ (- (point) (line-beginning-position)))
                    msg))

(defun melpazoid-insert (f-str &rest objects)
  "Insert string F-STR into the melpazoid output.
OBJECTS are objects to interpolate into the string using `format'."
  (unless objects (setq f-str (replace-regexp-in-string "%" "%%" f-str)))
  (setq melpazoid--pending
        (concat melpazoid--pending (apply #'format f-str objects) "\n")))

(defun melpazoid-discard-pending ()
  "Clear the current value in `melpazoid--pending'."
  (setq melpazoid--pending ""))

(defun melpazoid-commit-pending ()
  "Commit whatever is accrued to the report with PREFIX and SUFFIX."
  (if noninteractive
      (send-string-to-terminal melpazoid--pending)
    (with-current-buffer (get-buffer-create melpazoid-buffer)
      (insert melpazoid--pending)))
  (melpazoid-discard-pending))

(defun melpazoid--newline-trim (str)
  "Sanitize STR by removing newlines."
  (let* ((str (replace-regexp-in-string "[\n]+$" "" str))
         (str (replace-regexp-in-string "^[\n]+" "" str)))
    str))

(defun melpazoid--kill-buffer (buffer)
  "Kill BUFFER if it exists."
  (when (get-buffer buffer) (kill-buffer buffer)))

;;;###autoload
(defun melpazoid (&optional filename)
  "Check current buffer, or FILENAME's buffer if given."
  (interactive)
  (melpazoid--reset-state)
  (let ((filename (or filename (buffer-file-name (current-buffer)))))
    (save-window-excursion
      (set-buffer (find-file filename))
      (melpazoid-section-byte-compile filename)
      (melpazoid-section-checkdoc filename)
      (melpazoid-section-check-declare filename)
      (melpazoid-section-package-lint)
      ;; (melpazoid-elint)
      (melpazoid-section-miscellaneous))
    (pop-to-buffer melpazoid-buffer)
    (goto-char (point-min))))

(defun melpazoid--reset-state ()
  "Reset melpazoid's current state variables."
  (melpazoid-discard-pending)
  (melpazoid--kill-buffer melpazoid-buffer))

(defun melpazoid--check-file-p (filename)
  "Return non-nil if FILENAME should be checked."
  (and
   (not (string= (file-name-base filename) "melpazoid"))
   (not (string-match ".*-pkg[.]el$" filename))
   (not (string-match "[.]el~$" filename))  ; file-name-extension misses these
   (not (string-match "^[.]#" filename))    ; file storing unsaved changes
   (string= (file-name-extension filename) "el")))

(when noninteractive
  (setq melpazoid-can-modify-buffers t)
  (add-to-list 'load-path ".")

  (let (filenames)
    ;; Check every elisp file in `default-directory' (except melpazoid.el)
    (dolist (filename (directory-files "."))
      (when (melpazoid--check-file-p filename)
        (setq filenames (cons filename filenames))))

    ;; run byte-compile BEFORE other checks, because the other checks might
    ;; bring in arbitrary dependencies that will affect the compile runtime
    (dolist (filename filenames nil)
      (melpazoid-section-byte-compile filename))
    (dolist (filename filenames nil)
      (set-buffer (find-file filename))
      (melpazoid-section-package-lint))
    (dolist (filename filenames nil)
      (set-buffer (find-file filename))
      (melpazoid-section-miscellaneous))
    (dolist (filename filenames nil)
      (melpazoid-section-check-declare filename))
    (dolist (filename filenames nil)
      (set-buffer (find-file filename))
      (melpazoid-section-forward-declarations))
    (dolist (filename filenames nil)
      (melpazoid-section-checkdoc filename))

    ;; check whether FILENAMEs can be simply loaded
    (let ((load-error nil))
      (melpazoid-insert "\n`#'load`-check on each file:")
      (melpazoid-insert "```")
      (dolist (filename filenames nil)
        (melpazoid-insert "Loading %s" filename)
        (condition-case err
            (load (expand-file-name filename) nil t t)
          (error
           (setq load-error t)
           (melpazoid-insert "  %s:Error: Emacs %s:\n  %S"
                             filename emacs-version err))))
      (melpazoid-insert "```")
      (when load-error (melpazoid-commit-pending)))))

(provide 'melpazoid)
;;; melpazoid.el ends here
