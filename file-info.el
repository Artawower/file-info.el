;;; file-info.el --- Show pretty information about current file                     -*- lexical-binding: t; -*-

;; Copyright (C) 2023 Artur Yaroshenko

;; Author: Artur Yaroshenko <artawower@protonmail.com>
;; URL: https://github.com/artawower/file-info.el
;; Package-Requires: ((emacs "28.1") (hydra "0.15.0") (browse-at-remote "0.15.0"))
;; Version: 0.12.0

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;; Show pretty information about the currently opened file.  Version control
;; details are available when the file is part of a git repository.  You can
;; quickly copy any information via a hydra.

;;; Code:

(eval-when-compile
  (require 'subr-x))
(require 'hydra)
(require 'browse-at-remote)

(defvar org-clock-heading)
(defvar org-clock-start-time)
(defvar org-pomodoro-state)
(declare-function org-clocking-p "org-clock")
(declare-function org-clock-goto "org-clock" (&optional select))
(declare-function org-pomodoro-remaining-seconds "ext:org-pomodoro")

(defvar lsp-proxy--connection)
(declare-function lsp-proxy--connection-alivep "ext:lsp-proxy-core")
(declare-function lsp-proxy--build-params "ext:lsp-proxy-utils")
(declare-function jsonrpc-request "jsonrpc")

(defcustom file-info-min-properties-length 26
  "Minimal length of properties."
  :group 'file-info
  :type 'integer)

(defface file-info-properties-face '((t :foreground "#FF3399"))
  "Face for properties text."
  :group 'file-info)

(defface file-info-bind-face '((t :foreground "#61AFEF"))
  "Face for bind value text."
  :group 'file-info)

(defcustom file-info-clock-style 'progress
  "How to show an active Org clock or Pomodoro above the file details."
  :type '(choice (const progress) (const compact) (const :tag "Hidden" nil))
  :group 'file-info)

(defcustom file-info-clock-show-heading t
  "Show the current Org task and enable its shortcut in the clock header."
  :type 'boolean
  :group 'file-info)

(defcustom file-info-clock-key "o"
  "Key to visit the currently clocked task, or nil to disable.
Existing file bindings take precedence."
  :type '(choice (const :tag "Disabled" nil) string)
  :group 'file-info)

(defcustom file-info-clock-width 54
  "Preferred width of the clock header in columns."
  :type 'integer
  :group 'file-info)

(defcustom file-info-clock-prefix "◉ "
  "Text before the current clock phase."
  :type 'string
  :group 'file-info)

(defcustom file-info-clock-bar-chars '(?━ . ?─)
  "Single-column characters for the filled and empty parts of the bar."
  :type '(cons (character :tag "Filled") (character :tag "Empty"))
  :group 'file-info)

(defface file-info-clock-focus '((t :inherit success))
  "Pomodoro focus label and progress."
  :group 'file-info)

(defface file-info-clock-overtime '((t :inherit warning))
  "Pomodoro overtime label and progress."
  :group 'file-info)

(defface file-info-clock-break '((t :inherit font-lock-constant-face))
  "Pomodoro break label and progress."
  :group 'file-info)

(defface file-info-clock-task '((t :inherit font-lock-keyword-face))
  "Standalone Org clock label and time."
  :group 'file-info)

(defface file-info-clock-muted '((t :inherit shadow))
  "Clock details and unfilled progress bar."
  :group 'file-info)

(defcustom file-info-max-value-length 80
  "Max length of value."
  :group 'file-info
  :type 'integer)

(defcustom file-info-show-binding-p t
  "Show binding in hydra."
  :group 'file-info
  :type 'boolean)

(defcustom file-info-include-headlines nil
  "Include headlines for groups."
  :group 'file-info
  :type 'boolean)

(defcustom file-info-headline-underline-symbol ?-
  "Symbol for underline headline."
  :group 'file-info
  :type 'character)

(defcustom file-info-max-contributers-count 5
  "Max count of contributors."
  :group 'file-info
  :type 'integer)


(defconst file-info--clock-handler '(file-info--org-clock)
  "Handler form that provides the clock header and its shortcut.")

(defcustom file-info-handlers
  `((:handler ,file-info--clock-handler :dynamic t)
    (:handler (file-info--get-headline "File info") :face match)
    (:name
     "File name"
     :prefix (file-info--file-icon)
     :handler (file-info--get-file-name)
     :face font-lock-string-face
     :bind "n")
    (:name
     "Project name"
     :handler (file-info--get-project-name)
     :cache t
     :face font-lock-string-face
     :bind "P")
    (:name
     "Tab name"
     :handler (file-info--get-tab-name)
     :cache t
     :face font-lock-string-face
     :bind "B")
    (:name
     "Project related path"
     :handler (file-info--get-project-related-path)
     :face font-lock-string-face
     :bind "D")
    (:name
     "File path"
     :handler (file-info--get-file-path)
     :face font-lock-string-face
     :bind "p")
    (:name
     "File dir"
     :handler (file-info--get-file-dir)
     :face font-lock-string-face
     :bind "d")
    (:name
     "File mode"
     :handler (format-mode-line mode-name)
     :face font-lock-string-face
     :bind "m")
    (:name
     "File size"
     :handler (file-size-human-readable (buffer-size))
     :face font-lock-string-face
     :bind "s")
    (:name
     "Last modified date"
     :handler (file-info--get-last-modified-date)
     :face font-lock-string-face
     :bind "u")
    (:name
     "Enabled LSP"
     :handler (file-info--get-active-lsp-servers)
     :face font-lock-string-face
     :bind "L")
    (:handler (file-info--separator))
    (:handler
     (file-info--get-headline "GIT")
     :face font-lock-comment-face)
    (:name
     "Remote Git"
     :handler (file-info--get-repository-url)
     :cache t
     :face font-lock-builtin-face
     :bind "r")
    (:name
     "Last commit message"
     :handler (file-info--get-last-commit-message)
     :cache t
     :face font-lock-builtin-face
     :bind "g")
    (:name
     "Branch"
     :handler (file-info--get-current-branch)
     :face font-lock-builtin-face
     :bind "b")
    (:name
     "Remote url"
     :handler (file-info--get-remote-url)
     :cache t
     :face font-lock-builtin-face
     :bind "R")
    (:name
     "File author"
     :handler (file-info--get-first-commit-author)
     :cache t
     :face font-lock-builtin-face
     :bind "a")
    (:name
     "First commit hash"
     :handler (file-info--get-first-commit-hash)
     :cache t
     :face font-lock-builtin-face
     :bind "H")
    (:name
     "Current commit hash"
     :handler (file-info--get-last-commit-hash)
     :face font-lock-builtin-face
     :bind "h")
    (:name
     "Contributors"
     :handler
     (file-info--slice-list-by-length
      (file-info--get-all-file-contributors)
      file-info-max-contributers-count)
     :face font-lock-builtin-face
     :bind "C")
    (:name
     "First commit date"
     :handler (file-info--get-first-commit-date)
     :face font-lock-builtin-face
     :cache t
     :bind "t")
    (:name
     "Modified/deleted lines"
     :handler (file-info--get-git-file-changes)
     :bind "w")
    (:handler (file-info--separator))
    (:handler
     (file-info--get-headline "Analytics")
     :face font-lock-comment-face)
    (:name
     "Selection range"
     :bind "A"
     :handler (when (use-region-p)  (format "%s-%s (%s)" (line-number-at-pos (region-beginning)) (line-number-at-pos (region-end)) (count-lines (region-beginning) (region-end))))
     :face font-lock-number-face)
    (:name
     "Line count"
     :handler (format "%s/%s" (line-number-at-pos) (count-lines (point-min) (point-max)))
     :face font-lock-number-face
     :bind "l")
    (:name
     "Words count"
     :handler (number-to-string (count-words (point-min) (point-max)))
     :face font-lock-number-face
     :bind "w")
    (:name "Approx tokens count"
           :handler (file-info--approx-token-count-buffer)
           :face font-lock-number-face
           :bind "K")
    (:name
     "Errors/info count"
     :handler (file-info--get-errors-count)
     :bind "e")
    (:name "Coding time"
           :handler (when (boundp 'wakatime-ui-mode) wakatime-ui-current-session-text)
           :face font-lock-escape-face
           :bind "T"))
  "List of handlers for file info.
Unnamed handlers with :dynamic t form the live header.  They return a
string or nil and refresh once per second while the header is visible."
  :group 'file-info
  :type 'list)


(defvar-local file-info--cache '()
  "Cache for file info.")

(defvar-local file-info--git-p nil
  "Is buffer inside git repository.")

(defun file-info--get-first-commit-info ()
  "Get first commit hash and user name via VC."
  (when-let ((git-p file-info--git-p)
             (file-name (buffer-file-name)))
    (with-temp-buffer
      (vc-git-command
       t
       0
       file-name
       "log"
       "--pretty=format:%H|%an (%ae)|%aD"
       "--reverse")
      (cdr
       (split-string (car-safe (split-string (buffer-string) "\n"))
                     "|")))))

(defun file-info--get-last-commit-message ()
  "Get the last commit message for the entire Git repository."
  (shell-command-to-string "git log -1 --pretty=format:%s"))


(defun file-info--get-last-commit-info ()
  "Get last commit hash and user name via VC."
  (when-let ((git-p file-info--git-p)
             (file-name (buffer-file-name)))
    (with-temp-buffer
      (vc-git-command
       t 0 file-name "log" "--pretty=format:%H|%an|%cr" "-n" "1")
      (split-string (car-safe (split-string (buffer-string) "\n"))
                    "|"))))

(defun file-info--get-first-commit-author ()
  "Return author of first commit."
  (when-let ((file-name (buffer-file-name))
             (root (file-info--get-project-root)))
    (cadr (file-info--get-first-commit-info))))

(defun file-info--get-first-commit-hash ()
  "Return hash of first commit."
  (when-let ((file-name (buffer-file-name))
             (root (file-info--get-project-root)))
    (car (file-info--get-first-commit-info))))

(defun file-info--get-last-commit-hash ()
  "Return hash of last commit."
  (when-let ((file-name (buffer-file-name))
             (root (file-info--get-project-root)))
    (cadr (file-info--get-last-commit-info))))

(defun file-info--get-first-commit-date ()
  "Return date of first commit."
  (when-let ((file-name (buffer-file-name))
             (root (file-info--get-project-root)))
    (caddr (file-info--get-first-commit-info))))

(defun file-info--get-icon ()
  "Get icon for current major mode."
  (or (and (fboundp 'nerd-icons-icon-for-mode)
           (nerd-icons-icon-for-mode major-mode))
      (and (fboundp 'all-the-icons-icon-for-mode)
           (all-the-icons-icon-for-mode major-mode :height 1.0 :v-adjust -0.05))))

(defun file-info--file-icon ()
  "Return formatted icon for current file."
  (let ((icon (file-info--get-icon)))
    (or (and (stringp icon) (concat icon " "))
        "")))

(defun file-info--get-current-branch ()
  "Return current branch via VC."
  (when-let ((git-p file-info--git-p)
             (file-name (buffer-file-name))
             (root (file-info--get-project-root)))
    (vc-git--symbolic-ref (file-info--get-file-name))))

(defun file-info--get-git-file-changes ()
  "Get count of modified and removed lines of code from VC."
  (when-let ((git-p file-info--git-p)
             (file-name (buffer-file-name))
             (root (file-info--get-project-root)))
    (with-temp-buffer
      (vc-git-command t 0 file-name "diff" "--numstat")
      (let ((file-changes (split-string (buffer-string))))
        (when file-changes
          (concat
           (propertize (nth 0 file-changes)
                       'face
                       'font-lock-string-face)
           "/"
           (propertize (nth 1 file-changes)
                       'face
                       'font-lock-keyword-face)))))))

(defun file-info--get-last-modified-date ()
  "Return last modified date."
  (when-let ((f (file-info--current-file)))
    (format-time-string "%F %T"
                        (nth 5 (file-attributes f)))))

(defun file-info--get-repository-url ()
  "Return remote repository url via VC."
  (condition-case nil
      (when-let ((file-name (buffer-file-name)))
        (vc-git-repository-url file-name))
    (error "Not found")))

(defun file-info--get-remote-url ()
  "Return remote url via VC."
  (condition-case nil
      (when (buffer-file-name)
        (browse-at-remote-get-url))
    (error "Not found")))

(defun file-info--get-wakatime-spent-time ()
  "Return spent time for current file from wakatime binary."
  (when-let ((file-name (buffer-file-name))
             (executable (executable-find "wakatime")))
    (with-temp-buffer
      (call-process "wakatime"
                    nil
                    t
                    nil
                    "--entity"
                    file-name
                    "--today")
      (buffer-string))))

(defun file-info--get-errors-count ()
  "Return count of flymake/flycheck errors."
  (cond
   ((bound-and-true-p flymake-mode)
    (file-info--get-flymake-errors-count))
   ((bound-and-true-p flycheck-mode)
    (file-info--get-flycheck-errors-count))
   (t
    nil)))

(defun file-info--get-flycheck-errors-count ()
  "Return count of flycheck errors."
  (when-let ((flycheck-info
              (and (fboundp 'flycheck-count-errors)
                   (boundp 'flycheck-current-errors)
                   (flycheck-count-errors flycheck-current-errors))))
    (concat
     (propertize (number-to-string
                  (or (cdr (assq 'error flycheck-info)) 0))
                 'face 'error)
     "/"
     (propertize (number-to-string
                  (or (cdr (assq 'warning flycheck-info)) 0))
                 'face 'warning))))

(defun file-info--get-flymake-errors-count ()
  "Return count of flymake errors."
  (when-let* ((flymake-error-counter
               (and (fboundp 'flymake--mode-line-counter)
                    (flymake--mode-line-counter :error)))
              (flymake-warning-counter
               (and (fboundp 'flymake--mode-line-counter)
                    (flymake--mode-line-counter :warning))))
    (concat
     (propertize (nth 1 (cadr flymake-error-counter))
                 'face
                 'error)
     "/"
     (propertize (nth 1 (cadr flymake-warning-counter))
                 'face
                 'warning))))

(defun file-info--get-project-name ()
  "Return project name."
  (cond
   ((fboundp 'projectile-project-name)
    (projectile-project-name))
   ((and (fboundp 'project-name) (project-current))
    (project-name (project-current)))
   (t nil)))

(defun file-info--get-tab-name ()
  "Return current tab-bar tab name."
  (when (fboundp 'tab-bar--current-tab)
    (alist-get 'name (tab-bar--current-tab))))

(defun file-info--get-project-root ()
  "Return project root."
  (cond
   ((fboundp 'projectile-project-root)
    (projectile-project-root))
   ((and (fboundp 'project-root) (project-current))
    (project-root (project-current)))
   (t
    nil)))

(defun file-info--get-all-file-contributors ()
  "Return list of all file contributers sorted by commits count via VC."
  (when-let ((git-p file-info--git-p)
             (file-name (buffer-file-name))
             (root (file-info--get-project-root)))
    (with-temp-buffer
      (vc-git-command t 0 file-name "log" "--pretty=%ae")
      (let* ((committers
              (sort
               (mapcar
                (lambda (x) (cons (car x) (length (cdr x))))
                (seq-group-by
                 'identity
                 (butlast (split-string (buffer-string) "\n"))))
               (lambda (x y) (> (cdr x) (cdr y)))))
             (committers-info
              (mapcar
               (lambda (x)
                 (format "%s (%s)\n" (car x) (cdr x)))
               committers)))
        (append
         (butlast committers-info)
         (mapcar
          #'string-clean-whitespace (last committers-info)))))))


(defun file-info--slice-list-by-length (list length)
  "Slice LIST by LENGTH."
  (car
   (let ((result '()))
     (while list
       (push (seq-take list length) result)
       (setq list (seq-drop list length)))
     (reverse result))))

(defun file-info--get-project-related-path ()
  "Get project related path (dired-aware)."
  (when-let ((file-name (file-info--current-file))
             (root (file-info--get-project-root)))
    (file-relative-name file-name root)))

(defun file-info--get-headline (text)
  "Return headline for TEXT."
  (when file-info-include-headlines
    (let* ((max-length
            (+ file-info-max-value-length
               file-info-min-properties-length
               (if file-info-show-binding-p
                   4
                 0)
               2))
           (left-right-length (/ (- max-length (length text)) 2)))
      (concat
       (make-string
        left-right-length file-info-headline-underline-symbol)
       " " text " "
       (make-string
        left-right-length file-info-headline-underline-symbol)
       "\n"))))


(defun file-info--separator ()
  "Return separator between groups of file info."
  "\n")

(defun file-info--current-file ()
  "Return the relevant file path for the current context.
In `dired-mode', return the file at point (nil if none).
Otherwise return `buffer-file-name'."
  (if (derived-mode-p 'dired-mode)
      (ignore-errors (dired-get-filename nil t))
    (buffer-file-name)))

(defun file-info--get-file-path ()
  "Return full path of current file (dired-aware)."
  (file-info--current-file))

(defun file-info--get-file-dir ()
  "Return directory of current file (dired-aware)."
  (when-let ((f (file-info--current-file)))
    (file-name-directory f)))

(defun file-info--get-file-name ()
  "Get file name."
  (if-let ((f (file-info--current-file)))
      (file-name-nondirectory f)
    (buffer-name)))

(defun file-info--set-min-text-length (text)
  "Set minimal length of TEXT."
  (if (< (length text) file-info-min-properties-length)
      (concat
       text
       (make-string
        (- file-info-min-properties-length (length text)) ?\ ))
    text))

(defun file-info--split-text-by-max-length-with-new-line
    (text max-length)
  "Split TEXT by MAX-LENGTH with new line."
  (when text
    (if (< (length text) max-length)
        text
      (let ((result "")
            (current-length 0))
        (dolist (char (string-to-list text))
          (setq current-length (+ current-length 1))
          (if (> current-length max-length)
              (progn
                (setq result
                      (concat
                       result "\n"
                       (make-string
                        (+ file-info-min-properties-length
                           (if file-info-show-binding-p
                               4
                             0))
                        ?\ )))
                (setq current-length 0))
            (setq result (concat result (char-to-string char)))))
        result))))

(defun file-info--align-list-of-items (items)
  "Align list of value ITEMS to the right."
  (concat
   (car items)
   (string-join
    (mapcar
     (lambda (x)
       (concat
        (make-string
         (+ file-info-min-properties-length
            (if file-info-show-binding-p
                4
              0))
         ?\ )
        x))
     (cdr items)))))

(defun file-info--get-pretty-information (&optional handler-values)
  "Get pretty information about file.
When HANDLER-VALUES is a hash table, record raw handler results in it."
  (file-info--prepare-data)
  (concat "\n" (file-info--format-handlers file-info-handlers handler-values) "\n"))

(defun file-info--binding-label (key)
  "Return the visible hint for KEY, if enabled."
  (when (and key file-info-show-binding-p)
    (format "[%s] " (propertize key 'face 'file-info-bind-face))))

(defun file-info--format-handlers (handlers &optional handler-values)
  "Render HANDLERS and optionally save raw results in HANDLER-VALUES."
  (mapconcat
   (lambda (file-info-handler)
     (let* ((name (plist-get file-info-handler :name))
            (handler (plist-get file-info-handler :handler))
            (face (plist-get file-info-handler :face))
            (bind (plist-get file-info-handler :bind))
            (cache-p (plist-get file-info-handler :cache))
            (prefix (plist-get file-info-handler :prefix))
            (cached-value (and name (cdr-safe (assoc name file-info--cache))))
            (raw-handler-value (or cached-value
                                   (condition-case-unless-debug err
                                       (eval handler)
                                     (t
                                      (message "file-info: %s handler error: %s" (or name "unknown") err)
                                      nil))))
            (handler-value
             (cond
              ((listp raw-handler-value)
               (file-info--align-list-of-items raw-handler-value))
              (name
               (file-info--split-text-by-max-length-with-new-line
                raw-handler-value file-info-max-value-length))
              (t
               raw-handler-value))))

       (when handler-values
         (puthash file-info-handler raw-handler-value handler-values))

       (when (and (not cached-value) cache-p)
         (add-to-list 'file-info--cache (cons name raw-handler-value)))

       (when (and handler-value (not (string= handler-value "")))
         (if name
             (concat
              (file-info--binding-label bind)
              (propertize (file-info--set-min-text-length
                           (concat name ": "))
                          'face 'file-info-properties-face)
              (when prefix
                (eval prefix))
              (if face
                  (propertize handler-value 'face face)
                handler-value)
              "\n")
           (if (plist-get file-info-handler :dynamic)
               (concat handler-value "\n")
             handler-value)))))
   handlers ""))

(defun file-info--prepare-data ()
  "Prepare local buffer data with caching."
  (when-let ((f (or (buffer-file-name) default-directory)))
    (unless file-info--git-p
      (setq file-info--git-p (vc-git-root f)))))

(defun file-info--get-hydra-bindings (&optional handler-values)
  "Get hydra bindings.
When HANDLER-VALUES is non-nil, reuse its raw results, including nil."
  (let ((binding-functions '()))
    (dolist (file-info-handler file-info-handlers)
      (when-let* ((bind (plist-get file-info-handler :bind))
                  (name (plist-get file-info-handler :name))
                  (copy-raw-val
                   (if handler-values
                       (gethash file-info-handler handler-values)
                     (or (cdr-safe (assoc name file-info--cache))
                         (condition-case-unless-debug nil
                             (eval (plist-get file-info-handler :handler))
                           (t nil)))))
                  (copy-val
                   (if (listp copy-raw-val)
                       (string-join copy-raw-val)
                     copy-raw-val)))
        (push (list
               bind
               (lambda ()
                 (interactive)
                 (kill-new copy-val)))
              binding-functions)))
    binding-functions))


(defun file-info--get-active-lsp-servers ()
  "Get list of active lsp servers."
  (cond
   ((and (bound-and-true-p lsp-mode)
         (fboundp 'lsp-workspaces)
         (fboundp 'lsp--workspace-print))
    (string-join (mapcar
                  (lambda (server)
                    (lsp--workspace-print server))
                  (lsp-workspaces))
                 ", "))
   ((and (bound-and-true-p lsp-proxy-mode)
         (buffer-file-name)
         (fboundp 'lsp-proxy--connection-alivep)
         (fboundp 'lsp-proxy--build-params)
         (fboundp 'jsonrpc-request))
    ;; Avoid request wrappers: they may start the proxy or open documents.
    (condition-case nil
        (when (lsp-proxy--connection-alivep)
          (let* ((workspace (jsonrpc-request
                             lsp-proxy--connection
                             'emacs/getWorkspaceInfo
                             (lsp-proxy--build-params nil)
                             :timeout 0.2))
                 (servers (plist-get workspace :languageServers)))
            (unless (seq-empty-p servers)
              (mapconcat (lambda (server) (plist-get server :name))
                         servers ", "))))
      (error nil)))
   ((and (fboundp 'eglot-current-server)
         (fboundp 'eglot--server-info))
    (when-let (server
               (eglot-current-server))
      (plist-get (eglot--server-info server) :name)))))


(defun file-info--abbrev-number (n)
  "Return human-readable abbreviation for integer N (e.g., 90000 => \"90k\")."
  (let ((s (file-size-human-readable n t))) ; SI units (1000-base)
    (replace-regexp-in-string "B\\'" "" s)))

(defun file-info--approx-token-count (beg end)
  "Rough estimate: ~1 token per 4 characters from BEG to END."
  (interactive "r")
  (let* ((len (- end beg))
         (approx (ceiling (/ (float len) 4.0))))
    (concat "≈ "
            (file-info--abbrev-number approx)
            " tokens (chars: "
            (file-info--abbrev-number len)
            "; rule: ~1 token / 4 chars)")))


(defun file-info--approx-token-count-buffer ()
  "Approximate token count for the whole buffer."
  (interactive)
  (file-info--approx-token-count (point-min) (point-max)))

(defconst file-info--clock-min-width 32
  "Minimum header width for the progress labels and compact bar.")

(defconst file-info--clock-gap "  "
  "Padding at the frame edges and around the compact progress bar.")

(defun file-info--clock-width ()
  "Fit the header to the frame, leaving a gap on either side."
  (let ((available (- (frame-width) (* 2 (length file-info--clock-gap)))))
    (max file-info--clock-min-width (min file-info-clock-width available))))

(defun file-info--clock-line (left right width)
  "Align LEFT and RIGHT at opposite ends of WIDTH columns."
  (concat left (make-string (max 1 (- width (string-width left) (string-width right))) ?\s)
          right))

(defconst file-info--pomodoro-phases
  '((:pomodoro    "FOCUS"       file-info-clock-focus    org-pomodoro-length)
    (:overtime    "OVERTIME"    file-info-clock-overtime org-pomodoro-length)
    (:short-break "SHORT BREAK" file-info-clock-break    org-pomodoro-short-break-length)
    (:long-break  "LONG BREAK"  file-info-clock-break    org-pomodoro-long-break-length))
  "Pomodoro states with their label, face and duration variable in minutes.")

(defun file-info--pomodoro-phase ()
  "Return the current phase description without loading org-pomodoro."
  (when (fboundp 'org-pomodoro-remaining-seconds)
    (assq (bound-and-true-p org-pomodoro-state) file-info--pomodoro-phases)))

(defun file-info--progress-bar (elapsed target width face)
  "Show ELAPSED out of TARGET in WIDTH columns using FACE."
  (let ((filled (min width (floor (* width elapsed) (max 1 target)))))
    (concat (propertize (make-string filled (car file-info-clock-bar-chars)) 'face face)
            (propertize (make-string (- width filled) (cdr file-info-clock-bar-chars))
                        'face 'file-info-clock-muted))))

(defun file-info--clock-time (seconds &optional hours)
  "Format SECONDS as MM:SS, adding an hour field when HOURS is non-nil."
  (format-seconds (concat (when hours "%02h:") "%02m:%02s") seconds))

(defun file-info--elapsed-time (seconds &optional hours)
  "Label SECONDS as elapsed time, including HOURS for standalone clocks."
  (concat (file-info--clock-time seconds hours) " elapsed"))

(defun file-info--clock-details (elapsed target width)
  "Align ELAPSED and TARGET seconds below a bar of WIDTH columns."
  (let ((left (file-info--elapsed-time elapsed))
        (right (concat (file-info--clock-time target) " target")))
    (propertize (file-info--clock-line left right width) 'face 'file-info-clock-muted)))

(defun file-info--pomodoro-header (phase width heading)
  "Format Pomodoro PHASE in WIDTH columns with optional HEADING."
  (pcase-let* ((`(,state ,label ,face ,minutes-var) phase)
               (target (* 60 (symbol-value minutes-var)))
               (remaining (ceiling (org-pomodoro-remaining-seconds)))
               (overtime (eq state :overtime))
               (seconds (max 0 (if overtime (- remaining) remaining)))
               (elapsed (max 0 (if overtime (+ target seconds) (- target seconds))))
               (time (file-info--clock-time seconds))
               (title (propertize (concat file-info-clock-prefix label) 'face face))
               (right (propertize (if overtime (concat "+" time) (concat time " left"))
                                  'face face)))
    (if (eq file-info-clock-style 'compact)
        (let* ((gap file-info--clock-gap)
               (left (concat title gap (file-info--clock-time elapsed) gap))
               (end (concat gap right))
               (size (max 1 (- width (string-width left) (string-width end)))))
          (concat left (file-info--progress-bar elapsed target size face) end heading))
      (concat (file-info--clock-line title right width) heading "\n"
              (file-info--progress-bar elapsed target width face) "\n"
              (file-info--clock-details elapsed target width)))))

(defvar file-info--clock-key nil
  "Key assigned to the active task in this popup.")

(defun file-info--clocking-p ()
  "Return non-nil if Org is loaded and clocking a task."
  (and (fboundp 'org-clocking-p) (org-clocking-p)))

(defun file-info--goto-clock ()
  "Visit the active task, never a recent task after clock-out."
  (interactive)
  (unless (file-info--clocking-p)
    (user-error "No active Org clock"))
  (org-clock-goto))

(defun file-info--clock-heading (width)
  "Fit the task name and its optional shortcut in WIDTH columns."
  (when (and file-info-clock-show-heading (bound-and-true-p org-clock-heading))
    (let ((text (concat (file-info--binding-label file-info--clock-key)
                        (substring-no-properties org-clock-heading))))
      (concat "\n" (truncate-string-to-width text width nil nil "…")))))

(defun file-info--org-clock ()
  "Return the current Pomodoro or Org clock header, or nil when idle."
  (when file-info-clock-style
    (let* ((phase (file-info--pomodoro-phase))
           (clocking (file-info--clocking-p))
           (width (file-info--clock-width))
           (heading (and clocking (file-info--clock-heading width))))
      (cond
       (phase (file-info--pomodoro-header phase width heading))
       (clocking
        (let* ((elapsed (max 0 (floor (float-time (time-since org-clock-start-time)))))
               (title (concat file-info-clock-prefix "CLOCK"))
               (time (file-info--elapsed-time elapsed t)))
          (concat (propertize (file-info--clock-line title time width)
                              'face 'file-info-clock-task)
                  heading)))))))

(defconst file-info--hydra 'file-name--hydra-menu
  "Name of the file-info Hydra.")

(defvar file-name--hydra-menu/hint)
(defvar file-info--live-handlers nil)
(defvar file-info--header "")
(defvar file-info--body "")
(defvar file-info--refresh-timer nil)

(defun file-info--hint ()
  "Return display text without interpreting file or task names as Hydra syntax."
  (let ((text (if (string-empty-p file-info--header)
                  file-info--body
                (concat "\n" file-info--header file-info--body))))
    ;; `lv-message' treats the rendered hint as a format string.
    (if (eq hydra-hint-display-type 'lv)
        (replace-regexp-in-string "%" "%%" text)
      text)))

(defun file-info--stop-refresh ()
  "Detach the live header when the popup closes or becomes idle."
  (when file-info--refresh-timer
    (cancel-timer file-info--refresh-timer)
    (setq file-info--refresh-timer nil))
  (when (boundp 'org-pomodoro-tick-hook)
    (remove-hook 'org-pomodoro-tick-hook #'file-info--refresh)
    (remove-hook 'org-pomodoro-killed-hook #'file-info--refresh)))

(defun file-info--start-refresh ()
  "Use Pomodoro ticks when available, otherwise run a popup-local timer."
  (unless (string-empty-p file-info--header)
    (if (and (file-info--pomodoro-phase) (boundp 'org-pomodoro-tick-hook))
        (progn
          (add-hook 'org-pomodoro-tick-hook #'file-info--refresh)
          (add-hook 'org-pomodoro-killed-hook #'file-info--refresh))
      (setq file-info--refresh-timer (run-at-time 1 1 #'file-info--refresh)))))

(defun file-info--refresh ()
  "Refresh only the live header, keeping the file snapshot and bindings."
  (setq file-info--header (file-info--format-handlers file-info--live-handlers))
  (cond
   ((string-empty-p file-info--header) (file-info--stop-refresh))
   ;; Other live fields may outlast the Pomodoro that supplied their ticks.
   ((not (or file-info--refresh-timer (file-info--pomodoro-phase)))
    (file-info--stop-refresh)
    (file-info--start-refresh)))
  (hydra-show-hint file-name--hydra-menu/hint file-info--hydra))

(defun file-info--available-clock-key (bindings)
  "Return the clock shortcut unless disabled or taken by BINDINGS."
  (and file-info-clock-style file-info-clock-show-heading file-info-clock-key
       (bound-and-true-p org-clock-heading)
       (not (assoc file-info-clock-key bindings))
       (seq-some (lambda (h) (equal (plist-get h :handler) file-info--clock-handler))
                 file-info--live-handlers)
       (file-info--clocking-p)
       file-info-clock-key))

(defun file-info--show-hydra ()
  "Show file details and refresh the live header until Hydra exits."
  (let* ((handler-values (make-hash-table :test #'eq))
         (groups (seq-group-by (lambda (h) (if (plist-get h :dynamic) 'live 'static))
                               file-info-handlers))
         (file-info-handlers (alist-get 'static groups))
         (body (file-info--get-pretty-information handler-values))
         (bindings (cons '("q" nil) (file-info--get-hydra-bindings handler-values))))
    (setq file-info--live-handlers (alist-get 'live groups)
          file-info--body body
          file-info--clock-key (file-info--available-clock-key bindings)
          file-info--header (file-info--format-handlers file-info--live-handlers))
    (when file-info--clock-key
      (push (list file-info--clock-key 'file-info--goto-clock) bindings))
    (let ((menu (eval `(defhydra ,file-info--hydra
                         (:hint nil :exit t :post (file-info--stop-refresh))
                         "\n%s(file-info--hint)"
                         ,@bindings))))
      (call-interactively menu)
      (when (and hydra-curr-map (eq hydra-curr-body-fn menu))
        (file-info--start-refresh)))))

;;;###autoload
(defun file-info-show ()
  "Show information about current file."
  (interactive)
  (file-info--show-hydra))

(provide 'file-info)
;;; file-info.el ends here
