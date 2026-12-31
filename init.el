;;; init.el --- -*- lexical-binding: t -*-

;;; Commentary:
;;; Code:

;;; StartUp
(defvar +my/start-time (current-time))

;; early-init.el raises the GC threshold; gcmh takes over after startup.
(add-hook 'emacs-startup-hook
          (lambda ()
            "Recover GC values after startup."
            ;; gcmh collects whenever Emacs goes idle; while typing, this
            ;; base keeps collections (and their pauses) rare.
            (setq gc-cons-threshold (* 4 1024 1024)
                  gc-cons-percentage 0.1)))

;; Some packages do not declare a binding dialect; keep their sources intact.
(require 'warnings)
(add-to-list 'warning-suppress-log-types '(files missing-lexbind-cookie))

;; Load init-custom.el if it exists
(load (expand-file-name "init-custom.el" user-emacs-directory) nil 'nomessage)

;; Start Rime here, before any package is loaded.  Its module dlopens
;; librime's plugin libraries, and dyld's slow path walks every image mapped
;; into the process: 0.4s now versus ~5s once the daemon is fully loaded.
(when (and (daemonp) (bound-and-true-p +self/use-rime))
  (let* ((builds (expand-file-name "elpaca/builds" user-emacs-directory))
         (dir (expand-file-name "rime" builds)))
    (when (and (file-exists-p (expand-file-name "librime-emacs.dylib" dir))
               (file-directory-p (expand-file-name "Rime/" user-emacs-directory)))
      (condition-case err
          (progn
            ;; rime.el requires `dash'; elpaca will activate both later.
            (dolist (dep '("rime" "dash"))
              (when (file-directory-p (expand-file-name dep builds))
                (add-to-list 'load-path (expand-file-name dep builds))))
            (setq rime-user-data-dir (expand-file-name "Rime/" user-emacs-directory))
            (require 'rime)
            (rime--load-dynamic-module))
        (error (message "Rime early start failed: %s"
                        (error-message-string err)))))))

(defvar +my/first-input-hook nil)
(defun +my/first-input-hook-fun ()
  "A hook run after the first input."
  (when +my/first-input-hook
    (run-hooks '+my/first-input-hook)
    (setq +my/first-input-hook nil))
  (remove-hook 'pre-command-hook '+my/first-input-hook-fun))
(unless (daemonp)
  (add-hook 'pre-command-hook '+my/first-input-hook-fun))


;;; Const
;; Load env
(let ((my-env-file (expand-file-name "env" user-emacs-directory)))
  ;; 仅在 GUI 或 Daemon 模式下，且文件存在时运行
  (when (and (or (display-graphic-p) (daemonp))
             (file-readable-p my-env-file))
    (with-temp-buffer
      (insert-file-contents my-env-file)
      ;; 按行处理，更清晰
      (dolist (line (split-string (buffer-string) "\n" t))
        ;; 忽略注释行 (#开头) 和空行
        (unless (string-prefix-p "#" line)
          (let ((parts (split-string line "=" t)))
            ;; 确保至少有一个 "=" 分割 key 和 value
            (when (cdr parts)
              (let ((key (car parts))
                    ;; Value 可能是 "A=B=C" 这种形式，需要把剩下的拼回去
                    (val (mapconcat #'identity (cdr parts) "=")))
                ;; 使用 Emacs 内置 API 设置环境变量
                (setenv key val)))))))

    ;; 环境变量加载完毕后，根据新的 PATH 更新 exec-path
    (let ((new-path (getenv "PATH")))
      (when new-path
        (setq exec-path (split-string new-path path-separator))))

    ;; 根据新的 SHELL 更新 shell-file-name
    (let ((new-shell (getenv "SHELL")))
      (when new-shell
        (setq shell-file-name new-shell)))))

;; UserInfo
(setq user-full-name "theFool32")
(setq user-mail-address "saber.rl32@gmail.com")
;; -UserInfo

;; Consts
(defconst *sys/gui*
  (or (display-graphic-p) (daemonp))
  "Are we running on a GUI Emacs?")

(defconst *sys/mac*
  (eq system-type 'darwin)
  "Are we running on a Mac system?")

(defconst *git*
  (executable-find "git")
  "Do we have git?")

;;; Package Manager
;;;; Use-package after-call
(require 'use-package-core)

(defun use-package-handler/:after-call (name _keyword hooks rest state)
  "Add keyword `:after-call' to `use-package'.
Trigger loading of the package when any symbol in HOOKS is called
or triggered (if it is a hook variable)."
  (if (plist-get state :demand)
      (use-package-process-keywords name rest state)
    (let ((fn-sym (make-symbol (format "use-package--after-call-%s-h" name)))
          (hook-forms nil)
          (advice-forms nil)
          (cleanup-forms nil))

      ;; 1. 编译期预处理：区分 Hook 和 Advice
      (dolist (sym hooks)
        (if (string-match-p "-\\(?:functions\\|hook\\)$" (symbol-name sym))
            ;; 处理 Hook 变量
            (progn
              (push `(add-hook ',sym #',fn-sym) hook-forms)
              (push `(remove-hook ',sym #',fn-sym) cleanup-forms))
          ;; 处理函数 Advice
          (push `(advice-add #',sym :before #',fn-sym) advice-forms)
          (push `(advice-remove #',sym #',fn-sym) cleanup-forms)))

      (use-package-concat
       ;; 2. 定义一次性处理函数
       `((fset ',fn-sym
               (lambda (&rest _)
                 ;; 移除自身的清理逻辑 (Self-cleanup)
                 ,@cleanup-forms
                 ;; 加载包
                 (condition-case e
                     (let ((default-directory user-emacs-directory))
                       (require ',name))
                   ((debug error)
                    (message "Failed to load deferred package %s: %s" ',name e))))))
       ;; 3. 注册 Hook 和 Advice
       hook-forms
       advice-forms
       ;; 4. 继续处理后续关键字
       (use-package-process-keywords name rest state)))))

;; 注册关键字
(add-to-list 'use-package-deferring-keywords :after-call)
(setq use-package-keywords (use-package-list-insert :after-call use-package-keywords :after))

;; 定义规范化逻辑 (确保参数总是列表)
(defalias 'use-package-normalize/:after-call #'use-package-normalize-symlist)

;;;; Load packages eagerly in a daemon
(defconst +my/use-package-lazy-keywords
  (append '(:hook :bind :magic :magic-fallback)
          use-package-deferring-keywords)
  "Keywords which give a package a lazy load trigger of its own.
A daemon loads everything eagerly by default; packages carrying one of
these keywords keep their trigger instead, so only the packages without
any are demanded at startup.")

(defun +my/use-package-eager-in-daemon (normalize name args)
  "Normalize package NAME with ARGS, honoring lazy loading in a daemon.
NORMALIZE is the original `use-package-normalize-keywords' function.
Keep dependency ordering, conditions, bindings, and mode hooks intact."
  (when (daemonp)
    (let* ((groups (use-package-split-when #'keywordp args))
           (demanded (assq :demand groups)))
      ;; Drop the form's own :defer/:demand so the decision below is final.
      (setq args (apply #'append
                        (seq-remove (lambda (group) (memq (car group) '(:defer :demand)))
                                    groups)))
      (cond (demanded (setq args (append demanded args)))
            ((seq-some (lambda (group) (memq (car group) +my/use-package-lazy-keywords))
                       groups))
            (t (setq args (append '(:demand t) args))))))
  (funcall normalize name args))

(advice-add 'use-package-normalize-keywords :around
            #'+my/use-package-eager-in-daemon)
(when (daemonp)
  ;; `+my/use-package-eager-in-daemon' decides demand per form.
  (setq use-package-always-defer nil
        use-package-always-demand nil))

;;;; elpaca

;;  FIXME: still slow when startup (~0.5s)
(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
;; A byte-compiled init expands `elpaca' to a direct call of this function;
;; the autoload file alone does not define it.
(require 'elpaca)
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Install use-package support
(elpaca elpaca-use-package
  (elpaca-use-package-mode)
  (setq elpaca-use-package-by-default t))

(mapc
 (lambda (p) (add-to-list 'elpaca-ignored-dependencies p))
 '(xref tramp eglot use-package project org recentf winner
        tramp-sh flymake simple diff-mode smerge-mode python css-mode custom
        server help elec-pair paren tab-bar hl-line pulse prog-mode
        lisp-mode treesit imenu eldoc))

;; Block until current queue processed.
(elpaca-wait)

;;; Helper Functions
;;;###autoload
(defun +my/kill-other-buffers ()
  "Kill all other buffers."
  (interactive)
  (mapc 'kill-buffer (delq (current-buffer) (buffer-list))))

;;;###autoload
(defun +my/imenu ()
  "Consult-outline in `org-mode' unless imenu."
  (interactive)
  (if (derived-mode-p 'org-mode)
      (consult-org-heading)
    (consult-imenu)))

;;;###autoload
(defun +my/rename-file()
  "Rename file while using current file as default."
  (interactive)
  (let ((file-from (read-file-name "Move from: " default-directory (file-name-nondirectory buffer-file-name)))
        (file-to (read-file-name "Move to:" default-directory)))
    (rename-file file-from file-to)
    (when (string= (file-truename file-from) (file-truename (buffer-file-name)))
      (kill-buffer)
      (find-file file-to))))

;;;###autoload
(defun +my/delete-file ()
  "Put current buffer file to top."
  (interactive)
  (delete-file
   (read-file-name "Delete: " default-directory (file-name-nondirectory buffer-file-name)))
  (unless (file-exists-p (buffer-file-name))
    (kill-current-buffer)))


;;;###autoload
(defun +my/open-recent ()
  "Open recent directory in Dired or file otherwise."
  (interactive)
  (unless recentf-mode (recentf-mode 1))
  (let* ((candidates (if (derived-mode-p 'dired-mode)
                         (delete-dups (mapcar #'file-name-directory recentf-list))
                       (mapcar #'abbreviate-file-name
                               ;; (-filter (lambda (filename) (not (file-directory-p filename)))
                               (-filter (lambda (filename) (not (string= "/" (substring filename -1))))
                                        recentf-list)))))
    (find-file
     (consult--read
      candidates
      :prompt "Find recent file: "
      :sort nil
      :require-match t
      :category 'file
      :state (consult--file-preview)
      :history 'file-name-history
      ))))

;;;###autoload
(defun +my/save-file ()
  "Save files including org agenda."
  (interactive)
  (if (derived-mode-p 'org-agenda-mode)
      (org-save-all-org-buffers)
    (save-buffer)))

;;;###autoload
(defvar +my/profiler--started nil)
(defun +my/profiler-toggle ()
  "Start ro stop profiler."
  (interactive)
  (if +my/profiler--started
      (progn
        (profiler-stop)
        (profiler-report)
        (setq +my/profiler--started nil))
    (profiler-start 'cpu+mem)
    (setq +my/profiler--started t)))


(defun +my/region-or-symbol ()
  "Return the active region, or the symbol at point."
  (if (use-region-p)
      (buffer-substring-no-properties (region-beginning) (region-end))
    (thing-at-point 'symbol)))

;;;###autoload
(defun +my/google-it (&optional word)
  "Google WORD."
  (interactive (list (+my/region-or-symbol)))
  (browse-url (concat "https://www.google.com/search?q=" word)))

;;;###autoload
(defun +my/replace (&optional word)
  "Make it eary to use `:%s' to replace WORD."
  (interactive (list (+my/region-or-symbol)))
  (let* ((word (replace-regexp-in-string "\\\\" "\\\\\\\\" word))
         (word (replace-regexp-in-string "/" "\\\\/" word)))
    (evil-ex (concat "%s/" word "/" word))))

(defun +my/open-in-osx-finder (file)
  "Open FILE in `Finder'."
  (interactive "GFile: ")
  (let* ((file (expand-file-name file))
         (script (concat
	              "set thePath to POSIX file \"" file "\"\n"
	              "tell application \"Finder\"\n"
	              " set frontmost to true\n"
	              " reveal thePath \n"
	              "end tell\n")))
    (start-process "osascript-getinfo" nil "osascript" "-e" script)))

(defun +my/quick-look (&optional file)
  "Open FILE with quick look."
  (interactive
   (list
    (if (derived-mode-p 'dired-mode)
        (car (dired-get-marked-files))
      (read-file-name "File:" default-directory buffer-file-name))))
  (call-process-shell-command (concat "qlmanage -p \"" (expand-file-name file) "\"")))

(defun +my/org-datetree-find-date-create (&optional time)
  "Return the Archived container under TIME's diary date, creating it if needed."
  (require 'org-reverse-datetree)
  (save-restriction
    (widen)
    ;; Reuse dates in the old Sunday-based tree without moving historical entries.
    (let* ((time (or time (current-time)))
           (level (length (org-reverse-datetree--get-level-formats)))
           (date-regexp (concat "^" (regexp-quote (make-string level ?*)) " +"
                                (format-time-string "%F" time)
                                "\\(?:[ \t]\\|$\\)")))
      (goto-char (point-min))
      (if (re-search-forward date-regexp nil t)
          (beginning-of-line)
        (org-reverse-datetree-goto-date-in-file time)))
    (let* ((level (1+ (org-current-level)))
           (stars (make-string level ?*)))
      (org-narrow-to-subtree)
      (goto-char (point-min))
      (unless (re-search-forward
               (concat "^" (regexp-quote stars)
                       " +Archived\\(?:[ \t]+:[^ \t\n]+:\\)?[ \t]*$")
               nil t)
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert stars " Archived\n")
        (forward-line -1))
      (line-beginning-position))))

(defun +my-org--archive-time ()
  "Return the time to file the entry at point under in the diary.
Prefer CLOSED; otherwise fall back to the latest clock, then the first
inactive timestamp (for example CREATED), and finally the current time.
This mirrors `org-reverse-datetree-entry-time' so a done task without a
CLOSED stamp lands under the same date the datetree package would pick."
  (or (when-let* ((closed (org-entry-get nil "CLOSED")))
        (org-time-string-to-time closed))
      (progn
        (require 'org-reverse-datetree)
        (when-let* ((clocks (org-reverse-datetree--clocks)))
          (cl-reduce (lambda (a b) (if (time-less-p a b) b a)) clocks)))
      (save-excursion
        (org-back-to-heading t)
        (when (re-search-forward org-ts-regexp-inactive
                                 (org-entry-end-position) t)
          (org-time-string-to-time (match-string 1))))
      (current-time)))

(defun +my-org/mark-done ()
  "Move the closed task at point into diary.org under its CLOSED date.
When the task has no CLOSED stamp, derive the date from its other
timestamps instead.  Preserve the subtree, IDs, and plan properties;
save the source and diary."
  (interactive)
  (unless (derived-mode-p 'org-mode)
    (user-error "Archive a closed task from its Org buffer"))
  (require 'org-refile)
  (require 'org-id)
  (org-back-to-heading t)
  (barf-if-buffer-read-only)
  (unless (org-entry-is-done-p)
    (user-error "Mark the task as completed before archiving"))
  (when (and buffer-file-name
             (equal (file-truename buffer-file-name)
                    (file-truename +org-capture-file-diary)))
    (user-error "The task is already in diary.org"))
  (let* ((source (current-buffer))
         (closed (+my-org--archive-time))
         (ids (save-restriction
                (org-narrow-to-subtree)
                (delq nil (org-map-entries
                           (lambda () (org-entry-get nil "ID"))))))
         (diary (find-file-noselect +org-capture-file-diary))
         (target (with-current-buffer diary
                   (barf-if-buffer-read-only)
                   (+my/org-datetree-find-date-create closed)))
         (org-refile-keep nil)
         (org-log-refile nil)
         (org-reverse-note-order t)
         (mark-active nil))
    (org-refile nil nil (list "Archived" +org-capture-file-diary nil target))
    (dolist (id ids)
      (org-id-add-location id +org-capture-file-diary))
    (with-current-buffer diary (save-buffer))
    (with-current-buffer source
      (when buffer-file-name (save-buffer)))
    (message "Archived task to diary.org: %s" (format-time-string "%F" closed))))

(defvar project--ignore-list
  '("/opt/homebrew/"))

(defun my-project--ignored-p (path)
  "Return non-nil when PATH is under an ignored project root."
  (and path
       (cl-some (lambda (ignore)
                  (string-prefix-p (file-truename ignore) (file-truename path)))
                project--ignore-list)))

;;; Global Configuration
;; UTF8Coding
(set-selection-coding-system 'utf-8)
(prefer-coding-system 'utf-8)
(set-language-environment "UTF-8")
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(setq locale-coding-system 'utf-8)
;; Treat clipboard input as UTF-8 string first; compound text next, etc.
(when *sys/gui*
  (setq x-select-request-type '(UTF8_STRING COMPOUND_TEXT TEXT STRING)))
;; -UTF8Coding

(setq default-directory (concat (getenv "HOME") "/"))

;; Replace selection on insert
(delete-selection-mode 1)

;; Map Alt key to Meta
(setq x-alt-keysym 'meta)
(setq mac-command-modifier 'meta) ; make cmd key do Meta
(setq mac-option-modifier 'super) ; make opt key do Super
(setq mac-control-modifier 'control) ; make Control key do Control
(setq ns-function-modifier 'hyper)  ; make Fn key do Hyper

;; When buffer is closed, saves the cursor location
(save-place-mode 1)

;; Set history-length longer
(setq-default history-length 500)
;; -History

;; SmallConfigs
;; Turn Off Cursor Alarms
(setq ring-bell-function 'ignore)

;; Show Keystrokes in Progress Instantly
(setq echo-keystrokes 0.1)

;; Don't Lock Files
(setq create-lockfiles nil)
(setq make-backup-files nil)
(setq auto-save-default nil)

;; Move files to trash when deleting
(setq delete-by-moving-to-trash t)

;; Better Compilation
(setq-default compilation-always-kill t) ; kill compilation process before starting another

(setq-default compilation-ask-about-save nil) ; save all buffers on `compile'

(setq-default compilation-scroll-output t)

;; ad-handle-definition warnings are generated when functions are redefined with `defadvice',
;; they are not helpful.
(setq ad-redefinition-action 'accept)

;; Move Custom-Set-Variables to Different File
(setq custom-file (concat user-emacs-directory "custom-set-variables.el"))
(load custom-file 'noerror)

;; So Long mitigates slowness due to extremely long lines.
(when (fboundp 'global-so-long-mode)
  (global-so-long-mode))

;; for long line
(setq-default bidi-display-reordering nil)
(setq bidi-inhibit-bpa t
      long-line-threshold 1000
      large-hscroll-threshold 1000
      syntax-wholeline-max 1000)

;; Add a newline automatically at the end of the file upon save.
(setq require-final-newline t)

;; Default .args, .in, .out files to text-mode
(add-to-list 'auto-mode-alist '("\\.in\\'" . text-mode))
(add-to-list 'auto-mode-alist '("\\.out\\'" . text-mode))
(add-to-list 'auto-mode-alist '("\\.args\\'" . text-mode))
;; -SmallConfigs

;; Sync my code on save.  `rc -b' returns at once and folds the request into
;; the sync already running, so saving never waits for rsync.
(when +self/use-rc-to-sync
  (add-hook 'after-save-hook
            (lambda ()
              (when (or (derived-mode-p 'prog-mode) (derived-mode-p 'yaml-ts-mode))
                (start-process "rc" nil "rc" "-q" "-b")))))

;; _ as part of a word
(modify-syntax-entry ?_ "w")
(defalias 'forward-evil-word 'forward-evil-symbol)

;; Don't ping things that look like domain names.
(setq command-line-ns-option-alist nil)

(setq vc-follow-symlinks t)


;; Disable message for some functions
(defun suppress-message-advice-around (fun &rest args)
  (let (message-log-max)
    (with-temp-message (or (current-message) "")
      (apply fun args))))
(advice-add 'save-buffer :around 'suppress-message-advice-around)

(defun filter-command-error-function (data context caller)
  "Ignore the `'buffer-read-only', `beginning-of-line', `end-of-line', `beginning-of-buffer', `end-of-buffer' signals; pass the rest to the default handler."
  (when (not (memq (car data) '(buffer-read-only
                                beginning-of-line
                                end-of-line
                                beginning-of-buffer
                                end-of-buffer)))
    (command-error-default-function data context caller)))

(setq command-error-function #'filter-command-error-function)

;; (setq-default which-func-modes '(emacs-lisp-mode python-mode python-ts-mode org-mode latex-mode))
;; (which-function-mode +1)

(use-package breadcrumb
  :ensure (:host github :repo "joaotavora/breadcrumb")
  ;;  FIXME: it is slow..
  :hook ((prog-mode org-mode LaTeX-mode) . breadcrumb-local-mode)
  )

(use-package server
  :ensure nil
  :defer 5
  :commands (server-running-p)
  :config
  (when (eq system-type 'darwin)
    (load (expand-file-name "macos/emacs-server-recovery.el" user-emacs-directory)
          nil 'nomessage))
  ;; Daemon startup starts its own server after loading the init file.
  (unless (daemonp)
    (or (server-running-p) (server-start))))

(use-package ws-butler
  :hook (prog-mode . ws-butler-mode))

;; YorN
(setq use-short-answers t)
;; -YorN

;;; Evil
;;;; Evil configuration
(use-package evil
  :ensure t
  :hook (elpaca-after-init . evil-mode)
  :demand t
  :init
  (setq evil-want-keybinding nil)
  :preface
  (setq evil-want-visual-char-semi-exclusive t
        evil-ex-search-vim-style-regexp t
        evil-ex-substitute-global t
        evil-ex-visual-char-range t  ; column range for ex commands
        evil-mode-line-format 'nil
        ;; more vim-like behavior
        evil-symbol-word-search t
        ;; cursor appearance
        evil-normal-state-cursor 'box
        evil-insert-state-cursor 'bar
        evil-visual-state-cursor 'hollow
        ;; Only do highlighting in selected window so that Emacs has less work
        ;; to do highlighting them all.
        evil-ex-interactive-search-highlight 'selected-window
        evil-split-window-below t
        evil-vsplit-window-right t
        evil-undo-system 'undo-redo)

  :config
  (evil-select-search-module 'evil-search-module 'evil-search)
  (put 'evil-define-key* 'lisp-indent-function 'defun)

  ;; stop copying each visual state move to the clipboard:
  ;; https://bitbucket.org/lyro/evil/issue/336/osx-visual-state-copies-the-region-on
  ;; grokked from:
  ;; http://stackoverflow.com/questions/15873346/elisp-rename-macro
  (advice-add #'evil-visual-update-x-selection :override #'ignore)

  ;; Start help-with-tutorial in emacs state
  ;; (advice-add #'help-with-tutorial :after (lambda (&rest _) (evil-emacs-state +1)))

  ;; Allows you to click buttons without initiating a selection
  (define-key evil-motion-state-map [down-mouse-1] nil)

  (with-eval-after-load 'general
    (general-define-key :keymaps 'evil-window-map
                        "C-h" 'evil-window-left
                        "C-j" 'evil-window-down
                        "C-k" 'evil-window-up
                        "C-l" 'evil-window-right))
  )

;; Org's eager configuration requires Dash before the remaining queues run.
(use-package dash
  :demand t)

;; Leader def
(use-package general
  :after evil
  :demand t
  :config
  (general-create-definer tab-def
    :states '(normal visual emacs motion)
    :keymaps 'override
    :prefix "C-s"
    )

  (tab-def
    "" nil
    "c" '(tab-new :wk "New")
    "r" '(tab-bar-rename-tab :wk "Rename")
    "d" '(tab-bar-close-tab :wk "Close")
    "s" '(tab-bar-select-tab-by-name :wk "Select")
    ;; Without an argument, the command selects the tab named by its digit key.
    "1" '(tab-bar-select-tab :wk "Select 1")
    "2" '(tab-bar-select-tab :wk "Select 2")
    "3" '(tab-bar-select-tab :wk "Select 3")
    "4" '(tab-bar-select-tab :wk "Select 4")
    "5" '(tab-bar-select-tab :wk "Select 5")
    )

  (general-create-definer leader-def
    :states '(normal visual emacs motion)
    :keymaps 'override
    :prefix "SPC"
    )
  (general-create-definer local-leader-def
    :states '(normal visual emacs motion)
    :keymaps 'override
    :prefix ",")

  (local-leader-def
    "w" 'evil-avy-goto-word-1
    "/" 'evilnc-comment-or-uncomment-lines)

  (general-evil-define-key 'normal
      '(LaTeX-mode-map yaml-ts-mode-map)
    "<tab>" 'my/smart-fold-toggle)

  (general-evil-define-key 'normal
      '(emacs-lisp-mode-map python-mode-map python-ts-mode-map web-mode-map
        js-mode-map js-ts-mode-map typescript-ts-mode-map tsx-ts-mode-map
        css-mode-map css-ts-mode-map markdown-ts-mode-map)
    "<tab>" 'my/fold-at-line
    "TAB" 'my/fold-at-line
    "za" 'my/fold-at-line
    "zc" 'my/fold-close
    "zo" 'my/fold-open
    "zM" 'my/fold-close-all
    "zR" 'my/fold-open-all)

  ;; evil mode
  (general-def 'normal
    "/" '+my/consult-line
    "?" (lambda () (interactive) (+my/consult-line t))
    "gd" 'xref-find-definitions
    "gr" 'xref-find-references
    "gD" 'xref-find-definitions-other-window)

  ;; Navigation
  (general-def 'insert
    "C-a" 'beginning-of-line
    "C-e" 'end-of-line)

  ;; (general-def 'insert
  ;;   "C-o" 'evil-normal-state)

  (general-def "<escape>" 'keyboard-quit)
  (general-def "C-<tab>" 'tab-next)

  (leader-def
    "" nil
    ;; "<SPC>" '(execute-extended-command :wk "M-x")
    "<SPC>" '(switch-to-buffer :wk "Switch buffer") ;; maybe `switch-to-buffer' is used more frequently
    "/" '((lambda() (interactive) (+my/consult-ripgrep default-directory)) :wk "Search here")
    "?" '(+consult-ripgrep-at-point :wk "Search symbol here")
    "." '(find-file :wk "Find file")
    ":" '(pp-eval-expression :wk "Evil expression")
    ";" '(+my/open-org-agenda :wk "Agenda")
    "x" '(org-capture :wk "Org capture")
    "r" '(er/expand-region :wk "expand-region")
    "k" '(+my/replace :wk "Replace")
    "y" '(consult-yank-from-kill-ring :wk "Kill ring")

    "b" '(:wk "Buffer")
    "b[" '(previous-buffer :wk "Previous buffer")
    "b]" '(next-buffer :wk "Next buffer")
    "bb" '(switch-to-buffer :wk "Switch buffer")
    "bk" '(kill-current-buffer :wk "Kill buffer")
    "bd" '((lambda () (interactive) (kill-current-buffer) (evil-quit)) :wk "Kill and close")
    "bq" '(evil-quit :wk "evil-quit")
    "bK" '(+my/kill-other-buffers :wk "Kill other buffers")
    "bs" '(basic-save-buffer :wk "Save buffer")
    "bS" '(evil-write-all :wk "Save all buffer")

    "f" '(:wk "Files")
    "ff" '(find-file :wk "Find file")
    "fr" '(+my/open-recent :wk "Recent file")
    "fs" '(+my/save-file :wk "Save file")
    "fd" '(dired-jump :wk "Current directory")
    "fe" '((lambda() (interactive)(find-file user-init-file)) :wk "init.el")
    "fo" '((lambda() (interactive) (find-file (format "%s/%s.org" +self/org-base-dir (completing-read "Open org files:" (mapcar (lambda (f) (file-name-base f)) +org-files))))) :wk "Org files")
    "fh" '((lambda() (interactive)(consult-fd default-directory)) :wk "Find file here")
    "fH" '((lambda() (interactive)(find-file (read-file-name "Remote: " "/scp:"))) :wk "Remote")

    "z" '(consult-dir :wk "z.lua")

    "fE" '(:wk "File Encoding")
    "fEr" '(revert-buffer-with-coding-system :wk "Revert encoding")
    "fEs" '(set-buffer-file-coding-system :wk "Set encoding")

    "j" '(:wk "Jump")
    "jj" '(evil-avy-goto-char :wk "Jump to character")
    "jl" '(evil-avy-goto-line :wk "Jump to line")
    "je" '(+vertico/jump-list :wk "Jump-list")

    "s" '(:wk "Search")
    "sb" '((lambda () (interactive) (+my/consult-line t)) :wk "Search buffer")
    "si" '(+my/imenu :wk "Jump to symbol")
    "sp" '(+my/consult-ripgrep :wk "Search project")
    "sT" '(load-theme :wk "Load theme")
    "sh" '((lambda() (interactive) (+my/consult-ripgrep default-directory)) :wk "Search here")
    "sd" '(devdocs-lookup-at-point :wk "Search devdocs")
    "sD" '(devdocs-search-at-point :wk "Search devdocs")
    "sg" '(+my/google-it :wk "Google")

    "c" '(:wk "Code")
    "cf" '(format-all-buffer :wk "Format buffer")
    "cw" '(delete-trailing-whitespace :wk "Delete trailing whitespace")
    "cm" '(symbol-overlay-put :wk "Mark")

    "e" '(:wk "Error")
    "es" '(flymake-start :wk "Check current buffer")
    "el" '(consult-flymake :wk "List errors")
    "eP" '(flymake-show-project-diagnostics :wk "Show project errors")
    "eb" '(flymake-show-buffer-diagnostics :wk "Show buffer errors")
    "en" '(flymake-goto-next-error :wk "Next error")
    "ep" '(flymake-goto-prev-error :wk "Previous error")


    "g" '(:wk "Git")
    "gs" '(magit-status :wk "status")
    "ga" '(magit-stage-file :wk "stage file")
    "gp" '(magit-push :wk "push")
    "gc" '(magit-commit :wk "commit")
    ;; "gu" '((lambda() (interactive)(progn (call-interactively 'magit-stage-file) (call-interactively 'magit-commit))) :wk "stage and commit")
    "gu" '(aborn/simple-git-commit-push :wk "stage and commit")
    "gb" '(magit-branch-checkout :wk "checkout")
    "gB" '(magit-blame :wk "blame")
    "gf" '(magit-fetch :wk "fetch")
    "gF" '(magit-pull :wk "pull")
    "gl" '(magit-log :wk "log")
    "go" '(magit-open-repo :wk "open repo")
    "gm" '(my-conventional-commit-picker :wk "git message")

    "w" '(:wk "Window")
    ;; :sp
    "-" '(evil-window-split :wk "Split window vertically")
    ;; :vsp
    "\\" '(evil-window-vsplit :wk "Split window horizontally")
    "wj" '(evil-window-down :wk "Focus window down")
    "wk" '(evil-window-up :wk "Focus window up")
    "wh" '(evil-window-left :wk "Focus window left")
    "wl" '(evil-window-right :wk "Focus window right")
    "w=" '(balance-windows :wk "balance windows")
    "wu" '(winner-undo :wk "Undo window")
    "wr" '(winner-redo :wk "Redo window")
    "ws" '(ace-window :wk "Select window")
    "wo" '(delete-other-windows :wk "Maximize window")
    "wR" '(desktop-read :wk "Restore session")
    "wS" '(desktop-save-in-desktop-dir :wk "Save session")

    "t" '(:wk "Toggle")
    "tl" '(toggle-truncate-lines :wk "Line wrap")
    "td" '(toggle-debug-on-error :wk "Debug on error")
    "te" '(popterm-window-toggle :wk "popterm bottom")
    "tf" '(+popterm-toggle-dwim :wk "popterm float")
    "tt" '(dirvish :wk "Dirvish")
    "ts" '(dirvish-side :wk "Dirvish side")
    "tc" '(olivetti-mode :wk "Center")
    "ti" '(toggle-indent :wk "Indent")
    "tp" '(+my/profiler-toggle :wk "Profiler")
    "tb" '(blamer-mode :wk "Blame")

    "o" '(:wk "Open")
    "om" '(mu4e :wk "Mail")
    "oy" '(gt-translate :wk "Translate at point")
    "oY" '(gt-do-translate-prompt :wk "Translate")
    ;; "oY" '((lambda () (interactive) (maple-translate+ (read-from-minibuffer "Translate word: "))):wk "Translate")
    "oe" '(ghostel :wk "Shell")
    "ot" '(org-todo-list :wk "Org Todo")
    "ox" '(org-agenda :wk "Org agenda")
    "ob" '(ebib :wk "Ebib")
    "oc" '(cfw:open-org-calendar :wk "Calendar")
    "od" '(consult-mark-done :wk "Mark done")
    "oi" '(consult-clock-in :wk "Clock in")
    "oo" '((lambda () (interactive)(org-clock-out) (org-save-all-org-buffers)) :wk "Clock out")
    "op" '(org-pomodoro :wk "Pomodoro")
    "ou" '(browse-url :wk "Url")
    "og" '(gptel :wk "GPT")

    "a" '(:wk "AI")
    "aa" '(gptel-add :wk "Add")
    "as" '(gptel-send :wk "Send")
    "ar" '(gptel-rewrite :wk "Rewrite")
    "ac" '(+my/claude-ide :wk "Claude")
    "aC" '(claude-code-ide-menu :wk "Claude menu")
    "aR" '(+my/claude-ide-resume :wk "Claude resume")
    "aT" '(+my/claude-tmux-attach :wk "Claude attach")
    "ae" '(+my/claude-compose :wk "Claude prompt")
    "ai" '(+my/claude-compose-add-ref :wk "Claude mention")
    "at" '(claude-code-ide-toggle :wk "Claude toggle")

    "p" '(:wk "Project")
    "pp" '(project-switch-project :wk "Switch project")
    "pf" '(project-find-file :wk "Find file in project")
    "pt" '(consult-todo-project :wk "List project tasks")
    "pk" '(project-kill-buffers :wk "Kill project buffers")

    "q" '(:wk "Quit")
    ;; "qq" '(kill-emacs :wk "Quit")
    "qq" '(save-buffers-kill-terminal :wk "Quit")
    "qr" '(+my/desktop-restart :wk "Restart")

    "u" '((lambda() (interactive)
            (call-process-shell-command "rc" nil 0)
            ;; (call-process-shell-command "rs" nil 0)
            ;; (call-process-shell-command (concat "rs " (buffer-file-name)) nil 0)
            ) :wk "Sync code")
    )
  )

;; Built-in package configs below use these definers immediately in a daemon.
(when (daemonp) (elpaca-wait))

;;;; Evil related packages

(use-package evil-embrace
  :defer 1
  :after evil
  :commands (embrace-commander embrace-add-pair embrace-add-pair-regexp)
  :config
  (add-hook 'LaTeX-mode-hook 'embrace-LaTeX-mode-hook)
  (add-hook 'org-mode-hook 'embrace-org-mode-hook)
  (add-hook 'emacs-lisp-mode-hook 'embrace-emacs-lisp-mode-hook)

  ;; Add escaped-sequence support to embrace
  (setf (alist-get ?\\ (default-value 'embrace--pairs-list))
        (make-embrace-pair-struct
         :key ?\\
         :left-regexp "\\[[{(]"
         :right-regexp "\\[]})]"))
  (global-evil-surround-mode)
  (evil-embrace-enable-evil-surround-integration)
  )


(use-package evil-escape
  :after evil
  :hook (+my/first-input . evil-escape-mode)
  :init
  (setq evil-escape-excluded-states '(normal visual multiedit emacs motion)
        evil-escape-excluded-major-modes '(ghostel-mode)
        evil-escape-key-sequence "jk"
        evil-escape-delay 0.15)
  (evil-define-key* '(insert replace visual operator) 'global "\C-g" #'evil-escape)
  :config
  ;; no `evil-escape' in minibuffer
  (add-hook 'evil-escape-inhibit-functions #'minibufferp)
  )



(use-package evil-nerd-commenter
  :commands (evilnc-comment-operator
             evilnc-inner-comment
             evilnc-outer-commenter
             evilnc-comment-or-uncomment-lines
             evilnc-copy-and-comment-lines))

;; for visualization like substitute
(use-package evil-traces
  :after evil-ex
  :hook (+my/first-input . evil-traces-mode))

;; Allows you to use the selection for * and #
(use-package evil-visualstar
  :after evil
  :commands (evil-visualstar/begin-search
             evil-visualstar/begin-search-forward
             evil-visualstar/begin-search-backward)
  :init
  (evil-define-key* 'visual 'global
    "*" #'evil-visualstar/begin-search-forward
    "#" #'evil-visualstar/begin-search-backward))


(use-package evil-collection
  :defer nil
  :after evil
  :config
  (evil-collection-init)
  )

;; indent textobj
(use-package evil-indent-plus
  :after evil
  :hook (+my/first-input . evil-indent-plus-default-bindings)
  :commands (evil-indent-plus-default-bindings))
;; in/decrease number
;; (use-package evil-numbers)

(use-package evil-anzu
  :after evil
  :after-call evil-ex-search-next
  :config
  (global-anzu-mode)
  (add-hook 'evil-insert-state-entry-hook #'evil-ex-nohighlight)
  )

;;; Search
;;;; English

(use-package gt
  ;; :bind (("C-c g"   . gt-do-translate)
  ;;        ("C-c G"   . gt-do-translate-prompt)
  ;;        ("C-c u"   . gt-do-text-utility)
  ;;        ("C-c d g" . gt-do-translate)
  ;;        ("C-c d G" . gt-do-translate-prompt)
  ;;        ("C-c d p" . gt-do-speak)
  ;;        ("C-c d s" . gt-do-setup)
  ;;        ("C-c d u" . gt-do-text-utility))
  :commands (gt-do-translate-prompt gt-do-text-utility gt-translate)
  :init
  (setq gt-langs '(en zh)
        gt-buffer-render-follow-p t
        gt-buffer-render-window-config
        '((display-buffer-reuse-window display-buffer-in-direction)
          (direction . bottom)
          (window-height . 0.4)))

  (setq gt-pop-posframe-forecolor (face-foreground 'tooltip nil t)
        gt-pop-posframe-backcolor (face-background 'tooltip nil t))
  (when (facep 'posframe-border)
    (setq gt-pin-posframe-bdcolor (face-background 'posframe-border nil t)))
  :config
  (with-no-warnings
    (setq gt-preset-translators
          `((default . ,(gt-translator
                         :taker   (list (gt-taker :pick nil :if 'selection)
                                        (gt-taker :text 'paragraph :if '(Info-mode help-mode helpful-mode devdocs-mode))
                                        (gt-taker :text 'buffer :pick 'fresh-word
                                                  :if (lambda (translatror)
                                                        (and (not (derived-mode-p 'fanyi-mode)) buffer-read-only)))
                                        (gt-taker :text 'word))
                         :engines (if (display-graphic-p)
                                      (list (gt-bing-engine :if 'not-word)
                                            (gt-youdao-dict-engine :if 'word))
                                    (list (gt-bing-engine :if 'not-word)
                                          (gt-youdao-dict-engine :if 'word)
                                          (gt-youdao-suggest-engine :if 'word)
                                          (gt-google-engine :if 'word)))
                         :render  (list (gt-posframe-pop-render
                                         :if (lambda (translator)
                                               (and (display-graphic-p)
                                                    (not (derived-mode-p 'Info-mode 'help-mode 'helpful-mode 'devdocs-mode))
                                                    (not (member (buffer-name) '("COMMIT_EDITMSG")))))
                                         :frame-params (list :accept-focus nil
                                                             :width 70
                                                             :height 15
                                                             :left-fringe 16
                                                             :right-fringe 16
                                                             :border-width 1
                                                             :border-color gt-pin-posframe-bdcolor))
                                        (gt-overlay-render :if 'read-only)
                                        (gt-insert-render :if (lambda (translator) (member (buffer-name) '("COMMIT_EDITMSG"))))
                                        (gt-buffer-render))))
            (multi-dict . ,(gt-translator :taker (gt-taker :prompt t)
                                          :engines (list (gt-bing-engine)
                                                         (gt-youdao-dict-engine)
                                                         (gt-youdao-suggest-engine :if 'word)
                                                         (gt-google-engine))
                                          :render (gt-buffer-render)))
            (Text-Utility . ,(gt-text-utility :taker (gt-taker :pick nil)
                                              :render (gt-buffer-render)))))

    (defun gt--do-translate (dict)
      "Translate using DICT from the preset tranlators."
      (gt-start (alist-get dict gt-preset-translators)))

    (defun gt-do-translate-prompt ()
      "Translate with prompt using the multiple dictionaries."
      (interactive)
      (gt--do-translate 'multi-dict))

    (defun gt-do-text-utility ()
      "Handle the texts with the utilities."
      (interactive)
      (gt--do-translate 'Text-Utility))))

;;;; Look up

;;
;; dumb-jump

(use-package dumb-jump
  :hook (xref-backend-functions . dumb-jump-xref-activate)
  :commands dumb-jump-result-follow
  :config
  (setq dumb-jump-default-project "~/.emacs.d/"
        dumb-jump-prefer-searcher 'rg
        dumb-jump-aggressive nil
        dumb-jump-quiet t
        dumb-jump-selector 'completing-read)
  (add-hook 'dumb-jump-after-jump-hook #'better-jumper-set-jump))

;;
;; xref
(use-package xref
  :ensure nil
  :init
  (setq xref-search-program 'ripgrep)
  :hook ((xref-after-return xref-after-jump) . recenter))

(use-package better-jumper
  :hook (+my/first-input . better-jumper-mode)
  :preface
  ;; REVIEW Suppress byte-compiler warning spawning a *Compile-Log* buffer at
  ;; startup. This can be removed once gilbertw1/better-jumper#2 is merged.
  (defvar better-jumper-local-mode nil)
  :init
  (global-set-key [remap evil-jump-forward]  #'better-jumper-jump-forward)
  (global-set-key [remap evil-jump-backward] #'better-jumper-jump-backward)
  (global-set-key [remap xref-pop-marker-stack] #'better-jumper-jump-backward)
  :config
  (defun doom-set-jump-a (fn &rest args)
    "Set a jump point and ensure fn doesn't set any new jump points."
    (better-jumper-set-jump (if (markerp (car args)) (car args)))
    (let ((evil--jumps-jumping t)
          (better-jumper--jumping t))
      (apply fn args)))

  (dolist (fn (list #'kill-current-buffer #'+my/imenu #'+my/consult-line
                    #'find-file #'consult-fd #'consult-ripgrep
                    #'+my/consult-ripgrep #'+consult-ripgrep-at-point
                    ;; Use `better-jumper' instead of xref's marker stack
                    #'xref-push-marker-stack))
    (advice-add fn :around #'doom-set-jump-a))
  )

(with-eval-after-load 'xref
  (remove-hook 'xref-backend-functions #'etags--xref-backend))

(use-package avy
  :commands (avy-goto-char avy-goto-line))


;;; Completion
;;;; Vertico

(use-package pinyinlib
  :after orderless
  :after-call +my/first-input-hook-fun
  :config
  (defun completion--regex-pinyin (str)
    (orderless-regexp (pinyinlib-build-regexp-string str)))
  (add-to-list 'orderless-matching-styles 'completion--regex-pinyin)
  )


(use-package embark
  :ensure (embark :files (:defaults "*.el"))
  :after-call +my/first-input-hook-fun
  :after general
  :bind
  (("C-." . embark-act)         ;; pick some comfortable binding
   ("M-." . embark-dwim)
   ("C-/" . embark-export)
   ("C-h B" . embark-bindings) ;; alternative for `describe-bindings'
   :map embark-file-map
   ("r" . +my/rename-file)
   ("d" . +my/delete-file)
   ("X" . +my/open-in-osx-finder)
   ("SPC" . +my/quick-look)
   :map embark-identifier-map
   (";" . embrace-commander)
   ("D" . xref-find-definitions-other-window)
   :map embark-region-map
   (";" . embrace-commander)
   ("y" . evilnc-copy-and-comment-lines)
   ("V" . diff-hl-show-hunk)
   ("/" . evilnc-comment-or-uncomment-lines)
   ("=" . er/expand-region)
   )
  :custom
  (embark-cycle-key ".")
  (embark-help-key "?")
  :init
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  (general-define-key :states '(normal insert visual emacs)
                      "C-." 'embark-act
                      "M-." 'embark-dwim
                      "C-h B" 'embark-bindings)

  (setq embark-candidate-collectors
        (cl-substitute 'embark-sorted-minibuffer-candidates
                       'embark-minibuffer-candidates
                       embark-candidate-collectors))
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))
  (defun embark-which-key-indicator ()
    "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
    (lambda (&optional keymap targets prefix)
      (if (null keymap)
          (which-key--hide-popup-ignore-command)
        (which-key--show-keymap
         (if (eq (plist-get (car targets) :type) 'embark-become)
             "Become"
           (format "Act on %s '%s'%s"
                   (plist-get (car targets) :type)
                   (embark--truncate-target (plist-get (car targets) :target))
                   (if (cdr targets) "…" "")))
         (if prefix
             (pcase (lookup-key keymap prefix 'accept-default)
               ((and (pred keymapp) km) km)
               (_ (key-binding prefix 'accept-default)))
           keymap)
         nil nil t (lambda (binding)
                     (not (string-suffix-p "-argument" (cdr binding))))))))

  (setq embark-indicators
        '(embark-which-key-indicator
          embark-highlight-indicator
          embark-isearch-highlight-indicator))

  (defun embark-hide-which-key-indicator (fn &rest args)
    "Hide the which-key indicator immediately when using the completing-read prompter."
    (which-key--hide-popup-ignore-command)
    (let ((embark-indicators
           (remq #'embark-which-key-indicator embark-indicators)))
      (apply fn args)))

  (advice-add #'embark-completing-read-prompter
              :around #'embark-hide-which-key-indicator)
  )


(use-package embark-consult
  :demand t
  :after consult)

(use-package vertico
  :ensure (vertico :includes (vertico-quick vertico-repeat vertico-directory) :files (:defaults "extensions/vertico-*.el"))
  :hook (window-setup . vertico-mode)
  :config
  (setq vertico-cycle nil
        vertico-preselect 'first)

  (defun +vertico-restrict-to-matches ()
    (interactive)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert " ")
      (add-text-properties (minibuffer-prompt-end) (point-max)
                           '(invisible t read-only t cursor-intangible t rear-nonsticky t))))
  (define-key vertico-map (kbd "S-SPC") #'+vertico-restrict-to-matches)

  (defun +vertico/jump-list (jump)
    "Go to an entry in evil's (or better-jumper's) jumplist."
    (interactive
     (let (buffers)
       (unwind-protect
           (list
            (consult--read
             ;; REVIEW Refactor me
             (nreverse
              (delete-dups
               (delq
                nil (mapcar
                     (lambda (mark)
                       (when mark
                         (cl-destructuring-bind (path pt _id) mark
                           (let* ((visiting (find-buffer-visiting path))
                                  (buf (or visiting (find-file-noselect path t)))
                                  (dir default-directory))
                             (unless visiting
                               (push buf buffers))
                             (with-current-buffer buf
                               (goto-char pt)
                               (font-lock-fontify-region
                                (line-beginning-position) (line-end-position))
                               (format "%s:%d: %s"
                                       (car (cl-sort (list (abbreviate-file-name (buffer-file-name buf))
                                                           (file-relative-name (buffer-file-name buf) dir))
                                                     #'< :key #'length))
                                       (line-number-at-pos)
                                       (string-trim-right (or (thing-at-point 'line) ""))))))))
                     (cddr (better-jumper-jump-list-struct-ring
                            (better-jumper-get-jumps (better-jumper--get-current-context))))))))
             :prompt "jumplist: "
             :sort nil
             :require-match t
             :category 'jump-list))
         (mapc #'kill-buffer buffers))))
    (if (not (string-match "^\\([^:]+\\):\\([0-9]+\\): " jump))
        (user-error "No match")
      (let ((file (match-string-no-properties 1 jump))
            (line (match-string-no-properties 2 jump)))
        (find-file file)
        (goto-char (point-min))
        (forward-line (string-to-number line)))))

  (use-package vertico-quick
    :after vertico
    :ensure nil
    :bind (:map vertico-map
                ("M-q" . vertico-quick-insert)
                ("C-q" . vertico-quick-exit)))
  (use-package vertico-repeat
    :after vertico
    :ensure nil
    :bind ("C-c r" . vertico-repeat)
    :hook (minibuffer-setup . vertico-repeat-save)
    )
  (use-package vertico-directory
    :ensure nil
    :after vertico
    :after-call +my/first-input-hook-fun
    ;; More convenient directory navigation commands
    :bind (:map vertico-map
                ;; ("RET" . vertico-directory-enter)
                ("DEL" . vertico-directory-delete-char)
                ("C-w" . vertico-directory-delete-word))
    :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))
  )

;; A few more useful configurations...
(use-package emacs
  :ensure nil
  :init
  ;; (global-auto-revert-mode -1)
  ;; Add prompt indicator to `completing-read-multiple'; built in since Emacs 31.
  (when (< emacs-major-version 31)
    (defun crm-indicator (args)
      (cons (concat "[CRM] " (car args)) (cdr args)))
    (advice-add #'completing-read-multiple :filter-args #'crm-indicator))

  ;; Do not allow the cursor in the minibuffer prompt
  (setq minibuffer-prompt-properties
        '(read-only t cursor-intangible t face minibuffer-prompt))
  (add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

  ;; Enable recursive minibuffers
  (setq enable-recursive-minibuffers t)

  (setq completion-cycle-threshold 3)
  (setq tab-always-indent 'completion))


(use-package consult
  :after-call +my/first-input-hook-fun
  :ensure (:host github :repo "minad/consult")
  :bind (
         ([remap recentf-open-files] . consult-recent-file)
         ([remap imenu] . consult-imenu)
         ([remap switch-to-buffer] . consult-buffer)
         ("M-g o" . consult-outline)
         ("M-g h" . consult-org-heading)
         ("M-g a" . consult-org-agenda)
         ("<help> a" . consult-apropos)
         ("M-s m" . consult-multi-occur)
         )
  :init
  :config
  (setq consult-preview-key "M-.")
  (setq consult-narrow-key "<")

  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  (with-eval-after-load 'evil
    (define-key evil-ex-completion-map (kbd "C-r") #'consult-history)
    )

  ;; consult-imenu
  (with-eval-after-load 'consult-imenu
    (setq consult-imenu-config '((python-ts-mode :types
                                                 ((?c "Class"    font-lock-type-face)
                                                  (?C "Constant"    font-lock-constant-face)
                                                  (?f "Function"  font-lock-function-name-face)
                                                  (?m "Method"  font-lock-function-name-face)
                                                  (?v "Variable"  font-lock-variable-name-face)))
                                 (latex-mode :types
                                             ((?c "Class"    font-lock-type-face)
                                              (?C "Constant"    font-lock-constant-face)
                                              (?f "Function"  font-lock-function-name-face)
                                              (?m "Method"  font-lock-function-name-face)
                                              (?M "Module"  font-lock-type-face)
                                              (?v "Variable"  font-lock-variable-name-face)))
                                 (emacs-lisp-mode :toplevel "Functions"
                                                  :types ((?f "Functions" font-lock-function-name-face)
                                                          (?m "Macros"    font-lock-function-name-face)
                                                          (?p "Packages"  font-lock-constant-face)
                                                          (?t "Types"     font-lock-type-face)
                                                          (?h "Headings"  font-lock-doc-face)
                                                          (?v "Variables" font-lock-variable-name-face))))))

  (defun +my/consult-history-regexp (history)
    "Return the searchable part of the newest entry of HISTORY.
Grep history entries are prefixed with `#' and may carry a second
`#' before a filter; only the part handed to grep is a regexp."
    (let ((input (car-safe history)))
      (when (stringp input)
        (setq input (string-trim
                     (if (string-prefix-p "#" input) (substring input 1) input)))
        (if-let* ((end (string-match "#" input)))
            (string-trim (substring input 0 end))
          input))))

  (defun +my/consult-set-evil-search-pattern (&optional condition)
    "Repeat the last search with `n' and `N'.
Use the grep history when CONDITION is `rg', the line history otherwise."
    (let ((re (if (eq condition 'rg)
                  (+my/consult-history-regexp consult--grep-history)
                (car-safe consult--line-history))))
      (when (and (stringp re) (not (string-empty-p re)))
        (add-to-history 'evil-ex-search-history re)
        (setq evil-ex-search-pattern (list re t t))
        (setq evil-ex-search-direction 'forward)
        (anzu-mode t))))

  (defun +my/consult-line (&optional symbol)
    "Search the buffer with `consult-line'.
With SYMBOL, search for the symbol at point."
    (interactive "P")
    (evil-without-repeat ;; I use evil always
      (consult-line (when symbol (thing-at-point 'symbol)))
      (+my/consult-set-evil-search-pattern)))

  (setq consult-ripgrep-args
        "rga --null --line-buffered --color=never --max-columns=1000 --path-separator /   --smart-case --no-heading --with-filename --line-number --search-zip")

  (defun +my/consult-ripgrep (&optional dir initial)
    "Search DIR with ripgrep, then repeat it with `n' and `N'."
    (interactive "P")
    (consult-ripgrep dir initial)
    (+my/consult-set-evil-search-pattern 'rg))

  (defun +consult-ripgrep-at-point (&optional dir initial)
    (interactive (list prefix-arg (when-let* ((s (symbol-at-point)))
                                    (symbol-name s))))
    (consult-ripgrep dir initial)
    (+my/consult-set-evil-search-pattern 'rg))

  ;; HACK: consult has no orderless integration; compile the query with
  ;; orderless and hand the result to consult's highlighter.
  (defun consult--orderless-regexp-compiler (input type ignore-case &rest _config)
    (setq input (cdr (orderless-compile input)))
    (cons
     (mapcar (lambda (r) (consult--convert-regexp r type)) input)
     (lambda (str) (orderless--highlight input ignore-case str))))
  (defun consult--with-orderless (&rest args)
    (minibuffer-with-setup-hook
        (lambda ()
          (setq-local consult--regexp-compiler #'consult--orderless-regexp-compiler))
      (apply args)))
  (advice-add #'consult-ripgrep :around #'consult--with-orderless)


  (defvar consult-source-project-file
    `( :name     "Project File"
       :narrow   ?p
       :category file
       :face     consult-file
       :history  file-name-history
       :state    ,#'consult--file-state
       :new
       ,(lambda (file)
          (consult--file-action
           (expand-file-name file (consult--project-root))))
       :enabled
       ,(lambda ()
          consult-project-function)
       :items ,#'consult-project--project-files)
    "Project file source for `consult-buffer'.")
  (setq consult-project-buffer-sources '(consult-source-project-buffer-hidden
                                         consult-source-project-file
                                         consult-source-project-root-hidden))
  (defun consult-project--project-files ()
    "Compute the project files given the ROOT."
    (when-let* ((root (consult--project-root))
                (project (project--find-in-directory root))
                (files (project-files project)))
      (mapcar (lambda (f)
                (let* ((filename (file-relative-name f root))
                       (abs-filename (expand-file-name f root))
                       (result filename))
                  (propertize result 'multi-category `(file . ,(abbreviate-file-name abs-filename))))) files)))


  (autoload 'org-buffer-list "org")
  (defvar org-buffer-source
    `(:name     "Org"
                :narrow   ?o
                :category buffer
                :state    ,#'consult--buffer-state
                :hidden   t
                :items    ,(lambda () (mapcar #'buffer-name (org-buffer-list)))))

  (setq consult-buffer-sources '(consult-source-buffer consult-source-hidden-buffer consult-source-recent-file consult-source-project-file))
  (add-to-list 'consult-buffer-sources 'org-buffer-source 'append)

  (defun consult-imenu--create-key-name-eglot (prefix item types)
    "Create a key-name with optional prefix and type annotations."
    (let* ((name (copy-sequence (car item)))
           (name-type (get-text-property 0 'breadcrumb-kind name))
           (type (assoc name-type types))
           (pos (consult-imenu--normalize (or (car (get-text-property 0 'breadcrumb-region name)) (cdr item))))
           (key-name (concat (when prefix (concat prefix " ")) name)))

      (when type
        (add-face-text-property (if prefix (1+ (length prefix)) 0) (length key-name)
                                (nth 2 type) 'append key-name)

        (setq key-name (concat (car type) " " key-name))
        (put-text-property 0 (length (car type)) 'consult--type (nth 1 type) key-name))

      (list (cons key-name pos))))


  (defun consult-imenu--flatten-eglot (prefix face list types)
    "Flatten imenu LIST.
PREFIX is prepended in front of all items.
FACE is the item face.
TYPES is the mode-specific types configuration."
    (mapcan
     (lambda (item)
       (if (and (consp item) (stringp (car item)) (integer-or-marker-p (cdr item)))
           (consult-imenu--create-key-name-eglot prefix item types)

         (progn
           (append
            (consult-imenu--create-key-name-eglot prefix item types)

            (let* ((name (concat (car item)))
                   (next-prefix (if prefix (concat prefix "/" name) name)))
              (add-face-text-property 0 (length name)
                                      'consult-imenu-prefix 'append name)

              (consult-imenu--flatten-eglot next-prefix face (cdr item) types))))))
     list))

  (defun my-consult-imenu--compute ()
    "Compute imenu candidates."
    (consult--forbid-minibuffer)
    (let* ((imenu-use-markers t)
           ;; Generate imenu, see `imenu--make-index-alist'.
           (items (imenu--truncate-items
                   (save-excursion
                     (without-restriction
                       (funcall imenu-create-index-function)))))
           (config (cdr (seq-find (lambda (x) (derived-mode-p (car x))) consult-imenu-config))))
      ;; Fix toplevel items, e.g., emacs-lisp-mode toplevel items are functions
      (when-let* ((toplevel (plist-get config :toplevel)))
        (let ((tops (seq-remove (lambda (x) (listp (cdr x))) items))
              (rest (seq-filter (lambda (x) (listp (cdr x))) items)))
          (setq items (nconc rest (and tops (list (cons toplevel tops)))))))
      ;; Apply our flattening in order to ease searching the imenu.
      (let ((fn (if (and (boundp 'eglot--managed-mode) eglot--managed-mode) #'consult-imenu--flatten-eglot #'consult-imenu--flatten)))
        (funcall fn
                 nil nil items
                 (mapcar (pcase-lambda (`(,x ,y ,z)) (list y x z))
                         (plist-get config :types)))
        )
      ))
  (advice-add 'consult-imenu--compute :override #'my-consult-imenu--compute)
  )

(use-package consult-dir
  :after consult
  :bind (("C-x C-d" . consult-dir)
         :map vertico-map
         ("C-x C-d" . consult-dir)
         ("C-x C-j" . consult-dir-jump-file))
  :config
  (defun consult-dir--zlua-dirs ()
    "Return list of fasd dirs."
    (reverse
     (mapcar
      (lambda (str) (format "%s/" (car (last (split-string str " ")))))
      (split-string (shell-command-to-string "z -l | tail -n 50") "\n" t))))
  (defvar consult-dir--source-zlua
    `(:name     "z.lua dirs"
                :narrow   ?z
                :category file
                :face     consult-file
                :history  file-name-history
                :enabled  ,(lambda () (getenv "ZLUA_SCRIPT"))
                :items    ,#'consult-dir--zlua-dirs)
    "Fasd directory source for `consult-dir'.")
  ;; (add-to-list 'consult-dir-sources 'consult-dir--source-zlua t)
  (setq consult-dir-sources '(consult-dir--source-recentf consult-dir--source-zlua consult-dir--source-project))
  )

(use-package consult-git-log-grep
  :after consult
  :commands consult-git-log-grep
  :ensure (:host github :repo "ghosty141/consult-git-log-grep")
  :custom
  (consult-git-log-grep-open-function #'magit-show-commit))

(use-package consult-todo
  :ensure (:host github :repo "theFool32/consult-todo" :branch "dev")
  :commands (consult-todo consult-todo-dir consult-todo-all consult-todo-project)
  :config
  (setq consult-todo-use-rg t)
  )

(use-package orderless
  :after-call elpaca-after-init-hook
  :config
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        orderless-component-separator #'orderless-escapable-split-on-space
        completion-category-overrides '((file (flex styles basic partial-completion)))))

(use-package marginalia
  :hook (+my/first-input . marginalia-mode)
  :config
  (add-to-list 'marginalia-prompt-categories '("Open org files:" . project-file)))

(use-package vertico-posframe
  :hook (vertico-mode . vertico-posframe-mode)
  :init
  (setq vertico-posframe-parameters
        '((min-width . 80)
          (min-height . 15)
          (left-fringe . 8)
          (right-fringe . 8)))
  ;;  HACK: To fix https://github.com/tumashu/vertico-posframe/issues/12
  (add-hook 'minibuffer-exit-hook #'vertico-posframe-cleanup)
  )

;;;; Code Completion
(use-package corfu
  :ensure (corfu :includes (corfu-indexed corfu-quick corfu-popupinfo corfu-history) :files (:defaults "extensions/corfu-*.el"))
  ;; :hook (+my/first-input . global-corfu-mode)
  :custom
  (corfu-cycle t)                ;; Enable cycling for `corfu-next/previous'
  (corfu-auto t)                 ;; Enable auto completion
  (corfu-auto-prefix 1)
  ;; Fires between almost every keystroke at 0.01; 0.15 only runs the CAPF
  ;; chain once typing pauses.
  (corfu-auto-delay 0.15)
  (corfu-quit-no-match 'separator)        ;; Automatically quit if there is no match
  (corfu-on-exact-match 'quit)
  (corfu-preselect 'prompt) ;; Always preselect the prompt
  :init
  (global-corfu-mode)
  :bind
  (:map corfu-map
        ("TAB" . corfu-next)
        ([tab] . corfu-next)
        ("C-n" . corfu-next)
        ("C-j" . corfu-insert)
        ("S-SPC" . corfu-insert-separator)
        ("S-TAB" . corfu-previous)
        ("C-p" . corfu-previous)
        ([?\r] . newline)
        ("RET" . nil)
        ("<return>" . nil)
        ([backtab] . corfu-previous))
  :config
  (advice-add #'keyboard-quit :before #'corfu-quit)
  (require 'corfu-auto nil t) ; Corfu 2.8+ defines auto settings here.
  (add-to-list 'corfu-auto-commands 'end-of-visual-line)

  (add-hook 'evil-insert-state-exit-hook #'corfu-quit)


  ;; https://github.com/minad/corfu/issues/12#issuecomment-869037519
  (advice-add 'corfu--setup :after (lambda (&rest _) (evil-normalize-keymaps)))
  (advice-add 'corfu--teardown :after (lambda (&rest _) (evil-normalize-keymaps)))
  (evil-make-overriding-map corfu-map)

  (defun corfu-enable-always-in-minibuffer ()
    "Enable Corfu in the minibuffer if Vertico is not active."
    (unless (bound-and-true-p vertico--input)
      ;; (setq-local corfu-auto nil) Enable/disable auto completion
      (corfu-mode 1)))
  (add-hook 'minibuffer-setup-hook #'corfu-enable-always-in-minibuffer 1)

  (use-package corfu-quick
    :ensure nil
    :bind
    (:map corfu-map
          ("C-q" . corfu-quick-insert)))

  (use-package corfu-popupinfo
    :ensure nil
    :config
    (setq corfu-popupinfo-delay '(0.2 . 0.1))
    (set-face-attribute 'corfu-popupinfo nil :height 140)
    :hook (corfu-mode . corfu-popupinfo-mode))

  (use-package corfu-history
    :ensure nil
    :hook (corfu-mode . corfu-history-mode))

  (use-package corfu-echo
    :ensure nil
    :custom
    (corfu-echo-delay 0.3)
    :config
    (corfu-echo-mode 1))

  ;; allow evil-repeat
  ;; https://github.com/minad/corfu/pull/225
  (defun corfu--unread-this-command-keys ()
    (when (> (length (this-command-keys)) 0)
      (setq unread-command-events (nconc
                                   (listify-key-sequence (this-command-keys))
                                   unread-command-events))
      (clear-this-command-keys t)))

  (cl-defmethod corfu--insert :around (status)
    (if (or (eq this-command 'corfu-insert-exact)
            (not (eq status 'exact)))
        (cl-call-next-method)
      (corfu--unread-this-command-keys)
      (setq this-command 'corfu-insert-exact)))

  (defun corfu-insert-exact ()
    "Insert current candidate with the `exact' status.
Quit if no candidate is selected."
    (interactive)
    (if (>= corfu--index 0)
        (corfu--insert 'exact)
      (corfu-quit)))

  (mapc #'evil-declare-ignore-repeat
        '(corfu-next
          corfu-previous
          corfu-first
          corfu-last))

  (mapc #'evil-declare-change-repeat
        '(corfu-insert
          corfu-insert-exact
          corfu-complete))
  )

(use-package tempel
  :after corfu
  :after-call +my/first-input-hook-fun
  :ensure (:host github :repo "minad/tempel")
  :config
  (defun my/tempel-expand-or-next ()
    "Try tempel expand, if failed, try copilot expand."
    (interactive)
    (if tempel--active
        (tempel-next 1)
      (call-interactively #'tempel-expand)))
  (with-eval-after-load 'general
    (general-define-key
     :keymaps '(evil-insert-state-map)
     "C-k" 'my/tempel-expand-or-next)))

(use-package cape
  :after (corfu tempel)
  :bind (("C-x C-f" . cape-file)
         ("C-x C-l" . cape-line))
  :hook (((org-mode emacs-lisp-mode)
          . (lambda () (my/set-capf (seq-find #'functionp completion-at-point-functions))))
         (eglot-managed-mode . (lambda () (my/set-capf 'lsp-capf))))
  :init
  ;; Defined here, not in `:config': the mode hooks below run as soon as a
  ;; buffer opens, which can precede this package's (deferred) load.
  (defun my/convert-super-capf (arg-capf)
    (list
     #'cape-file
     (cape-capf-super arg-capf)
     #'tmux-capf
     ))

  (defun my/set-capf (capf)
    "Set up cape and tmux completion on top of CAPF."
    (when (functionp capf)
      (setq-local completion-at-point-functions (my/convert-super-capf capf))))

  :config
  ;; Search case-insensitively unless the typed prefix has an uppercase letter.
  (setq dabbrev-upcase-means-case-search t)

  ;; Without LOCAL, `add-hook' changes the default for every buffer.
  (add-hook 'completion-at-point-functions #'cape-dabbrev)
  (add-hook 'completion-at-point-functions #'cape-file)
  )

(use-package corfu-english-helper
  :after cape
  :bind (("C-x C-e" . eng-capf))
  :commands (corfu-english-helper-search)
  :defer t
  :ensure (:host github :repo "manateelazycat/corfu-english-helper")
  :config
  (fset 'eng-capf (cape-capf-interactive #'corfu-english-helper-search))
  )

(use-package tmux-capf
  :ensure (:host github :repo "theFool32/tmux-capf" :files ("*.el" "*.sh"))
  :bind (("C-x C-t" . tmux-capf))
  :after cape
  :commands tmux-capf)


;;; Utils
;;;; misc

(use-package recentf
  :ensure nil
  :hook (elpaca-after-init . recentf-mode)
  :custom
  ;; (recentf-auto-cleanup "05:00am")
  (recentf-max-saved-items 2000)
  (recentf-exclude `(,(expand-file-name elpaca-directory)
                     ,+self/org-base-dir
                     ,(expand-file-name "~\/.mail\/*")
                     ;; "^/\\(?:ssh\\|scp\\|su\\|sudo\\)?:"
                     ".cache"
                     ".cask"
                     ".elfeed"
                     "bookmarks"
                     "cache"
                     "ido.*"
                     "persp-confs"
                     "recentf"
                     "undo-tree-hist"
                     "COMMIT_EDITMSG\\'"))
  :config
  (defun recentd-track-opened-file ()
    "Insert the name of the directory just opened into the recent list."
    (and (derived-mode-p 'dired-mode) default-directory
         (recentf-add-file default-directory))
    ;; Must return nil because it is run from `write-file-functions'.
    nil)

  (defun recentd-track-closed-file ()
    "Update the recent list when a dired buffer is killed.
That is, remove a non kept dired from the recent list."
    (and (derived-mode-p 'dired-mode) default-directory
         (recentf-remove-if-non-kept default-directory)))

  (add-hook 'dired-after-readin-hook 'recentd-track-opened-file)
  (add-hook 'kill-buffer-hook 'recentd-track-closed-file)

  (defun recentf-keep-tramp-predicate (file)
    "Return non-nil if FILE should be kept in the recent list.
It handles the case of remote files as well."
    (cond
     ((file-remote-p file))
     ((file-readable-p file))))
  (custom-set-variables '(recentf-keep '(recentf-keep-tramp-predicate)))

  (defun do-recentf-cleanup ()
    "Clean up not existed files for recentf"
    (interactive)
    (let ((recentf-keep '(recentf-keep-default-predicate)))
      (recentf-cleanup)))
  )

(use-package sudo-edit
  :commands (sudo-edit))

(use-package gcmh
  :hook (elpaca-after-init . gcmh-mode)
  :init
  (setq gcmh-idle-delay 'auto
        gcmh-auto-idle-delay-factor 10
        gcmh-high-cons-threshold (* 64 1024 1024)))

(use-package restart-emacs
  :commands restart-emacs)

(defun +my/desktop-restart ()
  "Restart a regular Emacs, or restart the daemon and reopen its client."
  (interactive)
  (if (not (daemonp))
      (call-interactively #'restart-emacs)
    (let ((script (expand-file-name "bin/restart-emacs-daemon" user-emacs-directory))
          (default-directory (expand-file-name "~/")))
      (unless (file-executable-p script)
        (user-error "重启脚本不存在或不可执行：%s" script))
      ;; This launcher detaches the worker before the installer stops Emacs.
      (with-temp-buffer
        (let ((status (call-process script nil (list (current-buffer) t) nil)))
          (unless (and (integerp status) (zerop status))
            (user-error "无法启动重启任务：%s" (string-trim (buffer-string))))))
      (message "正在重启 daemon，完成后自动打开 client；日志：%s"
               (expand-file-name "var/desktop-restart.log" user-emacs-directory)))))

(use-package tramp
  :defer 60
  :ensure nil
  :config
  (setq remote-file-name-inhibit-locks t
        tramp-use-scp-direct-remote-copying t
        remote-file-name-inhibit-auto-save-visited t)

  (setq tramp-completion-use-auth-sources nil
        tramp-copy-size-limit (* 1024 1024)
        tramp-verbose 0
        tramp-chunksize 2000
        tramp-use-ssh-controlmaster-options nil)
  (setq remote-file-name-inhibit-cache nil
        vc-ignore-dir-regexp
        (format "%s\\|%s"
                vc-ignore-dir-regexp
                tramp-file-name-regexp))

  (connection-local-set-profile-variables
   'remote-direct-async-process
   '((tramp-direct-async-process . t)))

  (connection-local-set-profiles
   '(:application tramp :protocol "scp")
   'remote-direct-async-process)

  (setq magit-tramp-pipe-stty-settings 'pty)
  )

(use-package vundo
  :ensure (:host github :repo "casouri/vundo")
  :commands vundo
  :defer t
  :config
  (setf (alist-get 'selected-node vundo-glyph-alist) ?X
        (alist-get 'node vundo-glyph-alist) ?O))

(use-package super-save
  :ensure (:host github :repo "theFool32/super-save")
  :hook (window-setup . super-save-mode)
  :config
  ;; (add-to-list 'super-save-triggers 'switch-window)
  (add-to-list 'super-save-triggers 'switch-to-buffer)
  (add-to-list 'super-save-triggers 'eglot-rename)
  (add-to-list 'super-save-triggers 'consult-buffer)
  (setq super-save-exclude '(".gpg"))
  (setq super-save-idle-duration 0.4)
  (setq save-silently t)
  (setq super-save-auto-save-when-idle t)
  (add-to-list 'super-save-predicates (lambda () (not (and (featurep 'tempel) tempel--active))))
  (add-to-list 'super-save-predicates (lambda () (not (and (boundp 'corfu--frame) (frame-live-p corfu--frame) (frame-visible-p corfu--frame)))))
  (add-to-list 'super-save-predicates (lambda () (not (and (boundp 'rime--preedit-overlay) rime--preedit-overlay))))

  (defun +super-save-without-format (&optional idle-trigger)
    (let ((before-save-hook (remove 'format-all--buffer-from-hook before-save-hook)))
      (when (super-save-p)
        (save-buffer))))
  (advice-add 'super-save-command :override '+super-save-without-format))


(use-package ztree
  :commands ztree-diff)

(use-package winner
  :ensure nil
  :commands (winner-undo winner-redo)
  :hook (elpaca-after-init . winner-mode)
  :init (setq winner-boring-buffers '("*Completions*"
                                      "*Compile-Log*"
                                      "*inferior-lisp*"
                                      "*Fuzzy Completions*"
                                      "*Apropos*"
                                      "*Help*"
                                      "*cvs*"
                                      "*Buffer List*"
                                      "*Ibuffer*"
                                      "*esh command on file*")))

(use-package tab-bar
  :ensure nil
  :demand t
  :commands (tab-new tab-bar-rename-tab tab-bar-close-tab tab-bar-select-tab-by-name)
  :init
  ;; Keep tabs active in both normal and daemon startup, with no top tab strip.
  (setq tab-bar-show nil)
  :config
  (tab-bar-mode 1))

(use-package ace-window
  :commands ace-window
  :config
  (set-face-attribute 'aw-leading-char-face nil :height 400)
  )

(use-package imenu-list
  :commands (imenu-list imenu-list-smart-toggle))

;;; Tools
;;;; Dired
;; DiredPackage
(use-package dired
  ;; :after-call +my/first-input-hook-fun
  :commands (dired dirvish)
  :ensure nil
  :bind
  (:map dired-mode-map
        ("C-q" . evil-avy-goto-line))
  :custom
  ;; Always delete and copy recursively
  (dired-recursive-deletes 'always)
  (dired-recursive-copies 'always)
  ;; Quickly copy/move file in Dired
  (dired-dwim-target t)
  :config
  ;; Dirvish sets `dired-listing-switches'.
  (setq insert-directory-program "gls" dired-use-ls-dired t)
  ;; Reuse same dired buffer, to prevent numerous buffers while navigating in dired
  (put 'dired-find-alternate-file 'disabled nil)

  (with-eval-after-load 'general
    (general-define-key :states '(normal)
                        :keymaps 'dired-mode-map
                        "'" '+my/quick-look
                        "l" 'dired-find-alternate-file
                        "h" 'dired-up-directory)
    )
  )

;; Colourful dired
(use-package diredfl
  :hook (dired-mode . diredfl-mode))

;; Extra Dired functionality
(use-package dired-x
  :ensure nil
  :after dired
  :config
  (setq dired-omit-files
        (concat dired-omit-files
                "\\|^.DS_Store$\\|^.projectile$\\|^.git*\\|^.svn$\\|^.vscode$\\|\\.js\\.meta$\\|\\.meta$\\|\\.elc$\\|^.emacs.*"))
  )

(use-package dirvish  ;; `(' for details.
  :ensure (dirvish :type git :host github :repo "alexluigit/dirvish")
  :after dired
  :demand t

  :custom
  (dirvish-mode-line-format ; it's ok to place string inside
   '(:left (sort file-time " " file-size symlink) :right (omit yank index)))
  (dirvish-attributes '(nerd-icons file-size vc-state git-msg))
  (dirvish-subtree-state-style 'nerd)
  (dirvish-side-follow-buffer-file t)
  ;; (dirvish-enabled-features-on-remote '(extras vc))
  :config
  ;; Dired may load after the one-shot first-input hook has already run.
  (dirvish-override-dired-mode 1)
  ;; Keep Dirvish menus separate from Evil Collection's Dired prefix maps.
  (with-eval-after-load 'evil
    (evil-define-key 'normal dirvish-mode-map
      (kbd "C-c f") 'dirvish-fd
      "i" 'wdired-change-to-wdired-mode
      "q" 'dirvish-quit
      "." 'dired-omit-mode
      "c" 'dirvish-yank-menu
      "?" 'dirvish-dispatch
      "s" 'dirvish-narrow ;; use `revert-buffer' (gr) to restore
      (kbd "TAB") 'dirvish-subtree-toggle
      (kbd "M-m") 'dirvish-setup-menu
      (kbd "M-t") 'dirvish-layout-toggle
      "*" 'dirvish-mark-menu
      "f" 'dirvish-file-info-menu
      [remap dired-sort-toggle-or-edit] 'dirvish-quicksort
      [remap dired-do-redisplay] 'dirvish-ls-switches-menu
      [remap dired-summary] 'dirvish-dispatch
      [remap mode-line-other-buffer] 'dirvish-history-last))
  (setq dirvish-open-with-programs
        '((("doc" "docx" "odt" "ods" "xls" "rtf" "xlsx" "odp" "ppt" "pptx" "pdf") . ("open" "%f"))))
  (setq dired-listing-switches
        "-l --almost-all --human-readable --time-style=long-iso --group-directories-first --no-group")
  )

(use-package dirvish-extras
  :ensure nil
  :after dirvish
  )


(use-package casual
  :ensure (:host github :repo "kickingvegas/casual" :files ("lisp/*.el"))
  :defer t
  :init
  (autoload 'casual-dired-tmenu "casual-dired" nil t)
  (autoload 'casual-dired-sort-by-tmenu "casual-dired-sort-by" nil t)
  (with-eval-after-load 'general
    (general-define-key :states '(normal)
                        :keymaps 'dired-mode-map
                        "C-o" #'casual-dired-tmenu)))

;; SaveAllBuffers
;;;###autoload
(defun save-all-buffers ()
  "Instead of `save-buffer', save all opened buffers by calling `save-some-bffers' with ARG t."
  (interactive)
  (save-some-buffers t))
(with-eval-after-load 'general
  (general-def "C-x C-s" nil)
  (general-def "C-x C-s" 'save-all-buffers))
;; -SaveAllBuffers

;;;; Magit

(use-package transient
  :defer t)

;; MagitPac
(use-package magit
  :defer t
  :commands (magit magit-open-repo aborn/simple-git-commit-push)
  :if *git*
  :config
  (defvar +magit-open-windows-in-direction 'right
    "What direction to open new windows from the status buffer.
For example, diffs and log buffers. Accepts `left', `right', `up', and `down'.")
  (defun +magit-display-buffer-fn (buffer)
    "Same as `magit-display-buffer-traditional', except...
- If opened from a commit window, it will open below it.
- Magit process windows are always opened in small windows below the current.
- Everything else will reuse the same window."
    (let ((buffer-mode (buffer-local-value 'major-mode buffer)))
      (display-buffer
       buffer (cond
               ((and (eq buffer-mode 'magit-status-mode)
                     (get-buffer-window buffer))
                '(display-buffer-reuse-window))
               ;; Any magit buffers opened from a commit window should open below
               ;; it. Also open magit process windows below.
               ((or (bound-and-true-p git-commit-mode)
                    (eq buffer-mode 'magit-process-mode))
                (let ((size (if (eq buffer-mode 'magit-process-mode)
                                0.35
                              0.7)))
                  `(display-buffer-below-selected
                    . ((window-height . ,(truncate (* (window-height) size)))))))

               ;; Everything else should reuse the current window.
               ((or (not (derived-mode-p 'magit-mode))
                    (not (memq (with-current-buffer buffer major-mode)
                               '(magit-process-mode
                                 magit-revision-mode
                                 magit-diff-mode
                                 magit-stash-mode
                                 magit-status-mode))))
                '(display-buffer-same-window))

               ('(+magit--display-buffer-in-direction))))))

  (defun +magit--display-buffer-in-direction (buffer alist)
    "`display-buffer-alist' handler that opens BUFFER in a direction.
This differs from `display-buffer-in-direction' in one way: it will try to use a
window that already exists in that direction. It will split otherwise."
    (let ((direction (or (alist-get 'direction alist)
                         +magit-open-windows-in-direction))
          (origin-window (selected-window)))
      (if-let* ((window (window-in-direction direction)))
          (unless magit-display-buffer-noselect
            (select-window window))
        (if-let* ((window (and (not (one-window-p))
                               (window-in-direction
                                (pcase direction
                                  (`right 'left)
                                  (`left 'right)
                                  ((or `up `above) 'down)
                                  ((or `down `below) 'up))))))
            (unless magit-display-buffer-noselect
              (select-window window))
          (let ((window (split-window nil nil direction)))
            (when (and (not magit-display-buffer-noselect)
                       (memq direction '(right down below)))
              (select-window window))
            (display-buffer-record-window 'reuse window buffer)
            (set-window-buffer window buffer)
            (set-window-parameter window 'quit-restore (list 'window 'window origin-window buffer))
            (set-window-prev-buffers window nil))))
      (unless magit-display-buffer-noselect
        (switch-to-buffer buffer t t)
        (selected-window))))

;;;###autoload
  (defun +magit/quit (&optional kill-buffer)
    "Bury the current magit buffer.

If KILL-BUFFER, kill this buffer instead of burying it.
If the buried/killed magit buffer was the last magit buffer open for this repo,
kill all magit buffers for this repo."
    (interactive "P")
    (let ((topdir (magit-toplevel)))
      (funcall magit-bury-buffer-function kill-buffer)
      (or (cl-find-if (lambda (win)
                        (with-selected-window win
                          (and (derived-mode-p 'magit-mode)
                               (equal magit--default-directory topdir))))
                      (window-list))
          (+magit/quit-all))))

;;;###autoload
  (defun +magit/quit-all ()
    "Kill all magit buffers for the current repository."
    (interactive)
    (mapc #'+magit--kill-buffer (magit-mode-get-buffers)))

  (defun +magit--kill-buffer (buf)
    "TODO"
    (when (and (bufferp buf) (buffer-live-p buf))
      (let ((process (get-buffer-process buf)))
        (if (not (processp process))
            (kill-buffer buf)
          (with-current-buffer buf
            (if (process-live-p process)
                (run-with-timer 5 nil #'+magit--kill-buffer buf)
              (kill-process process)
              (kill-buffer buf)))))))
  (setq magit-display-buffer-function #'+magit-display-buffer-fn)
  (setq magit-diff-refine-hunk (quote all))

  (general-define-key :states '(normal)
                      :keymaps 'magit-mode-map
                      "q" #'+magit/quit
                      "Q" #'+magit/quit-all)


  (defun magit-open-repo ()
    "open remote repo URL"
    (interactive)
    (let ((url (magit-get "remote" "origin" "url")))
      (browse-url (if (string-match "^http" url)
                      url
                    (replace-regexp-in-string "\\(.*\\)@\\(.*\\):\\(.*\\)\\(\\.git?\\)"
                                              "https://\\2/\\3"
                                              url)))
      (message "opening repo %s" url)))

  (defun aborn/simple-git-commit-push ()
    "Simple commit current git project and push to its upstream."
    (interactive)
    (when (and buffer-file-name (buffer-modified-p))
      (save-buffer))
    (magit-stage-modified)
    (magit-diff-staged)
    (let ((msg (read-string "Commit Message: ")))
      (when (length= msg 0)
        (setq msg (format-time-string "commit by magit in emacs@%Y-%m-%d %H:%M:%S"
                                      (current-time))))
      (magit-call-git "commit" "-m" msg)
      (when (magit-get "remote" "origin" "url")
        (magit-push-current-to-upstream nil)
        (message "now do async push to %s" (magit-get "remote" "origin" "url"))))
    (magit-mode-bury-buffer))
  )
;; -MagitPac

(use-package magit-delta
  :if (executable-find "delta")
  :hook (magit-mode . magit-delta-mode))

;; Walk through git revisions of a file
(use-package git-timemachine
  :ensure (:host codeberg :repo "pidu/git-timemachine")
  :after magit
  :custom-face
  (git-timemachine-minibuffer-author-face ((t (:inherit success))))
  (git-timemachine-minibuffer-detail-face ((t (:inherit warning))))
  :bind (:map vc-prefix-map
              ("t" . git-timemachine))
  :hook (before-revert . (lambda ()
                           (when (bound-and-true-p git-timemachine-mode)
                             (user-error "Cannot revert the timemachine buffer"))))
  :config
  (with-eval-after-load 'evil
    (add-hook 'git-timemachine-mode-hook #'evil-normalize-keymaps)))

(use-package magit-gitflow
  :after magit
  :hook (magit-mode . turn-on-magit-gitflow)
  :bind (:map magit-status-mode-map
              ("%" . magit-gitflow-popup)))

(use-package smerge-mode
  :ensure nil
  :commands smerge-mode
  :hook ((find-file . (lambda ()
                        (save-excursion
                          (goto-char (point-min))
                          (when (re-search-forward "^<<<<<<< " nil t)
                            (smerge-mode 1)))))
         (smerge-mode . evil-normalize-keymaps))
  :config
  (local-leader-def
    :keymaps 'smerge-mode-map
    "n" '(smerge-next :wk "Next conflict")
    "p" '(smerge-prev :wk "Previous conflict")
    "RET" '(smerge-keep-current :wk "Accept current")
    "l" '(smerge-keep-lower :wk "Keep lower")
    "u" '(smerge-keep-upper :wk "Keep upper")
    "m" '(smerge-keep-mine :wk "Keep mine")
    "A" '(smerge-keep-all :wk "Keep all")))

(defvar my-commit-types
  '(("feat"     . "✨ 新增功能 (New feature)")
    ("fix"      . "🐛 修复缺陷 (Bug fix)")
    ("docs"     . "📝 文档更新 (Documentation)")
    ("style"    . "💄 代码格式 (不影响逻辑的变动，如空格、分号)")
    ("refactor" . "♻️  代码重构 (既非新增功能也非修复 bug)")
    ("perf"     . "⚡️ 性能优化 (Performance improvement)")
    ("test"     . "✅ 测试相关 (添加或修改测试用例)")
    ("build"    . "👷 构建系统或依赖变动 (如 npm, webpack, pip)")
    ("ci"       . "🔧 持续集成变动 (如 GitHub Actions, Travis)")
    ("chore"    . "🎫 杂项日常 (不影响源代码或测试的改动)")
    ("revert"   . "⏪ 代码回滚 (Revert a commit)")))

(defun my-conventional-commit-picker ()
  "交互式生成符合 Conventional Commits 规范的 Git 前缀。"
  (interactive)
  (let* (;; 1. 格式化候选菜单：将 "feat" 和 "说明" 拼接，方便搜索时看清描述
         (candidates (mapcar (lambda (item)
                               (cons (format "%-10s %s" (car item) (cdr item))
                                     (car item)))
                             my-commit-types))
         ;; 2. 让用户选择 Type
         (selected-type (cdr (assoc (completing-read "选择提交类型 (Type): " candidates nil t) candidates)))
         ;; 3. 让用户输入可选的 Scope
         (scope (read-string "输入作用域 (Scope) [可选，直接回车跳过]: "))
         ;; 4. 拼接最终前缀字符串
         (prefix (if (string-empty-p (string-trim scope))
                     (format "%s: " selected-type)
                   (format "%s(%s): " selected-type (string-trim scope)))))

    ;; 插入文本
    (insert prefix)

    ;; 兼容 Evil 模式，插入后自动进入 Insert 状态
    (when (fboundp 'evil-insert-state)
      (evil-insert-state))))

(use-package blamer
  :ensure (:host github :repo "artawower/blamer.el")
  :bind (("s-i" . blamer-show-posframe-commit-info))
  :commands (blamer-show-posframe-commit-info)
  :custom
  (blamer-idle-time 0.3)
  (blamer-min-offset 70)
  :custom-face
  (blamer-face ((t :foreground "#7a88cf"
                   :background unspecified
                   :height 140
                   :italic t))))
;;;; Checker
;; flymake
(use-package flymake
  :ensure nil
  ;; :hook ((prog-mode LaTeX-mode) . flymake-mode)
  :hook ((python-mode python-ts-mode LaTeX-mode) . flymake-mode)
  :config
  (setq flymake-no-changes-timeout nil)
  (setq flymake-show-diagnostics-at-end-of-line nil)
  ;; (setq-local flymake-diagnostic-functions nil)
  (setq flymake-fringe-indicator-position 'right-fringe)

  ;; (setq python-flymake-command '("ruff" "--quiet" "--stdin-filename=stdin" "-"))
  )

(use-package flymake-ruff
  :ensure t
  :hook ((python-mode python-ts-mode) . flymake-ruff-load))

(use-package flymake-popon
  :hook (flymake-mode . flymake-popon-mode))

(use-package jinx
  :ensure (:host github :repo "minad/jinx" :files (:defaults "jinx-mod.c" "emacs-module.h"))
  :bind (([remap ispell-word] . #'jinx-correct))
  :hook (LaTeX-mode . jinx-mode)
  :config
  (add-to-list 'jinx-exclude-regexps '(t "\\cc"))
  )

;;;; Ebib
(use-package ebib
  :after (evil-collection org)
  :commands ebib
  :ensure (ebib :includes (org-ebib) :host github :repo "theFool32/ebib"
                :branch "codex/firefox-paper-workflow")
  :hook (ebib-index-mode . hl-line-mode)
  :custom
  (ebib-file-associations '(("pdf" . "open")))
  (ebib-index-window-size 30)
  (ebib-citation-description-function 'ebib-create-org-title)
  (ebib-preload-bib-files (list (concat +self/ebib-base-dir "ref.bib")))
  (ebib-file-search-dirs (list (concat +self/ebib-base-dir "pdfs/")))
  (ebib-notes-directory (concat +self/ebib-base-dir "notes/"))
  (ebib-keywords (concat +self/ebib-base-dir "ebib-keywords.txt"))
  (ebib-keywords-field-keep-sorted t)
  (ebib-keywords-save-on-exit 'always)
  (ebib-filters-default-file (concat +self/ebib-base-dir "ebib-filters"))
  (ebib-timestamp-format "%Y-%m-%d,%T")
  (ebib-index-default-sort '("timestamp" . descend))
  (ebib-use-timestamp t "recording the time that entries are added")
  (ebib-extra-fields
   '((BibTeX "keywords" "abstract" "timestamp" "read"
             "file"  "url" "crossref" "annote" "doi")))
  (ebib-hidden-fields
   '("volume" "number" "series" "editor" "pages" "address" "month" "organization" "publisher" "crossref"))
  (ebib-index-columns '(("Title" 70 t)
                        ("Author/Editor" 33 t)
                        ("Year" 4 t)
                        ("timestamp" 19 t)
                        ("read" 1 t)
                        ("readtime" 19 t)))
  :bind
  (:map ebib-index-mode-map
        ("/" . ebib-jump-to-entry)
        ("?" . ebib-swiper)
        ;; ("?" . ebib-search)
        ("x" . ebib-delete-entry)
        ("s"   . ebib-save-all-databases)
        ("S"   . +my/search-ebib-notes)
        :map ebib-multiline-mode-map
        ("C-c C-c" . ebib-quit-multiline-buffer-and-save)
        ("C-c C-q" . ebib-cancel-multiline-buffer)
        ("C-c C-s" . ebib-save-from-multiline-buffer)
        :map bibtex-mode-map
        ("C-c C-i" . insert-to-bib))
  :init
  (defun ebib-swiper ()
    (interactive)
    (consult-line)
    (ebib--update-entry-buffer))

  (defun +my/search-ebib-notes ()
    (interactive)
    (consult-ripgrep (expand-file-name "notes/" +self/ebib-base-dir) ""))

  (defun insert-to-bib ()
    (interactive)
    (save-excursion
      (call-interactively 'ebib-jump-to-entry)
      (ebib--execute-when
       (entries
        (let ((key (ebib--get-key-at-point)))
          (with-temp-buffer
            (ebib--format-entry key ebib--cur-db nil nil '("author" "booktitle" "year" "title" "journal"))
            (kill-new (buffer-substring-no-properties (point-min) (point-max))))
          (message "Entry `%s' copied to kill ring.  Use `y' to yank (or `C-y' outside Ebib)." key)))
       (default
        (beep))))
    (yank))

  :config
  (require 'org-ebib)
  (local-leader-def
    :keymaps 'org-mode-map
    "lb" 'org-ebib-insert-link)
  )

(let ((setup (locate-user-emacs-file "var/ebib-bridge/emacs-init.el")))
  (when (file-readable-p setup) (load setup nil t)))

;;;; Rime
;; karabiner: shift for emacs-rime
;; #+begin_src json
;; {
;;     "description": "Shift for Emacs-Rime",
;;     "manipulators": [
;;         {
;;             "type": "basic",
;;             "from": {
;;                 "key_code": "left_shift",
;;                 "modifiers": {
;;                     "optional": [
;;                         "any"
;;                     ]
;;                 }
;;             },
;;             "to": [
;;                 {
;;                     "key_code": "left_shift",
;;                     "lazy": true
;;                 }
;;             ],
;;             "to_if_alone": [
;;                 {
;;                     "key_code": "backslash",
;;                     "modifiers": ["left_control"]
;;                 }
;;             ],
;;             "conditions": [
;;                 {
;;                 "type": "frontmost_application_if",
;;                 "bundle_identifiers": ["org\\.gnu\\.Emacs"]
;;                 }
;;             ]
;;         }
;;     ]
;; },
;; #+end_src

(use-package rime
  :after-call toggle-input-method
  :if +self/use-rime
  :init
  (setq rime-librime-root (or (getenv "LIBRIME_PATH") "~/.emacs.d/librime/dist/")
        rime-user-data-dir "~/.emacs.d/Rime/"
        default-input-method "rime")

  :custom
  (rime-show-candidate 'posframe)
  (rime-posframe-properties (list :font "sarasa ui sc"
                                  :internal-border-width 2))
  :config
  (unless rime-emacs-module-header-root
    (setq rime-emacs-module-header-root "/Applications/Emacs.app/Contents/Resources/include/"))

  (define-key rime-mode-map (kbd "M-j") 'rime-force-enable)
  (define-key rime-mode-map (kbd "M-k") 'rime-inline-ascii)

  (setq rime-disable-predicates '(rime-predicate-evil-mode-p
                                  ;; `prog-in-code-p' already excludes
                                  ;; strings and comments.
                                  (lambda ()
                                    (and (rime-predicate-prog-in-code-p)
                                         ;; `syntax-ppss' cannot tell markup
                                         ;; from code in web-mode; only keep
                                         ;; ascii in its script/style parts.
                                         (not (and (derived-mode-p 'web-mode)
                                                   (equal (web-mode-language-at-pos)
                                                          web-mode-content-type)))))
                                  ;; Space-separated mixed text: English
                                  ;; after a Chinese char plus space, and
                                  ;; Chinese again after an English word's
                                  ;; space.  A bare space flips the language.
                                  rime-predicate-auto-english-p))
  )

;;;; Shell
(use-package ghostel
  :ensure (:host github :repo "dakra/ghostel")
  :commands (ghostel ghostel-project)
  :bind
  (("C-0" . #'ghostel-project))
  :custom
  (ghostel-enable-title-tracking nil)
  ;; Shrinking fallback glyphs to fit a cell makes CJK tiny and squished.
  (ghostel-glyph-scale-floor 1.0)
  ;; Keep the native module out of the package tree: an update rebuilds the
  ;; build directory and deletes the module under a running Emacs.
  (ghostel-module-directory (expand-file-name "var/ghostel/" user-emacs-directory))
  ;; Emacs has been crashing inside GC's interval marking while Claude's TUI
  ;; streamed output through the process filter.  Keep every redraw on the
  ;; coalescing timer instead of doing it inside the filter, and halve the
  ;; scrollback each terminal materializes (fewer property intervals to mark).
  (ghostel-immediate-redraw-interval 0.0)
  (ghostel-max-scrollback (* 2 1024 1024))
  :config
  (setq-default ghostel-glyph-scale-floor 1.0)
  ;; `corfu--on' skips read-only buffers and the major-mode switch happens
  ;; while these are read-only, while line mode (the only mode with real
  ;; buffer text) is not a minor mode and has no hook.  Follow the input
  ;; mode instead.
  (advice-add 'ghostel-line-mode :after
              (lambda (&rest _)
                ;; Auto-popup on typed text: line mode's self-insert is not
                ;; in `corfu-auto-commands'.
                (setq-local corfu-auto t)
                (add-to-list (make-local-variable 'corfu-auto-commands)
                             'ghostel-line-mode-self-insert)
                (corfu-mode 1)))
  (dolist (fn '(ghostel-semi-char-mode ghostel-char-mode ghostel-copy-mode))
    (advice-add fn :after (lambda (&rest _) (corfu-mode -1)))))

(defun +my/ghostel-force-line-mode ()
  "Enter ghostel line mode at once, bypassing the alt-screen gate."
  (interactive)
  (ghostel-line-mode t))

(use-package evil-ghostel
  ;; The extension shares Ghostel's repository, but has its own build files.
  :ensure (:host github :repo "dakra/ghostel"
                 :files ("extensions/evil-ghostel/evil-ghostel.el"))
  :after (ghostel evil)
  :demand t
  :hook (ghostel-mode . evil-ghostel-mode)
  :bind (:map evil-ghostel-mode-map
              ;; Alt-screen TUIs never pass the gate; go straight to editing.
              ("C-c l" . +my/ghostel-force-line-mode)
              ;; Compose the Claude prompt in a real Emacs buffer.
              ("C-c C-e" . +my/claude-compose)))

(use-package popterm
  :commands (+popterm-toggle-dwim +popterm-register-shortcut)
  :bind (("C-9" . +popterm-toggle-dwim)
         ("C-c t r" . +popterm-register-shortcut)
         ([f9]    . popterm-window-toggle)
         :map popterm-term-map
         ("C-g" . popterm-return))
  :custom
  (popterm-backend        'ghostel)     ; or 'ghostel, 'eat, 'shell, 'eshell
  (popterm-display-method 'posframe)  ; or 'window, 'fullscreen
  (popterm-scope          'project)   ; or 'frame, 'dedicated, nil
  (popterm-auto-cd        nil)
  (popterm-posframe-width-ratio 0.93)
  (popterm-posframe-height-ratio 0.85)
  :config
  (popterm-global-mode 1)
  (defcustom +popterm-shortcuts nil
    "Alist of popterm shortcuts.
Each entry is (NAME . DEFAULT-DIRECTORY) where NAME is the
instance name and DEFAULT-DIRECTORY is the directory to cd into."
    :type '(alist :key-type string :value-type directory)
    :group 'popterm)

  (defun +popterm--build-candidates ()
    "Build completing-read candidates.
Returns alist of (DISPLAY . (:name NAME :dir DIR-OR-NIL :open BOOL)).
Combines open popterm buffers and registered shortcuts.
Open buffers that are also shortcuts show their registered directory."
    (let ((open-bufs (let ((popterm-scope nil)) (popterm--buffer-list)))
          (open-names '())
          result)
      ;; Collect open buffers
      (dolist (buf open-bufs)
        (let* ((inst (buffer-local-value 'popterm--buffer-instance-name buf))
               (key (or inst (buffer-name buf)))
               (shortcut (assoc key +popterm-shortcuts))
               (dir (cdr shortcut))
               (display (if shortcut
                            (format "%s (open) → %s" key dir)
                          (format "%s (open)" key))))
          (push key open-names)
          (push (cons display (list :name key :dir dir :open t)) result)))
      ;; Add shortcuts not yet open
      (dolist (sc +popterm-shortcuts)
        (unless (member (car sc) open-names)
          (let ((display (format "%s → %s" (car sc) (cdr sc))))
            (push (cons display (list :name (car sc) :dir (cdr sc) :open nil)) result))))
      (nreverse result)))

  (defun +popterm--send-cd-to-dir (term-buf dir)
    "Send cd command to TERM-BUF to change to DIR."
    (let ((expanded (expand-file-name dir)))
      (when (file-directory-p expanded)
        (with-temp-buffer
          (setq default-directory expanded)
          (popterm--send-cd term-buf (current-buffer))))))

  (defun +popterm--pick-via-completion ()
    "Prompt user via `completing-read' and show the chosen popterm.
Candidates include open popterm buffers (all scopes) and registered
shortcuts; user can also type a new name."
    (let* ((entries (+popterm--build-candidates))
           (candidates (mapcar #'car entries))
           (selection (completing-read "Popterm: " candidates nil nil))
           (entry (cdr (assoc selection entries))))
      (if entry
          ;; Known entry (open buffer or registered shortcut)
          (let* ((inst-name (plist-get entry :name))
                 (dir (plist-get entry :dir))
                 (buf (popterm--get-or-create inst-name))
                 (popterm-auto-cd nil))
            (popterm--show buf)
            (when dir
              (+popterm--send-cd-to-dir buf dir)))
        ;; New name typed by user
        (let* ((new-name (string-trim selection))
               (new-name (if (string-empty-p new-name) "default" new-name))
               (buf (popterm--get-or-create new-name))
               (popterm-posframe-width-ratio 0.95)
               (popterm-posframe-height-ratio 0.85)
               (popterm-auto-cd nil))
          (popterm--show buf)
          (setq-local switch-to-buffer-obey-display-actions t)
          (+popterm--send-cd-to-dir buf "~")))))

;;;###autoload
  (defun +popterm-toggle-dwim (&optional arg)
    "Intelligent popterm toggle with DWIM behavior.

Behavior:
  - Called from within a popterm buffer: close it (`popterm-return').
  - With prefix ARG (C-u): always prompt via `completing-read'.
  - Otherwise: if any popterm buffer exists in current scope, show the
    most recently accessed one; if none exists, prompt via
    `completing-read'.

The completion list contains open popterm buffers (all scopes) plus
registered shortcuts from `+popterm-shortcuts', and accepts a new name.
Respects `popterm-display-method' for all operations."
    (interactive "P")
    (cond
     ;; Called from within a popterm buffer → close it
     ((popterm--buffer-p (current-buffer))
      (popterm-return))
     ;; C-u prefix → force completing-read
     (arg
      (+popterm--pick-via-completion))
     ;; No prefix → use most recently accessed popterm if any exists
     (t
      (let ((recent (car (let ((popterm-scope nil))
                           (popterm--buffer-list)))))
        (cond
         ;; Most recent popterm exists → show it
         (recent
          (popterm--show recent))
         ;; No open popterm and no registered shortcuts → open default
         ((null +popterm-shortcuts)
          (let ((buf (popterm--get-or-create "default"))
                (popterm-auto-cd nil))
            (popterm--show buf)
            (+popterm--send-cd-to-dir buf "~")))
         ;; Otherwise → prompt
         (t
          (+popterm--pick-via-completion)))))))

;;;###autoload
  (defun +popterm-register-shortcut (&optional name dir)
    "Register a popterm shortcut mapping NAME to DIR.
When called interactively without arguments, prompt for both.
Persists the registration via `customize-save-variable'."
    (interactive)
    (let ((name (or name (read-string "Shortcut name: ")))
          (dir (or dir (read-directory-name "Default directory: " "~/"))))
      (when (or (null name) (string-empty-p name))
        (user-error "Name cannot be empty"))
      (setq dir (expand-file-name dir))
      (unless (file-directory-p dir)
        (user-error "Directory does not exist: %s" dir))
      ;; Update the alist: replace existing or add new
      (let ((existing (assoc name +popterm-shortcuts)))
        (if existing
            (setcdr existing dir)
          (push (cons name dir) +popterm-shortcuts)))
      (customize-save-variable '+popterm-shortcuts +popterm-shortcuts)
      (message "Registered popterm shortcut: %s → %s" name dir)))

  ;; ── Auto-hide when switching to a non-popterm buffer ──────────────────────────

  (defvar +popterm--auto-hide-inhibit nil
    "Re-entry guard for `+popterm--auto-hide-on-buffer-change'.")

  (defun +popterm--other-buffer-displayed-p ()
    "Return non-nil when selected window shows a non-popterm buffer
on the parent frame while popterm is visible."
    (and (popterm--visible-p)
         (not (active-minibuffer-window))
         (not (frame-parameter (selected-frame) 'parent-frame))
         (not (eq (selected-frame) (bound-and-true-p popterm--frame)))
         (let ((buf (window-buffer (selected-window))))
           (and (buffer-live-p buf)
                (not (popterm--buffer-p buf))
                (not (minibufferp buf))))))

  (defun +popterm--auto-hide-on-buffer-change (&rest _)
    "Hide popterm when user switches to a non-popterm buffer."
    (unless +popterm--auto-hide-inhibit
      (let ((+popterm--auto-hide-inhibit t))
        (when (+popterm--other-buffer-displayed-p)
          (popterm--hide)))))

;;;###autoload
  (define-minor-mode +popterm-auto-hide-mode
    "Globally hide popterm posframe whenever a non-popterm buffer is
displayed on the parent frame.  Opposite of popterm's built-in
focus-guard which reclaims focus back to the posframe."
    :global t
    :group 'popterm
    (if +popterm-auto-hide-mode
        (progn
          (add-hook 'window-buffer-change-functions
                    #'+popterm--auto-hide-on-buffer-change)
          (add-hook 'window-selection-change-functions
                    #'+popterm--auto-hide-on-buffer-change))
      (remove-hook 'window-buffer-change-functions
                   #'+popterm--auto-hide-on-buffer-change)
      (remove-hook 'window-selection-change-functions
                   #'+popterm--auto-hide-on-buffer-change)))
  (+popterm-auto-hide-mode 1)

  )


;;;; Mail
(defvar mu-path (format "%s%s" (getenv "MU_PATH") "/share/emacs/site-lisp/mu/mu4e"))
(use-package mu4e
  :ensure nil
  :load-path mu-path
  :if (executable-find "mu")
  :commands mu4e
  :hook ((mu4e-headers-mode . hl-line-mode)
         (mu4e-compose-mode . (lambda () (electric-indent-local-mode -1) (setq-local evil-auto-indent nil))))
  :init
  (provide 'html2text)
  :config
  (setenv "XAPIAN_CJK_NGRAM" "true")

  (setq
   mu4e-change-filenames-when-moving t
   mu4e-hide-index-messages t
   mu4e-context-policy 'pick-first
   mu4e-compose-context-policy nil
   mail-user-agent 'mu4e-user-agent
   send-mail-function 'smtpmail-send-it
   message-send-mail-function 'smtpmail-send-it
   smtpmail-smtp-service 587
   smtpmail-stream-type  'starttls
   ;; mu4e-get-mail-command "offlineimap"
   mu4e-get-mail-command "true"
   mu4e-update-interval nil
   ;; 回复邮件插入邮件引用信息
   message-citation-line-function 'message-insert-formatted-citation-line
   message-citation-line-format "On %a, %b %d %Y, %f wrote:\n"
   mu4e-view-show-images t
   mu4e-view-image-max-width 800
   mu4e-compose-signature-auto-include t
   mu4e-compose-dont-reply-to-self t
   mu4e-use-fancy-chars nil
   mu4e-headers-include-related t
   mu4e-headers-skip-duplicates t
   mu4e-completing-read-function 'completing-read
   message-kill-buffer-on-exit t
   mu4e-confirm-quit nil
   mu4e-compose-format-flowed t
   mu4e-view-show-addresses t

   ;; 根据 from 邮件头使用正确的账户上下文发送 Email.
   message-sendmail-envelope-from 'header

   mu4e-maildir "~/.mail"

   mu4e-headers-thread-single-orphan-prefix '("─>" . "─▶")
   mu4e-headers-thread-orphan-prefix        '("┬>" . "┬▶ ")
   mu4e-headers-thread-connection-prefix    '("│ " . "│ ")
   mu4e-headers-thread-first-child-prefix   '("├>" . "├▶")
   mu4e-headers-thread-child-prefix         '("├>" . "├▶")
   mu4e-headers-thread-last-child-prefix    '("└>" . "╰▶")
   )

  (setq mu4e-bookmarks
        '( ("flag:unread AND NOT flag:trashed and not (m:/Gmail/Trash OR m:/Gmail/[Gmail]/Trash OR m:/Outlook/Deleted OR m:/QQ/Deleted Messages OR m:/XMU/Trash)"      "Unread messages"   ?u)
           ("m:/Gmail/Inbox or m:/Outlook/Inbox or m:/XMU/Inbox" "Inbox" ?i)
           ("date:today..now"  "Today's messages"   ?t)
           ("date:7d..now"  "Last 7 days"           ?w)
           ("mime:image/*"  "Messages with images"  ?p)
           ("NOT (m:/Gmail/Trash OR m:/Gmail/[Gmail]/Trash OR m:/Outlook/Deleted OR m:/QQ/Deleted Messages OR m:/XMU/Trash)"  "All"  ?a)))

  (setq mu4e-headers-fields
        '((:human-date . 12)
          (:flags . 4)
          (:maildir . 25)
          (:from . 22)
          (:subject)))


  ;; 该函数基于当前所在的 maildir 来判定所账户上下文。
  (defun mu4e-message-maildir-matches (msg rx)
    (when rx
      (if (listp rx)
          ;; If rx is a list, try each one for a match
          (or (mu4e-message-maildir-matches msg (car rx))
              (mu4e-message-maildir-matches msg (cdr rx)))
        ;; Not a list, check rx
        (string-match rx (mu4e-message-field msg :maildir)))))

  ;; 中文搜索
  (defun mu4e-goodies~break-cjk-word (word)
    "Break CJK word into list of bi-grams like: 我爱你 -> 我爱 爱你"
    (if (or (<= (length word) 2)
            (equal (length word) (string-bytes word))) ; only ascii chars
        word
      (let ((pos nil)
            (char-list nil)
            (br-word nil))
        (if (setq pos (string-match ":" word))     ; like: "s:abc"
            (concat (substring word 0 (+ 1 pos))
                    (mu4e-goodies~break-cjk-word (substring word (+ 1 pos))))
          (if (memq 'ascii (find-charset-string word)) ; ascii mixed with others like: abc你好
              word
            (progn
              (setq char-list (split-string word "" t))
              (while (cdr char-list)
                (setq br-word (concat br-word (concat (car char-list) (cadr char-list)) " "))
                (setq char-list (cdr char-list)))
              br-word))))))
  (defun mu4e-goodies~break-cjk-query (expr)
    "Break CJK strings into bi-grams in query."
    (let ((word-list (split-string expr " " t))
          (new ""))
      (dolist (word word-list new)
        (setq new (concat new (mu4e-goodies~break-cjk-word word) " ")))))
  (setq mu4e-query-rewrite-function 'mu4e-goodies~break-cjk-query)

  (defun open-mail-in-browser (&optional mail)
    (interactive)
    (let ((mails '(("Gmail". "https://www.gmail.com")
                   ("Outlook" . "https://www.outlook.com")
                   ("XMU" . "https://stu.xmu.edu.cn"))))
      (browse-url
       (cdr (assoc (completing-read "Mail:" (mapcar 'car mails)) mails)))))
  (general-define-key :states '(normal)
                      :keymaps 'mu4e-main-mode-map
                      "o" #'open-mail-in-browser)
  )



(use-package smtpmail
  :ensure nil
  :commands (smtpmail-send-it)
  :config
  (defun fetch-access-token ()
    (with-temp-buffer
      (call-process "mutt_oauth2.py" nil t nil (expand-file-name "~/.mstoken"))
	  (buffer-string)))

   ;;; Add new authentication method for xoauth2
  (cl-defmethod smtpmail-try-auth-method
    (process (_mech (eql xoauth2)) user password)
    (let* ((access-token (fetch-access-token)))
      (smtpmail-command-or-throw
       process
       (concat "AUTH XOAUTH2 "
               (base64-encode-string
                (concat "user=" user "\1auth=Bearer " access-token "\1\1") t)))))

  (add-to-list 'smtpmail-auth-supported 'xoauth2)
  )

;;;; PDF-Tools
(use-package pdf-tools
  :init
  ;; Register PDF modes now; build and enable pdf-tools on the first PDF.
  (pdf-loader-install)
  :config
  ;; (pdf-tools-install)
  (setq-default pdf-view-display-size 'fit-page)
  (setq pdf-annot-activate-created-annotations t) ; automatically annotate highlights
  (setq pdf-view-resize-factor 1.1) ; more fine-grained zooming
  )


;;;; GPT
(use-package gptel
  :ensure t
  :commands (gptel gptel-send)
  :custom
  ;; Chat buffers are Markdown: render them with the tree-sitter mode, so
  ;; `markdown-ts-appear-mode' applies as in any `.md' file.
  (gptel-default-mode 'markdown-ts-mode)
  :config
  (add-to-list 'gptel-prompt-prefix-alist '(markdown-ts-mode . "### ")))

;;;; Claude Code
;; Full Claude Code TUI in a ghostel buffer, with an MCP bridge so Claude
;; can read the current file, region, and diagnostics, and review edits in
;; ediff.
(use-package claude-code-ide
  :ensure (:host github :repo "manzaltu/claude-code-ide.el")
  :commands (claude-code-ide claude-code-ide-menu claude-code-ide-resume
             claude-code-ide-continue claude-code-ide-send-prompt
             claude-code-ide-clear-selection claude-code-ide-switch-to-buffer)
  :custom
  (claude-code-ide-terminal-backend 'ghostel)
  ;; Regular windows: they can be split, and two sessions can sit side by
  ;; side with their own prompt under each.
  (claude-code-ide-use-side-window nil)
  ;; Inline renderer: the whole transcript stays in the buffer, so evil
  ;; motions and search reach past the current screen.  The fullscreen
  ;; renderer only works around vterm/eat flicker; under ghostel the
  ;; jitter came from uneven row heights (see `+my/claude-terminal-setup').
  (claude-code-ide-no-flicker nil)
  ;; ESC stays with evil so insert state can be left as usual.  Interrupt
  ;; is `C-c C-c' (ghostel's direct SIGINT), Claude's own ESC equivalent.
  (claude-code-ide-ghostel-evil-escape 'evil)
  :bind (("C-c C-'" . claude-code-ide-menu))
  :config
  (claude-code-ide-emacs-tools-setup))

(defun +my/claude-terminal-p ()
  "Return non-nil in a Claude Code terminal buffer."
  (string-prefix-p "*claude-code[" (buffer-name)))

;; Rows only stay put when every glyph has the same height.  With the
;; Latin and CJK fonts mixed, `✻'/`⏺'/CJK rows are taller than `✽'/`·'
;; rows, so the spinner alone resizes its row each frame and ghostel
;; re-anchors the whole screen up and down.  One font covering both keeps
;; every row equal; whatever it lacks may shrink into the cell.
(defun +my/claude-terminal-setup ()
  "Set up a Claude terminal: one font, and follow output unless reading."
  (when (+my/claude-terminal-p)
    (face-remap-add-relative 'default :family "Sarasa Term SC")
    (setq-local ghostel-glyph-scale-floor 0.0)
    (add-hook 'post-command-hook #'+my/claude-terminal--track-reading nil t)))

(add-hook 'ghostel-mode-hook #'+my/claude-terminal-setup)

;; Typing goes to the prompt buffer; the terminal is for reading, so open
;; it in normal state instead of ghostel's usual insert state.  The
;; prompt is the other way round.
(with-eval-after-load 'evil
  (add-to-list 'evil-buffer-regexps '("\\`\\*claude-code\\[" . normal))
  (add-to-list 'evil-buffer-regexps '("\\`\\*claude-prompt\\[" . insert)))

;; In normal state evil-ghostel stops the window from following output
;; as soon as point is off the live cursor, which is at once since point
;; does not move with the output there.  Follow unless the user is
;; actually reading above the live output.  Ghostel only re-anchors
;; windows that are still at the bottom, so returning to the output
;; scrolls back explicitly.
(defvar-local +my/claude-terminal--reading nil
  "Non-nil while the user reads the scrollback of a Claude terminal.")

(defun +my/claude-terminal-follow ()
  "Scroll this Claude terminal back to its live output and keep following."
  (setq +my/claude-terminal--reading nil)
  (dolist (window (get-buffer-window-list (current-buffer) nil t))
    (ghostel--anchor-window window t)))

(defun +my/claude-terminal--track-reading ()
  "Read while point is above the live cursor's row; follow otherwise."
  (when-let* (((not (eq this-command 'mwheel-scroll)))
              (cursor (bound-and-true-p ghostel--cursor-char-pos))
              (row (save-excursion
                     (goto-char (min cursor (point-max)))
                     (line-beginning-position))))
    (cond ((< (point) row)
           (setq +my/claude-terminal--reading t))
          (+my/claude-terminal--reading
           (+my/claude-terminal-follow)))))

(defun +my/claude-terminal--after-wheel (event &rest _)
  "Read while EVENT's wheeling leaves a Claude terminal off the bottom."
  (let ((window (posn-window (event-start event))))
    (when (window-live-p window)
      (with-current-buffer (window-buffer window)
        (when (+my/claude-terminal-p)
          (if (ghostel--window-anchored-p window)
              (when +my/claude-terminal--reading
                (+my/claude-terminal-follow))
            (setq +my/claude-terminal--reading t)))))))

(advice-add 'mwheel-scroll :after #'+my/claude-terminal--after-wheel)

(defun +my/claude-terminal--anchor-inhibit (orig window force)
  "Let a Claude terminal follow its output unless the user is reading.
ORIG is evil-ghostel's veto, called with WINDOW and FORCE elsewhere."
  (if (+my/claude-terminal-p)
      (and (not force) +my/claude-terminal--reading)
    (funcall orig window force)))

(advice-add 'evil-ghostel--anchor-inhibit :around
            #'+my/claude-terminal--anchor-inhibit)

(defun +my/claude-terminal--anchored-p (orig window &optional body-pixel-height)
  "Count a Claude terminal window showing its tail as anchored.
ORIG is `ghostel--window-anchored-p', which estimates the window's
capacity with `default-line-height'.  The terminal's remapped font
draws shorter rows, so the last lines fit while that estimate says
they do not: the window is declared off the bottom, never re-anchors,
and following stalls.  A window whose `window-end' reaches
`point-max' shows the live output by definition."
  (or (funcall orig window body-pixel-height)
      (with-current-buffer (window-buffer window)
        (and (+my/claude-terminal-p)
             (eql (window-end window t) (point-max))))))

(advice-add 'ghostel--window-anchored-p :around
            #'+my/claude-terminal--anchored-p)

(defun +my/claude--screen-tail (&optional chars)
  "Return the last CHARS (default 8000) characters of this terminal.
The inline renderer keeps the whole transcript, so only the tail
reflects what is on screen now."
  (let ((text (or (and (bound-and-true-p ghostel--term)
                       (ghostel--copy-all-text ghostel--term))
                  "")))
    (substring text (max 0 (- (length text) (or chars 8000))))))

;;;; Claude profiles and prompts
(defun +my/claude-profiles ()
  "Return alist of (LABEL . SETTINGS-FILE) for Claude provider profiles.

Profiles are `settings-*.json' files next to `~/.claude/settings.json',
the same files the CLI's `--settings' takes.  The active file comes
last."
  (require 'json)
  (mapcar
   (lambda (path)
     (let* ((name (file-name-nondirectory path))
            (label (if (string= name "settings.json")
                       "active"
                     (replace-regexp-in-string
                      "\\`settings-\\(.*\\)\\.json\\'" "\\1" name)))
            (env (ignore-errors
                   (let ((json-object-type 'alist))
                     (alist-get 'env (json-read-file path)))))
            (host (and env (alist-get 'ANTHROPIC_BASE_URL env)))
            (model (and env (alist-get 'ANTHROPIC_MODEL env))))
       (cons (format "%-24s %s  %s" label (or host "official") (or model ""))
             path)))
   (append (sort (directory-files "~/.claude" t "\\`settings-.*\\.json\\'") #'string<)
           (list (expand-file-name "~/.claude/settings.json")))))

(defvar +my/claude-profile-history nil
  "Profiles picked by `+my/claude-ide'; the last one is the default.")

(defun +my/claude-ide (&optional resume)
  "Start Claude Code for a chosen provider profile.

The profile goes to the CLI as `--settings', overriding
`~/.claude/settings.json'.  With prefix RESUME, resume a session."
  (interactive "P")
  (require 'claude-code-ide)
  (let* ((profiles (+my/claude-profiles))
         (settings (cdr (assoc (completing-read "Claude profile: "
                                                (mapcar #'car profiles)
                                                nil t nil
                                                '+my/claude-profile-history
                                                (car +my/claude-profile-history))
                               profiles)))
         (process-environment (+my/claude--environment))
         (claude-code-ide-cli-extra-flags
          (concat (or claude-code-ide-cli-extra-flags "") " --settings "
                  (shell-quote-argument settings))))
    ;; On resume the CLI shows its own session picker; don't steal focus
    ;; from it.  The flag clears when a prompt window is opened.
    (setq +my/claude-compose--skip resume)
    (if resume (claude-code-ide-resume) (claude-code-ide))))

(defun +my/claude-ide-resume ()
  "Resume a Claude Code session for a chosen provider profile."
  (interactive)
  (+my/claude-ide t))

;;;; Claude sessions survive Emacs
;; The CLI runs inside tmux, so closing Emacs (or the daemon restarting)
;; only detaches the ghostel client and the agent keeps working.  Killing
;; the buffer is the one deliberate way to end a session, and it kills the
;; tmux session with it.  `+my/claude-keep-tmux-sessions' protects the
;; sessions that a restart tears down on purpose.
(defvar +my/claude-keep-tmux-sessions nil
  "Non-nil while buffer kills must leave their tmux sessions running.")

(defvar +my/claude--tmux-name nil
  "Tmux session name being started by `claude-code-ide--create-terminal-session'.")

(defvar-local +my/claude--tmux-session nil
  "Tmux session this terminal buffer drives, when it has one.")

(defun +my/claude--tmux-session-name (session-id)
  "Return a tmux-safe session name for SESSION-ID."
  (concat "claude-ide-" (replace-regexp-in-string "[^A-Za-z0-9_-]" "-" session-id)))

(defun +my/claude--tmux-kill-session ()
  "Kill this buffer's tmux session when the buffer is closed by hand.

A live client process means someone closed the buffer.  A dead one means
the session outlived it: either Emacs is exiting (the client was killed,
or the restart script closed the buffer) or the agent itself exited, and
in both cases the session is left alone."
  (when (and +my/claude--tmux-session
             (not +my/claude-keep-tmux-sessions)
             (process-live-p (get-buffer-process (current-buffer))))
    (ignore-errors
      (call-process "tmux" nil nil nil "kill-session" "-t" +my/claude--tmux-session))))

(defun +my/claude--tmux-exec (orig buffer program &rest args)
  "Run the Claude PROGRAM of BUFFER in a tmux session through ghostel.
ORIG is `ghostel-exec'.  The tmux server owns the process, so the PTY
Emacs holds is only a client and closing Emacs detaches instead of
killing the agent.  The environment travels with the command: the
server keeps its own environment from whenever it started."
  (if (not +my/claude--tmux-name)
      (apply orig buffer program args)
    (let ((variables (seq-filter
                      (lambda (entry)
                        (string-match-p
                         "\\`\\(CLAUDE_CODE_SSE_PORT\\|CLAUDE_CODE_NO_FLICKER\\|TERM_PROGRAM\\|FORCE_CODE_TERMINAL\\)="
                         entry))
                      process-environment)))
      ;; Detach, configure, then attach: the status bar is noise (Emacs
      ;; draws the mode line) and setting it after attaching races the
      ;; session's creation.
      (let* ((tmux (shell-quote-argument (or (executable-find "tmux") "tmux")))
             (name (shell-quote-argument +my/claude--tmux-name))
             (command (mapconcat #'shell-quote-argument (cons program (car args)) " "))
             (script (concat tmux " new-session -d -s " name " -- /usr/bin/env "
                             (mapconcat #'shell-quote-argument variables " ") " "
                             command " ; " tmux " set-option -t " name " status off ; "
                             "exec " tmux " attach -t " name)))
        (apply orig buffer "/bin/sh" (list "-c" script) (cdr args))))))

(advice-add 'ghostel-exec :around #'+my/claude--tmux-exec)

(defun +my/claude--tmux-start (orig buffer-name working-dir port continue resume session-id)
  "Give the terminal ORIG creates a tmux session named after SESSION-ID."
  (let ((+my/claude--tmux-name (and (executable-find "tmux")
                                    (+my/claude--tmux-session-name session-id))))
    (let ((result (funcall orig buffer-name working-dir port continue resume session-id)))
      (when (and +my/claude--tmux-name (buffer-live-p (car result)))
        (with-current-buffer (car result)
          (setq-local +my/claude--tmux-session +my/claude--tmux-name)
          (add-hook 'kill-buffer-hook #'+my/claude--tmux-kill-session nil t))
        ;; Emacs already draws a mode line; the tmux status bar is noise.
        (ignore-errors
          (call-process "tmux" nil nil nil "set-option" "-t" +my/claude--tmux-name
                        "status" "off")))
      result)))

(advice-add 'claude-code-ide--create-terminal-session :around #'+my/claude--tmux-start)

(defun +my/claude-tmux-attach ()
  "Attach to a Claude Code session still running in tmux."
  (interactive)
  (require 'claude-code-ide)
  (let* ((names (ignore-errors
                  (seq-filter (lambda (name) (string-prefix-p "claude-ide-" name))
                              (process-lines "tmux" "list-sessions" "-F"
                                             "#{session_name}"))))
         (_ (unless names (user-error "No Claude Code session is running in tmux")))
         (name (completing-read "Attach to: " names nil t))
         (buffer-name (format "*claude-code[tmux %s]*"
                              (substring name (length "claude-ide-"))))
         (buffer (get-buffer-create buffer-name)))
    (with-current-buffer buffer
      (setq default-directory (or (ignore-errors
                                    (string-trim
                                     (process-lines "tmux" "display-message" "-p" "-t" name
                                                    "#{pane_current_path}")))
                                  default-directory))
      (ghostel-exec buffer (or (executable-find "tmux") "tmux") (list "attach" "-t" name))
      (setq-local +my/claude--tmux-session name)
      (add-hook 'kill-buffer-hook #'+my/claude--tmux-kill-session nil t))
    (pop-to-buffer buffer)))

;; Raw terminal is the default interaction; line mode (and its Corfu
;; completion) is opt-in via `C-c l' in the session buffer.

;;;; Claude prompt compose buffer
;; Write the prompt in a real Emacs buffer (Corfu, cape-file, kill ring),
;; then paste it into the TUI with bracketed paste and send a return.  The
;; TUI keeps its rendering; only the composing moves into Emacs.
(defvar-local +my/claude-compose-session nil)

(defvar +my/claude-compose--skip nil
  "Non-nil while a start should leave focus to the agent's own prompt.")

(defvar-local +my/claude-compose--picker-seen nil
  "Non-nil once the resume picker showed in this terminal buffer.")

(defvar-local +my/claude-compose--picker-focused nil
  "Non-nil while this terminal holds the keyboard for a resume picker.")

(defun +my/claude-compose--picker-focus (buffer)
  "Give BUFFER the keyboard while its resume picker runs.
The picker is navigated by typing and arrows, so its terminal has to be
in insert state and ESC has to reach the CLI (to cancel) rather than
evil.  Claude terminals normally open in normal state for reading."
  (when-let* ((window (car (get-buffer-window-list buffer nil t))))
    (select-frame-set-input-focus (window-frame window))
    (select-window window))
  (with-current-buffer buffer
    (setq +my/claude-compose--picker-focused t)
    (setq-local evil-ghostel--escape-mode 'terminal)
    (when (eq evil-state 'normal)
      (evil-insert-state))))

(defun +my/claude-compose--picker-done (buffer)
  "Hand BUFFER's ESC back to evil after its resume picker is answered."
  (when (buffer-local-value '+my/claude-compose--picker-focused buffer)
    (with-current-buffer buffer
      (setq +my/claude-compose--picker-focused nil)
      (setq-local evil-ghostel--escape-mode
                  claude-code-ide-ghostel-evil-escape))))

(defun +my/claude-compose--picking-p (buffer)
  "Non-nil while BUFFER shows the CLI's resume picker.
The picker needs the focus and its own up/down keys, so the compose
window stays out of the way until it is gone.  Also records that the
picker appeared, so a slow first draw cannot let the prompt open
early."
  (and +my/claude-compose--skip
       (buffer-live-p buffer)
       (with-current-buffer buffer
         (when (ignore-errors
                 (string-match-p "Resume session" (+my/claude--screen-tail 3000)))
           (setq +my/claude-compose--picker-seen t)
           (unless +my/claude-compose--picker-focused
             (+my/claude-compose--picker-focus buffer))
           t))))

(defvar +my/claude-compose--busy nil
  "Non-nil while the compose window is being set up.

Selecting a window runs the package's window-selection bookkeeping,
which can display the Claude buffer and re-enter this advice.")

(defun +my/claude-compose--terminal ()
  "Return the live terminal buffer of this compose buffer's session."
  (let ((buffer (and +my/claude-compose-session
                     (claude-code-ide-mcp-session-buffer
                      +my/claude-compose-session))))
    (if (buffer-live-p buffer)
        buffer
      (user-error "Claude session is gone"))))

;;;;; Completion
(defvar-local +my/claude-compose--files nil
  "Cached project files for `@' completion; dropped after each send.")

(defun +my/claude-project-files ()
  "Return the current project's files relative to its root."
  (when-let* ((project (project-current nil default-directory)))
    (let ((root (project-root project)))
      (mapcar (lambda (file) (file-relative-name file root))
              (project-files project)))))

(defun +my/claude-at-file-capf ()
  "Complete the file after an `@' mention, fuzzily over the project.
Paths starting with `/', `~' or `.' complete as plain file names."
  (when (looking-back "\\(?:^\\|[[:space:]]\\)@\\([^[:space:]]*\\)"
                      (max (point-min) (- (point) 200)))
    (let ((path (match-string 1)))
      (list (match-beginning 1) (match-end 1)
            (or (and (not (string-match-p "\\`[/~.]" path))
                     (or +my/claude-compose--files
                         (setq +my/claude-compose--files
                               (+my/claude-project-files))))
                #'completion-file-name-table)
            :exclusive 'no
            ;; The mention is one character wide; without this Corfu's
            ;; auto mode waits for `corfu-auto-prefix' letters.
            :company-prefix-length t))))

(defvar +my/claude-builtin-commands
  '("add-dir" "advisor" "autocompact" "autofix-pr" "background" "branch"
    "brief" "btw" "cd" "chrome" "color" "copy" "daemon" "design"
    "design-login" "desktop" "diff" "doctor" "effort" "exit" "export" "fast"
    "feedback" "focus" "fork" "help" "hooks" "ide" "install"
    "install-github-app" "install-slack-app" "keybindings" "login" "logout"
    "mcp" "memory" "mobile" "model" "passes" "permissions" "plan" "plugin"
    "powerup" "privacy-settings" "radio" "reload-plugins" "remote-control"
    "remote-env" "rename" "resume" "rewind" "scroll-speed" "session"
    "setup-bedrock" "setup-vertex" "skill-doctor" "skills" "status"
    "stickers" "stop" "tasks" "teleport" "terminal-setup" "theme" "tui"
    "ultraplan" "ultrareview" "upgrade" "usage-credits" "voice" "web-setup"
    "workflows")
  "Slash commands only the interactive TUI offers (Claude Code 2.1.202).
The CLI reports every other command, skills included, on request; see
`+my/claude-fetch-commands'.")

(defvar +my/claude--commands (make-hash-table :test 'equal)
  "Project directory -> ((NAME . DESCRIPTION) ...) reported by the CLI.")

(defun +my/claude--environment ()
  "Return `process-environment' without the variables of an outer Claude.
When Emacs itself was started from inside Claude Code, these leak in
and make a new CLI a child of that session: it then appends to the
parent transcript instead of its own project."
  (seq-remove
   (lambda (var)
     (string-match-p
      "\\`\\(?:CLAUDECODE\\|CLAUDE_CODE_SESSION_ID\\|CLAUDE_CODE_CHILD_SESSION\\|CLAUDE_CODE_ENTRYPOINT\\)="
      var))
   process-environment))

(defun +my/claude-fetch-commands (dir)
  "Ask the Claude CLI in the background which commands DIR offers.
The SDK's `initialize' request lists commands, skills and their
descriptions without starting a turn, so no model is called."
  (let* ((default-directory dir)
         (process-environment (+my/claude--environment))
         (process
          (make-process
           :name "claude-commands"
           :buffer (generate-new-buffer " *claude-commands*")
           :command (list claude-code-ide-cli-path "-p" "--verbose"
                          "--input-format" "stream-json"
                          "--output-format" "stream-json"
                          "--no-session-persistence")
           :connection-type 'pipe
           :noquery t
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (with-current-buffer (process-buffer process)
                 (goto-char (point-min))
                 (while (not (eobp))
                   (when-let* ((message (ignore-errors
                                          (json-parse-buffer :object-type 'alist)))
                               (commands (alist-get
                                          'commands
                                          (alist-get 'response
                                                     (alist-get 'response message)))))
                     (puthash dir
                              (seq-keep
                               (lambda (command)
                                 (let ((name (alist-get 'name command)))
                                   (unless (string-prefix-p "_" name)
                                     (cons name (alist-get 'description command)))))
                               commands)
                              +my/claude--commands))
                   (forward-line 1)))
               (kill-buffer (process-buffer process)))))))
    (process-send-string
     process
     "{\"type\":\"control_request\",\"request_id\":\"commands\",\"request\":{\"subtype\":\"initialize\"}}\n")
    (process-send-eof process)))

(defun +my/claude-slash-capf ()
  "Complete a leading `/command' word, annotated with its description."
  (when (looking-back "\\(?:^\\|[[:space:]]\\)/\\([a-z0-9:_-]*\\)"
                      (line-beginning-position))
    (let ((reported (gethash default-directory +my/claude--commands)))
      (list (1- (match-beginning 1)) (match-end 1)
            (mapcar (lambda (name) (concat "/" name))
                    (delete-dups (append (mapcar #'car reported)
                                         +my/claude-builtin-commands)))
            :annotation-function
            (lambda (candidate)
              (when-let* ((description (cdr (assoc (substring candidate 1)
                                                   reported))))
                (concat "  " (truncate-string-to-width
                              description 60 nil nil "…"))))
            :exclusive 'no
            ;; The slash is one character wide; without this Corfu's auto
            ;; mode waits for `corfu-auto-prefix' letters.
            :company-prefix-length t))))

;;;;; History
;; Read from the CLI's own `~/.claude/history.jsonl', so prompts typed in
;; a plain terminal and in Emacs share one history per project.
(defun +my/claude-history (project)
  "Return the prompts sent in PROJECT, newest first, without duplicates."
  (let ((file (expand-file-name "~/.claude/history.jsonl"))
        (project (directory-file-name (expand-file-name project)))
        prompts)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((entry (ignore-errors
                               (json-parse-buffer :object-type 'alist
                                                  :null-object nil)))
                      ((equal (alist-get 'project entry) project))
                      (display (alist-get 'display entry)))
            (let ((pasted (alist-get 'pastedContents entry)))
              ;; Long pastes are stored as placeholders; put the text back.
              ;; Very long ones live in the paste cache, keyed by hash.
              (push (replace-regexp-in-string
                     "\\[Pasted text #\\([0-9]+\\)[^]]*\\]"
                     (lambda (match)
                       ;; The caller's `replace-match' needs the match data.
                       (save-match-data
                         (let* ((paste (alist-get (intern (match-string 1 match))
                                                  pasted))
                                (hash (alist-get 'contentHash paste))
                                (cache (and hash
                                            (expand-file-name
                                             (concat hash ".txt")
                                             "~/.claude/paste-cache"))))
                           (or (alist-get 'content paste)
                               (and cache (file-readable-p cache)
                                    (with-temp-buffer
                                      (insert-file-contents cache)
                                      (buffer-string)))
                               match))))
                     display t t)
                    prompts)))
          (forward-line 1))))
    (delete-dups (seq-remove #'string-blank-p prompts))))

(defvar-local +my/claude-compose--history nil)
(defvar-local +my/claude-compose--history-index -1)
(defvar-local +my/claude-compose--draft nil
  "The unsent text from before history browsing started.")

(defun +my/claude-compose-history-prev (n)
  "Replace the prompt with the Nth older prompt of this project."
  (interactive "p")
  (unless (memq last-command '(+my/claude-compose-history-prev
                               +my/claude-compose-history-next))
    (setq +my/claude-compose--history (+my/claude-history default-directory)
          +my/claude-compose--history-index -1
          +my/claude-compose--draft (buffer-string)))
  (let ((index (+ +my/claude-compose--history-index n)))
    (cond ((>= index (length +my/claude-compose--history))
           (user-error "No older prompt"))
          ((< index -1)
           (user-error "No newer prompt")))
    (setq +my/claude-compose--history-index index)
    (erase-buffer)
    (insert (if (< index 0)
                +my/claude-compose--draft
              (nth index +my/claude-compose--history)))))

(defun +my/claude-compose-history-next (n)
  "Replace the prompt with the Nth newer prompt, back to the draft."
  (interactive "p")
  (+my/claude-compose-history-prev (- n)))

(defun +my/claude-compose-history-search ()
  "Pick a prompt of this project from the history."
  (interactive)
  (let* ((candidates (mapcar (lambda (prompt)
                               (cons (replace-regexp-in-string "\n" " ⏎ " prompt)
                                     prompt))
                             (+my/claude-history default-directory)))
         (choice (completing-read
                  "Claude history: "
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action candidates string pred)))
                  nil t)))
    (erase-buffer)
    (insert (cdr (assoc choice candidates)))))

;;;;; Mode and commands
(defvar +my/claude-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'+my/claude-compose-send)
    (define-key map (kbd "<return>") #'+my/claude-compose-send)
    (define-key map (kbd "C-j") #'newline)
    (define-key map (kbd "M-p") #'+my/claude-compose-history-prev)
    (define-key map (kbd "M-n") #'+my/claude-compose-history-next)
    (define-key map (kbd "<backtab>") #'+my/claude-compose-cycle-mode)
    map))

(define-minor-mode +my/claude-compose-mode
  "Minor mode for composing Claude prompts outside the terminal."
  :lighter " Claude⤓"
  :keymap +my/claude-compose-mode-map)

;; Evil's state maps outrank minor-mode maps, and `C-c' is a prefix there.
(with-eval-after-load 'evil
  (evil-define-key '(insert normal emacs) +my/claude-compose-mode-map
    (kbd "C-c C-o") #'+my/claude-compose-focus-terminal
    (kbd "C-c C-r") #'+my/claude-compose-history-search
    (kbd "C-c C-c") #'+my/claude-compose-interrupt
    (kbd "C-c C-q") #'+my/claude-compose-send-key
    (kbd "C-c RET") #'+my/claude-compose-send-return
    (kbd "C-c <return>") #'+my/claude-compose-send-return
    (kbd "C-c ?") #'+my/claude-compose-help))

(defun +my/claude-compose-focus-terminal ()
  "Move focus to the Claude terminal without closing the compose window."
  (interactive)
  (pop-to-buffer (+my/claude-compose--terminal)))

(defun +my/claude-compose-interrupt ()
  "Interrupt Claude's current turn, like ESC in the terminal."
  (interactive)
  (with-current-buffer (+my/claude-compose--terminal)
    (claude-code-ide--terminal-send-escape)))

(defun +my/claude-compose-send-return ()
  "Send a bare return to Claude, e.g. to confirm a dialog's choice."
  (interactive)
  (with-current-buffer (+my/claude-compose--terminal)
    (claude-code-ide--terminal-send-return)))

(defun +my/claude-compose-cycle-mode ()
  "Cycle Claude's permission mode (default, auto-accept, plan)."
  (interactive)
  (with-current-buffer (+my/claude-compose--terminal)
    (ghostel-send-key "tab" "shift")))

(defun +my/claude-compose-send-key ()
  "Send the next key to Claude as typed, e.g. a dialog's 1, 2 or 3."
  (interactive)
  (with-current-buffer (+my/claude-compose--terminal)
    (ghostel-send-next-key)))

(defun +my/claude--count (needle haystack)
  "Return how often NEEDLE occurs in HAYSTACK."
  (let ((count 0) (start 0))
    (while (setq start (string-search needle haystack start))
      (setq count (1+ count)
            start (+ start (length needle))))
    count))

(defun +my/claude-compose-send (&optional keep)
  "Send the compose buffer to the Claude TUI.

With prefix KEEP, leave the text in the buffer for another edit."
  (interactive "P")
  (let ((text (string-trim (buffer-string)))
        (buffer (+my/claude-compose--terminal)))
    (when (string-empty-p text)
      (user-error "Empty prompt"))
    (with-current-buffer buffer
      ;; The return can overtake the paste on a busy (or still starting)
      ;; TUI and submit an empty prompt.  Wait until the paste shows up:
      ;; one more copy of its tail (ignoring the TUI's wrapping), or one
      ;; more placeholder for a long paste.
      (let* ((squash (lambda (s) (replace-regexp-in-string "[[:space:]]+" "" s)))
             (screen (lambda () (funcall squash (+my/claude--screen-tail))))
             (tail (funcall squash text))
             (needle (substring tail (max 0 (- (length tail) 12))))
             (placeholder "[Pastedtext#")
             (before (funcall screen))
             (needles (+my/claude--count needle before))
             (placeholders (+my/claude--count placeholder before))
             (deadline (+ (float-time) 3)))
        (ghostel-paste-string text)
        (while (and (< (float-time) deadline)
                    (let ((now (funcall screen)))
                      (not (or (> (+my/claude--count needle now) needles)
                               (> (+my/claude--count placeholder now)
                                  placeholders)))))
          ;; Unlike `sit-for', this keeps waiting while input is pending.
          (accept-process-output nil 0.05)))
      (claude-code-ide--terminal-send-return)
      ;; Whatever was being read, the answer is what matters now.
      (+my/claude-terminal-follow))
    (setq +my/claude-compose--files nil)
    (unless keep (erase-buffer))))

(defun +my/claude-compose-buffer-name (session)
  "Return the compose buffer name belonging to SESSION."
  (let* ((base (or (claude-code-ide-mcp-session-instance-name session)
                   (file-name-nondirectory
                    (directory-file-name
                     (claude-code-ide-mcp-session-project-dir session)))))
         (name (format "*claude-prompt[%s]*" base))
         (existing (get-buffer name)))
    (if (and existing
             (not (eq (buffer-local-value '+my/claude-compose-session existing)
                      session)))
        (format "*claude-prompt[%s-%s]*" base
                (substring (claude-code-ide-mcp-session-session-id session) 0 8))
      name)))

(defun +my/claude-compose (&optional session)
  "Compose a prompt for this project's Claude session in a buffer.

Opens automatically when a session starts; call it to get the input
buffer back after closing it."
  (interactive)
  (require 'claude-code-ide)
  (let* ((session (or session
                      (bound-and-true-p +my/claude-compose-session)
                      (claude-code-ide--resolve-session
                       'auto "Compose to Claude instance: ")
                      (user-error "No Claude Code session for this project")))
	 (cwd (claude-code-ide-mcp-session-project-dir session))
	 (shell (claude-code-ide-mcp-session-buffer session))
	 (buffer (get-buffer-create (+my/claude-compose-buffer-name session)))
	 ;; Prefer the tallest window: after a restore the session may be
	 ;; shown in a leftover short window as well.
	 (shell-window (and (buffer-live-p shell)
			    (seq-reduce
			     (lambda (best win)
			       (if (> (window-height win) (window-height best))
				   win best))
			     (get-buffer-window-list shell nil t)
			     (car (get-buffer-window-list shell nil t)))))
	 (visible (get-buffer-window buffer))
	 ;; The window the user switched to Claude in, if any.
	 (selected-shell (and (buffer-live-p shell)
			      (eq (window-buffer (selected-window)) shell)))
	 (other-shell (and selected-shell
			   (delq (selected-window)
				 (get-buffer-window-list shell nil t))))
	 (+my/claude-compose--busy t))
    (setq +my/claude-compose--skip nil)
    ;; Split the session's own window so the prompt always sits right
    ;; under the Claude instance it belongs to.
    (cond (visible (select-window visible))
          ;; Switched into an existing terminal window: take that window
          ;; over for the prompt instead of splitting yet another one.
          ((and selected-shell other-shell
                (>= (window-height (selected-window)) 8))
           (switch-to-buffer buffer))
          ((and shell-window (>= (window-height shell-window) 8))
           ;; The prompt is a sliver: it gets the last lines, six at most,
           ;; three when cramped.  The terminal above keeps the rest.
           (let* ((height (window-height shell-window))
                  (size (max 3 (min 6 (/ height 4)))))
             (select-window (split-window shell-window (- height size) 'below))
             (switch-to-buffer buffer)))
          (t (pop-to-buffer buffer '((display-buffer-below-selected)
                                     (window-height . 6)))))
    ;; Keep the prompt pinned: switching buffers from it opens elsewhere
    ;; instead of turning it into another buffer.
    (set-window-dedicated-p (selected-window) t)
    ;; Set up once: this runs again whenever the window is brought back,
    ;; and that must not throw away an unsent draft.
    (unless +my/claude-compose-mode
      (+my/claude-compose--setup session cwd)
      ;; First open only: ready to type.  Coming back later keeps the
      ;; state the user left, e.g. normal after ESC.
      (when (fboundp 'evil-insert-state)
        (evil-insert-state))
      ;; Activate after entering insert: activating in normal state makes
      ;; evil deactivate it again, and a stale `current-input-method'
      ;; then suppresses the real activation on insert entry.
      (+my/claude-compose--rime))
    ;; A buffer brought back was hidden, and may have lost its input
    ;; method meanwhile; re-arm rime here rather than on the first key.
    (+my/claude-compose--rime-heal)))

(defun +my/claude-compose--setup (session cwd)
  "Prepare the current buffer as SESSION's compose buffer in CWD."
  (setq default-directory cwd)
  (+my/claude-compose-mode 1)
  (setq-local +my/claude-compose-session session)
  (setq-local completion-at-point-functions
              (list #'+my/claude-slash-capf #'+my/claude-at-file-capf
                    #'cape-file))
  (+my/claude-fetch-commands cwd)
  (setq-local corfu-auto t)
  (corfu-mode 1)
  ;; Prompts are prose, not code: never reindent on newline or paste.
  (electric-indent-local-mode -1)
  (setq-local indent-line-function #'ignore)
  ;; Write in Chinese by default (Rime when enabled); activation happens
  ;; in `+my/claude-compose--rime' once the buffer is in insert state.
  ;; Rime holds a leading `/' as the start of a symbol code, so the slash
  ;; command never reaches the buffer and completion would not start.
  (when (boundp 'rime-disable-predicates)
    (setq-local rime-disable-predicates
                (cons #'+my/claude-rime-command-key-p rime-disable-predicates)))
  (add-hook 'post-command-hook #'+my/claude-compose--rime-heal nil t)
  ;; Keep the keys on screen; the lighters alone are easy to forget.
  (setq-local header-line-format '(:eval (+my/claude-compose--header))))

(defun +my/claude-compose--rime ()
  "Turn on `default-input-method' in the current compose buffer.
Loads Rime first: `activate-input-method' does not autoload it, so a
fresh session used to keep the first keystrokes ascii.  A failure only
warns; the prompt still works without an input method."
  (when default-input-method
    (condition-case err
        (progn
          (when (string= default-input-method "rime")
            (require 'rime nil t)
            (when (fboundp 'rime--load-dynamic-module)
              (unless (bound-and-true-p rime--lib-loaded)
                (rime--load-dynamic-module)))
            ;; A candidate posframe costs several ms per key here (child
            ;; frame, font, placement); the echo-area overlay is an order
            ;; of magnitude cheaper and the prompt is short.
            (setq-local rime-show-candidate 'minibuffer))
          ;; `current-input-method' can still name rime after
          ;; `rime-deactivate' took the method itself down, and
          ;; `activate-input-method' then skips activation because the
          ;; name already matches.  Only a live method counts: `rime-mode'
          ;; plus the local `input-method-function' it sets (the global
          ;; default `list' passes every key through unconverted).
          (unless (and (equal current-input-method default-input-method)
                       (bound-and-true-p rime-mode)
                       (local-variable-p 'input-method-function))
            (when current-input-method
              (deactivate-input-method))
            (setq-local current-input-method nil)
            (activate-input-method default-input-method))
          (+my/claude-compose--rime-heal))
      (error (message "Rime unavailable: %s" err)))))

(defun +my/claude-compose--rime-heal ()
  "Recover rime from the states that silently pass every key as ASCII.
One is a composition map left installed after `rime-active-mode' went
off; `rime-input-method' then takes the keys as unrelated and returns
them unconverted.  The other is `current-input-method' still naming
rime after `rime-deactivate' removed the method, where
`activate-input-method' skips activation on the name alone and typing
falls back to the identity `list' function."
  (when (and (not (bound-and-true-p rime-active-mode))
             (memq rime-active-mode-map overriding-terminal-local-map))
    (internal-pop-keymap rime-active-mode-map 'overriding-terminal-local-map))
  (when (and (string= (or current-input-method "") "rime")
             (or (not (bound-and-true-p rime-mode))
                 (not (local-variable-p 'input-method-function))))
    (+my/claude-compose--rime)))

(defun +my/claude-rime-command-key-p ()
  "Let `/' and `@' through Rime in compose buffers.
Rime holds a leading `/' as the start of a symbol code, so the slash
command never reached the buffer and completion never started."
  (memq (bound-and-true-p rime--current-input-key) '(?/ ?@)))

(defun +my/claude-rime-pass-c-s (orig key)
  "Hand `C-s' straight to the keymap in a compose buffer.
ORIG is `rime-input-method'.  Rime takes C-s as a schema hotkey and
eats it while a composition is open, so `isearch' would never start.
Advising survives evil switching the input method off and on again."
  (if (and (eq key ?\C-s)
           (string-prefix-p "*claude-prompt[" (buffer-name)))
      (progn (when (fboundp 'rime--clear-state)
               (rime--clear-state))
             (list key))
    (funcall orig key)))

(advice-add 'rime-input-method :around #'+my/claude-rime-pass-c-s)

(defun +my/claude-reactivate-rime (&rest _)
  "Re-arm Rime in compose buffers after a deploy restarted the module.
`rime-deploy' finalizes the module and starts it again without
selecting a schema; without this the prompt silently stays in ascii."
  (when (fboundp 'rime-activate)
    (dolist (buffer (buffer-list))
      (when (string-prefix-p "*claude-prompt[" (buffer-name buffer))
        (with-current-buffer buffer
          (when default-input-method
            (rime-activate default-input-method)
            ;; The activation function leaves this nil in current Emacs.
            (setq-local current-input-method default-input-method)
            ;; A fresh session starts without a schema: take the first
            ;; listed one, i.e. the configured default.
            (when-let* ((schema (car (rime-lib-get-schema-list))))
              (rime-lib-select-schema (car schema)))))))))

(advice-add 'rime-deploy :after #'+my/claude-reactivate-rime)

(defconst +my/claude-compose-keys
  '(("RET" . "发送") ("C-j" . "换行") ("M-p/M-n" . "历史")
    ("C-c C-c" . "中断") ("C-c RET" . "确认") ("C-c C-q" . "转发键")
    ("S-TAB" . "模式") ("C-c C-r" . "搜历史") ("C-u RET" . "留稿")
    ("C-c C-o" . "去终端"))
  "Compose buffer keys, most useful first: the header shows what fits.")

(defun +my/claude-compose--key-label (key)
  "Format KEY, a (KEYS . DESCRIPTION) pair, for display."
  (concat (propertize (car key) 'face 'bold) " " (cdr key)))

(defun +my/claude-compose--header ()
  "Return as many compose keys as fit the window, then the help key."
  (let* ((help (concat " " (+my/claude-compose--key-label '("C-c ?" . "全部"))))
         (room (- (window-max-chars-per-line) (string-width help)))
         (line ""))
    (catch 'full
      (dolist (key +my/claude-compose-keys)
        (let ((item (concat " " (+my/claude-compose--key-label key))))
          (when (> (+ (string-width line) (string-width item)) room)
            (throw 'full nil))
          (setq line (concat line item)))))
    (concat line help)))

(defun +my/claude-compose-help ()
  "Show every compose buffer key."
  (interactive)
  (message "%s" (mapconcat #'+my/claude-compose--key-label
                           +my/claude-compose-keys "   ")))

(defun +my/claude-compose-ensure (buffer &optional attempts)
  "Open the compose buffer for BUFFER once its session is ready.

On resume the CLI's own session picker runs first; wait for it to go
away before taking focus."
  (when (buffer-live-p buffer)
    (let ((session (with-current-buffer buffer
                     (claude-code-ide--buffer-session))))
      (cond ((and session
                  ;; Do not race the picker's first draw.
                  (or (not +my/claude-compose--skip)
                      (buffer-local-value '+my/claude-compose--picker-seen buffer))
                  (not (+my/claude-compose--picking-p buffer)))
             (+my/claude-compose--picker-done buffer)
             (+my/claude-compose session))
            ;; A picker can stay up for as long as the reader needs, so the
            ;; retry budget only applies once it is gone.
            ((or (+my/claude-compose--picking-p buffer)
                 (< (or attempts 0) 240))
             (run-at-time 0.5 nil #'+my/claude-compose-ensure
                          buffer (1+ (or attempts 0))))))))

(defun +my/claude-compose-on-start (orig &rest args)
  "Open the compose buffer as soon as a Claude session starts."
  (prog1 (apply orig args)
    (when (derived-mode-p 'ghostel-mode)
      (setq-local +my/claude-compose--picker-seen nil)
      (setq-local +my/claude-compose--picker-focused nil)
      (run-at-time 0.5 nil #'+my/claude-compose-ensure (current-buffer)))))

(advice-add 'claude-code-ide--apply-ghostel-evil-escape :around
            #'+my/claude-compose-on-start)

(defun +my/claude-compose-on-switch (orig buffer &rest args)
  "Bring an existing compose window back when BUFFER is shown again."
  (prog1 (apply orig buffer args)
    (when-let* (((not +my/claude-compose--busy))
                ((not +my/claude-compose--skip))
                (session (claude-code-ide--buffer-session buffer))
                (compose (get-buffer (+my/claude-compose-buffer-name session)))
                ((not (eq (get-buffer-window compose) (selected-window)))))
      (let ((+my/claude-compose--busy t))
        (+my/claude-compose session)))))

(advice-add 'claude-code-ide--display-buffer-in-side-window :around
            #'+my/claude-compose-on-switch)

(defun +my/claude-compose-restore (buffer &optional attempts)
  "Reopen BUFFER's hidden compose window, retrying while it settles."
  (when (and (buffer-live-p buffer)
             (not +my/claude-compose--busy)
             (not +my/claude-compose--skip)
             (eq (window-buffer (selected-window)) buffer))
    (let ((compose (ignore-errors
                     (get-buffer (+my/claude-compose-buffer-name
                                  (claude-code-ide--buffer-session buffer))))))
      (cond ((and compose (not (get-buffer-window compose)))
             (let ((+my/claude-compose--busy t))
               (+my/claude-compose (claude-code-ide--buffer-session buffer))))
            ((and (not compose) (< (or attempts 0) 3))
             (run-at-time 0.2 nil #'+my/claude-compose-restore
                          buffer (1+ (or attempts 0))))))))

(defvar +my/claude-compose--timer nil
  "Pending restore timer; window switches fire the hook repeatedly.")

(defun +my/claude-compose-on-buffer-change (frame)
  "Restore the prompt when the selected window starts showing Claude.
Plain `switch-to-buffer' does not go through the package's display
path, so watch window buffer changes.  The hook passes the FRAME."
  (let ((buffer (window-buffer (selected-window))))
    ;; `claude-code-ide' is deferred outside daemon mode, so this global
    ;; hook runs before the package defines its internal accessor.
    (when (and (fboundp 'claude-code-ide--buffer-session)
               (eq (window-frame (selected-window)) frame)
               (claude-code-ide--buffer-session buffer))
      (when (timerp +my/claude-compose--timer)
        (cancel-timer +my/claude-compose--timer))
      (setq +my/claude-compose--timer
            (run-at-time 0.05 nil #'+my/claude-compose-restore buffer)))))

(add-hook 'window-buffer-change-functions #'+my/claude-compose-on-buffer-change)

(defun +my/claude-compose-cleanup (orig session &rest args)
  "Drop SESSION's compose buffer when the session is cleaned up."
  (let ((name (ignore-errors (+my/claude-compose-buffer-name session))))
    (prog1 (apply orig session args)
      (when-let* ((buffer (and name (get-buffer name))))
        (when-let* ((window (get-buffer-window buffer)))
          (quit-window nil window))
        (kill-buffer buffer)))))

(advice-add 'claude-code-ide--cleanup-session :around
            #'+my/claude-compose-cleanup)

(defun +my/claude-compose-on-hide (orig session &rest args)
  "Hide SESSION's prompt together with its terminal.
The prompt window is dedicated, so it would otherwise stay behind as
an empty input box; showing the terminal again brings it back."
  (let* ((terminal (claude-code-ide-mcp-session-buffer session))
         (hiding (and terminal (get-buffer-window terminal)))
         (compose (and hiding
                       (get-buffer-window
                        (ignore-errors (+my/claude-compose-buffer-name session))))))
    (prog1 (apply orig session args)
      (when (and (window-live-p compose)
                 (not (one-window-p nil (window-frame compose))))
        (delete-window compose)))))

(advice-add 'claude-code-ide--toggle-existing-window :around
            #'+my/claude-compose-on-hide)

(defun +my/claude-compose-add-ref ()
  "Mention the current file, or the region's lines, in the Claude prompt."
  (interactive)
  (require 'claude-code-ide)
  (let* ((file (or (buffer-file-name)
                   (user-error "Buffer is not visiting a file")))
         (session (or (claude-code-ide--resolve-session
                       'auto "Mention in Claude instance: ")
                      (user-error "No Claude Code session for this project")))
         (root (claude-code-ide-mcp-session-project-dir session))
         (lines (when (use-region-p)
                  (let ((beg (line-number-at-pos (region-beginning)))
                        ;; A line-wise region ends at the next line's start.
                        (end (save-excursion
                               (goto-char (region-end))
                               (if (and (bolp) (> (point) (region-beginning)))
                                   (1- (line-number-at-pos))
                                 (line-number-at-pos)))))
                    (if (= beg end)
                        (format "#L%d" beg)
                      (format "#L%d-%d" beg end)))))
         (ref (concat "@" (if (file-in-directory-p file root)
                              (file-relative-name file root)
                            (abbreviate-file-name file))
                      lines)))
    (deactivate-mark)
    (when (bound-and-true-p evil-local-mode)
      (evil-normal-state))
    (+my/claude-compose session)
    (unless (or (bolp) (memq (char-before) '(?\s ?\t)))
      (insert " "))
    (insert ref " ")))

;;; UI
;;;; UI-config
;; SmoothScroll
;; Vertical Scroll
(setq scroll-step 1)
(setq scroll-margin 1)
(setq scroll-conservatively 101)
(setq scroll-up-aggressively 0.01)
(setq scroll-down-aggressively 0.01)
(setq auto-window-vscroll nil)
(setq mouse-wheel-scroll-amount '(2 ((shift) . 1)))
(setq mouse-wheel-progressive-speed t)
;; Horizontal Scroll
(setq hscroll-step 1)
(setq hscroll-margin 1)
;; -SmoothScroll

;; TitleBar
(setq-default frame-title-format '("EMACS" " - %b"))
;; -TitleBar

(menu-bar-mode 0)

;; DisLineNum
(add-hook 'text-mode-hook #'display-line-numbers-mode)
(add-hook 'prog-mode-hook #'display-line-numbers-mode)
(add-hook 'org-mode-hook #'(lambda () (display-line-numbers-mode 0)))
;; Display column numbers in modeline
(column-number-mode 1)
(setq display-line-numbers-type 'relative)
(setq display-line-numbers-grow-only t)
;; -DisLineNum

;; DisTimeBat
(setq display-time-format "%m-%d %I:%M"
      display-time-mail-string ""
      display-time-default-load-average nil)
(display-time-mode t)
;; (display-battery-mode 1)
;; -DisTimeBat

;; Fonts are also initialized before a daemon has a graphical frame.
(set-face-attribute 'default t :family "CaskaydiaCove Nerd Font" :height 140)
(add-to-list 'face-font-rescale-alist '("Sarasa Term SC" . 1.1))

(defvar +my/desktop-ready nil
  "Non-nil once package startup has finished and a client can show the agenda.")

(defun +my/desktop-frame-p (frame)
  "Return non-nil for a regular graphical FRAME, excluding popup frames."
  (and (frame-live-p frame)
       (display-graphic-p frame)
       (not (frame-parameter frame 'parent-frame))
       (not (eq (frame-parameter frame 'minibuffer) 'only))))

(defun +my/desktop-setup-frame (frame)
  "Apply fonts and refresh the modeline after graphical FRAME is ready."
  (when (+my/desktop-frame-p frame)
    (with-selected-frame frame
      (set-face-attribute 'default frame
                          :font (font-spec :name "CaskaydiaCove Nerd Font" :size 14))
      (dolist (charset '(kana han symbol cjk-misc bopomofo))
        ;; Keep the original default-fontset fallback, including symbol fonts.
        (set-fontset-font t charset (font-spec :name "Sarasa Term SC") frame))
      ;; The terminal frame has no highlight background during daemon startup.
      (when (facep 'diff-hl-change)
        (set-face-attribute 'diff-hl-change frame
                            :foreground (or (face-background 'highlight frame t)
                                            'unspecified)))
      (when +my/desktop-ready
        (+my/desktop-setup-modeline))
      (unless (frame-parameter frame '+my/desktop-initialized)
        (set-frame-parameter frame 'fullscreen 'maximized)
        (set-frame-parameter frame '+my/desktop-initialized t)))))

(defun +my/desktop-setup-modeline ()
  "Enable the modeline on a graphical frame after fonts and theme are ready."
  (unless (bound-and-true-p doom-modeline-mode)
    ;; Eager daemon loading calculates the initial height on a terminal frame.
    (when (and (daemonp) (boundp 'doom-modeline-height))
      (setq doom-modeline-height
            (max doom-modeline-height (+ (window-font-height nil 'mode-line) 4))))
    (doom-modeline-mode 1))
  (when (fboundp 'doom-modeline--reset-font-height-cache)
    (doom-modeline--reset-font-height-cache))
  (doom-modeline-refresh-bars)
  (when (fboundp 'doom-modeline-invalidate-huds)
    (doom-modeline-invalidate-huds))
  (when (and (equal (buffer-name) "*scratch*") (null mode-line-format))
    (doom-modeline-set-main-modeline))
  (force-mode-line-update t))

(add-hook 'after-make-frame-functions #'+my/desktop-setup-frame)
;; Finalize the first GUI frame after startup has applied frame parameters.
(add-hook 'window-setup-hook
          (lambda () (+my/desktop-setup-frame (selected-frame))) t)

(defun +my/desktop-activate-frame (frame)
  "Bring regular graphical FRAME and its application to the foreground."
  (when (+my/desktop-frame-p frame)
    (make-frame-visible frame)
    (select-frame frame)
    (when (and (eq (window-system frame) 'ns) (fboundp 'ns-hide-emacs))
      ;; `activate-front' is GNUstep-only in nsfns.m.  Cocoa treats that
      ;; non-nil argument as a request to hide Emacs, despite its docstring.
      (ns-hide-emacs 'activate))
    ;; Activating the application can raise a different Emacs window first.
    (select-frame-set-input-focus frame)
    t))

;; Activate a client after its initial buffer and GUI frame are ready.
(add-hook 'server-after-make-frame-hook
          (lambda () (+my/desktop-activate-frame (selected-frame))) t)

(defun +my/desktop-focus-frame ()
  "Focus an existing graphical frame, returning nil when a client is needed."
  (when-let* ((frame (seq-find #'+my/desktop-frame-p (frame-list))))
    (+my/desktop-activate-frame frame)))

(defun +my/desktop-initial-buffer ()
  "Show the agenda for an empty client; explicit file requests take precedence."
  (if (and +my/desktop-ready (display-graphic-p))
      (let ((default-directory (file-name-as-directory (expand-file-name "~"))))
        (+my/open-org-agenda)
        ;; Org restores the calling buffer after displaying the agenda.  The
        ;; server switches to our return value, so return the displayed buffer.
        (let ((buffer (window-buffer (selected-window))))
          (with-current-buffer buffer
            (setq default-directory (file-name-as-directory (expand-file-name "~"))))
          buffer))
    (get-scratch-buffer-create)))

(setq initial-buffer-choice #'+my/desktop-initial-buffer)

(when *sys/mac*
  ;; Closing the last client frame leaves the daemon running.
  (global-set-key (kbd "s-q") #'save-buffers-kill-terminal))

;; (setq split-width-threshold 0
;;       split-height-threshold nil)

;; ATIPac
(use-package nerd-icons
  :init
  (setq nerd-icons-scale-factor 1.1))
(use-package nerd-icons-completion
  :ensure (nerd-icons-completion :type git :host github :repo "rainstormstudio/nerd-icons-completion")
  :commands (nerd-icons-completion-marginalia-setup)
  :hook (marginalia-mode . nerd-icons-completion-marginalia-setup))
(use-package nerd-icons-corfu
  :after (corfu nerd-icons)
  :after-call +my/first-input-hook-fun
  :config
  (setq nerd-icons-corfu-mapping
        `((array :style "cod" :icon "symbol_array" :face font-lock-type-face)
          (boolean :style "cod" :icon "symbol_boolean" :face font-lock-builtin-face)
          (class :style "cod" :icon "symbol_class" :face font-lock-type-face)
          (color :style "cod" :icon "symbol_color" :face success)
          (command :style "cod" :icon "terminal" :face default)
          (constant :style "cod" :icon "symbol_constant" :face font-lock-constant-face)
          (constructor :style "cod" :icon "symbol_method" :face font-lock-function-name-face)
          (enummember :style "cod" :icon "symbol_enum_member" :face font-lock-builtin-face)
          (enum-member :style "cod" :icon "symbol_enum_member" :face font-lock-builtin-face)
          (enum :style "cod" :icon "symbol_enum" :face font-lock-builtin-face)
          (event :style "cod" :icon "symbol_event" :face font-lock-warning-face)
          (field :style "cod" :icon "symbol_field" :face font-lock-variable-name-face)
          (file :style "cod" :icon "symbol_file" :face font-lock-string-face)
          (folder :style "cod" :icon "folder" :face font-lock-doc-face)
          (interface :style "cod" :icon "symbol_interface" :face font-lock-type-face)
          (keyword :style "cod" :icon "symbol_keyword" :face font-lock-keyword-face)
          (macro :style "cod" :icon "symbol_misc" :face font-lock-keyword-face)
          (magic :style "cod" :icon "wand" :face font-lock-builtin-face)
          (method :style "cod" :icon "symbol_method" :face font-lock-function-name-face)
          (function :style "cod" :icon "symbol_method" :face font-lock-function-name-face)
          (module :style "cod" :icon "file_submodule" :face font-lock-preprocessor-face)
          (numeric :style "cod" :icon "symbol_numeric" :face font-lock-builtin-face)
          (operator :style "cod" :icon "symbol_operator" :face font-lock-comment-delimiter-face)
          (param :style "cod" :icon "symbol_parameter" :face default)
          (property :style "cod" :icon "symbol_property" :face font-lock-variable-name-face)
          (reference :style "cod" :icon "references" :face font-lock-variable-name-face)
          (snippet :style "cod" :icon "symbol_snippet" :face font-lock-string-face)
          (string :style "cod" :icon "symbol_string" :face font-lock-string-face)
          (struct :style "cod" :icon "symbol_structure" :face font-lock-variable-name-face)
          (text :style "cod" :icon "text_size" :face font-lock-doc-face)
          (typeparameter :style "cod" :icon "list_unordered" :face font-lock-type-face)
          (type-parameter :style "cod" :icon "list_unordered" :face font-lock-type-face)
          (unit :style "cod" :icon "symbol_ruler" :face font-lock-constant-face)
          (value :style "cod" :icon "symbol_field" :face font-lock-builtin-face)
          (variable :style "cod" :icon "symbol_variable" :face font-lock-variable-name-face)
          (unknown :style "cod" :icon "code" :face font-lock-warning-face)
          (t :style "cod" :icon "code" :face font-lock-warning-face)))
  (add-to-list 'corfu-margin-formatters #'nerd-icons-corfu-formatter))

(use-package olivetti
  :ensure (:host github :repo "rnkn/olivetti")
  :commands (olivetti-mode olivetti-shrink olivetti-expand olivetti-set-width)
  :custom
  (olivetti-body-width 120))
;; -ATIPac

(use-package popper
  :ensure t
  :defines popper-echo-dispatch-actions
  :hook (window-setup . popper-mode)
  :init
  (setq popper-reference-buffers
        '("\\*Messages\\*"
          "Output\\*$" "\\*Pp Eval Output\\*$"
          "\\*Completions\\*"
          "\\*Warnings\\*"
          "\\*Async Shell Command\\*"
          "\\*Apropos\\*"
          "\\*Backtrace\\*"
          "\\*Agenda Commands\\*"
          "\\*eldoc\\*"
          "\\*Calendar\\*"
          "\\*Org Links\\*"
          "\\*gt-result\\*"

          cfw:details-mode
          bookmark-bmenu-mode
          compilation-mode
          help-mode helpful-mode
          tabulated-list-mode
          Buffer-menu-mode

          devdocs-mode
          ;; occur-mode
          process-menu-mode list-environment-mode

          "\\*ELP Profiling Results\\*" profiler-report-mode
          "\\*[Wo]*Man.*\\*$"
          "\\*gud-debug\\*$"
          "\\*lsp-help\\*$" "\\*lsp session\\*$"
          "\\*vc-.*\\*$"
          "^\\*macro expansion\\**"
          "\\*Flymake diagnostics .*\\*$"

          ;; "\\*Org Select\\*" "\\*Capture\\*" "^CAPTURE-.*\\.org*"
          ))

  (setq popper-echo-dispatch-actions t)
  :config
  (popper-echo-mode 1)
  (with-no-warnings
    (defun popper-close-window-hack (&rest _)
      "Close popper window via `C-g'."
      ;; `C-g' can deactivate region
      (when (and (called-interactively-p 'interactive)
                 (not (region-active-p))
                 popper-open-popup-alist)
        (let ((window (caar popper-open-popup-alist)))
          (when (window-live-p window)
            (delete-window window)))))
    (advice-add #'keyboard-quit :before #'popper-close-window-hack)))

(use-package ef-themes
  :ensure t
  :demand t
  :config
  ;; All customisations here.
  (ef-themes-take-over-modus-themes-mode 1)
  (setq modus-themes-mixed-fonts t)
  (setq modus-themes-italic-constructs t)
  (modus-themes-load-theme 'ef-owl)

  (set-face-background 'region "darkcyan")

  (with-eval-after-load 'org
    ;; (custom-set-faces '(org-done ((t (:foreground "gray")))))
    (setq org-todo-keyword-faces
          `(("TODO" . (:background ,(ef-themes-with-colors red-cooler) :weight bold :foreground "white"))
            ("WIP"  . ,(ef-themes-with-colors yellow-warmer))
            ("PROJ" . (:background ,(ef-themes-with-colors bg-cyan-subtle) :weight bold :foreground ,(ef-themes-with-colors cyan-cooler)))
            ("WAITING" . ,(ef-themes-with-colors fg-dim))
            ;; ("DONE" . (:foreground ,(ef-themes-with-colors fg-alt) :strike-through t))
            ("DONE" . (:foreground "gray" :strike-through t))
            ("UNDONE" . (:foreground ,(ef-themes-with-colors fg-dim) :weight bold :strike-through t))
            ("CANCELED" . (:foreground ,(ef-themes-with-colors fg-dim) :weight bold :strike-through t))))

    (custom-set-faces
     `(org-scheduled-today ((t (:foreground ,(ef-themes-with-colors blue))))))
    )
  )

;; DoomModeline
(use-package doom-modeline
  :ensure t
  :commands (doom-modeline-mode)
  :custom-face
  (doom-modeline-buffer-modified ((t (:inherit (error bold) :background unspecified))))
  :custom
  ;; (doom-modeline-unicode-fallback t)
  (doom-modeline-icon t)
  (doom-modeline-env-version t)
  (doom-modeline-major-mode-color-icon t)
  (doom-modeline-workspace-name t)
  ;; (doom-modeline-height 15)
  (doom-modeline-bar-width 1)
  (doom-modeline-time-icon nil)
  )
;; -DoomModeline

(use-package colorful-mode
  :custom
  (colorful-use-prefix t)
  :hook ((prog-mode . colorful-mode)))

;;;; Pretty Code

;;;###autoload
(defvar +pretty-code-symbols-alist '((t))
  "An alist containing a mapping of major modes to its value for
`prettify-symbols-alist'.")


(defun doom-enlist (exp)
  "Return EXP wrapped in a list, or as-is if already a list."
  (declare (pure t) (side-effect-free t))
  (if (listp exp) exp (list exp)))

;;;###autodef
(defun set-pretty-symbols! (modes &rest plist)
  "Associates string patterns with icons in certain major-modes.
  MODES is a major mode symbol or a list of them.
  PLIST is a property list whose keys must match keys in `+pretty-code-symbols',
and whose values are strings representing the text to be replaced with that
symbol. If the car of PLIST is nil, then unset any pretty symbols previously
defined for MODES.
This function accepts one special property:
  :alist ALIST
    Appends ALIST to `prettify-symbols-alist' literally, without mapping text to
    `+pretty-code-symbols'.
For example, the rule for emacs-lisp-mode is very simple:
  (set-pretty-symbols! 'emacs-lisp-mode
    :lambda \"lambda\")
This will replace any instances of \"lambda\" in emacs-lisp-mode with the symbol
assicated with :lambda in `+pretty-code-symbols'.
Pretty symbols can be unset for emacs-lisp-mode with:
  (set-pretty-symbols! 'emacs-lisp-mode nil)"
  (declare (indent defun))
  (if (null (car-safe plist))
      (dolist (mode (doom-enlist modes))
        (assq-delete-all mode +pretty-code-symbols-alist))
    (let (results)
      (while plist
        (let ((key (pop plist)))
          (if (eq key :alist)
              (setq results (append (pop plist) results))
            (when-let* ((char (plist-get +pretty-code-symbols key)))
              (push (cons (pop plist) char) results)))))
      (dolist (mode (doom-enlist modes))
        (setf (alist-get mode +pretty-code-symbols-alist)
              (if-let* ((old-results (alist-get mode +pretty-code-symbols-alist)))
                  (dolist (cell results old-results)
                    (setf (alist-get (car cell) old-results) (cdr cell)))
                results))))))

(defvar +pretty-code-symbols
  '(;; org
    :name          "»"
    :src_block     "»"
    :src_block_end "«"
    ;; Functional
    :lambda        "λ"
    :def           "ƒ"
    :composition   "∘"
    :map           "↦"
    ;; Types
    :null          "∅"
    :true          "𝕋"
    :false         "𝔽"
    :int           "ℤ"
    :float         "ℝ"
    :str           "𝕊"
    :bool          "𝔹"
    ;; Flow
    :not           "￢"
    :in            "∈"
    :not-in        "∉"
    :and           "∧"
    :or            "∨"
    :for           "∀"
    :some          "∃"
    :return        "⟼"
    :yield         "⟻"
    ;; Other
    :<=  8804
    :>=  8805
    :tuple         "⨂"
    :dot           "•"
    :checkbox      "□"
    :pending       "■"
    :checkedbox    "☑"
    :list_property "∷"
    :ellipses      "…"
    :em_dash       "—"
    :arrow_right   "→"
    :arrow_left    "←"
    :title         "❤"
    :subtitle      "𝙩"
    :author        "✍"
    :date          "⚓"
    :property      "☸"
    :options       "⌥"
    :latex_class   "🄲"
    :latex_header  "⇥"
    :beamer_header "↠"
    :attr_latex    "🄛"
    :attr_html     "🄗"
    :begin_quote   "❮"
    :end_quote     "❯"
    :caption       "☰"
    :header        "›"
    :results       "🍌"
    :begin_export  "⏩"
    :end_export    "⏪"
    :properties    "⚙"
    :end           "∎"
    :priority_a   "🄰"
    :priority_b   "🄱"
    :priority_c   "🄲"
    :priority_d   "🄳"
    ;; :priority_c   "🅲"
    )
  "Options plist for `set-pretty-symbols!'.
This should not contain any symbols from the Unicode Private Area! There is no
universal way of getting the correct symbol as that area varies from font to
font.")

(defvar +pretty-code-enabled-modes '(org-mode emacs-lisp-mode)
  "List of major modes in which `prettify-symbols-mode' should be enabled.
If t, enable it everywhere. If the first element is 'not, enable it in any mode
besides what is listed.")

;; When you get to the right edge, it goes back to how it normally prints
(setq prettify-symbols-unprettify-at-point 'right-edge)

(defun +pretty-code-enable-on-display-h (window)
  "Enable deferred pretty symbols when WINDOW displays the source buffer."
  (when (eq (current-buffer) (window-buffer window))
    (remove-hook 'window-buffer-change-functions #'+pretty-code-enable-on-display-h t)
    (let ((org-inhibit-startup nil))
      (+pretty-code-init-pretty-symbols-h))))

(defun +pretty-code-init-pretty-symbols-h ()
  "Enable `prettify-symbols-mode'.
If in fundamental-mode, or a mode derived from special, comint, eshell or term
modes, this function does nothing.
For Org files read only for an agenda, wait until the buffer is displayed.
Otherwise it builds `prettify-code-symbols-alist' according to
`+pretty-code-symbols-alist' for the current major-mode."
  (unless (or (eq major-mode 'fundamental-mode)
              (eq (get major-mode 'mode-class) 'special)
              (derived-mode-p 'comint-mode 'eshell-mode 'term-mode))
    (when (or (eq +pretty-code-enabled-modes t)
              (if (eq (car +pretty-code-enabled-modes) 'not)
                  (not (memq major-mode (cdr +pretty-code-enabled-modes)))
                (memq major-mode +pretty-code-enabled-modes)))
      (if (and (bound-and-true-p org-inhibit-startup)
               (not (get-buffer-window (current-buffer) t)))
          (add-hook 'window-buffer-change-functions #'+pretty-code-enable-on-display-h nil t)
        (setq prettify-symbols-alist
              (append (cdr (assq major-mode +pretty-code-symbols-alist))
                      (default-value 'prettify-symbols-alist)))
        (when prettify-symbols-mode
          (prettify-symbols-mode -1))
        (prettify-symbols-mode +1)))))

(add-hook 'after-change-major-mode-hook #'+pretty-code-init-pretty-symbols-h)

;; for Python-mode
;; (set-pretty-symbols! 'python-mode
;;   :>= ">="
;;   :<= "<="
;;   ;; Functional
;;   :def "def"
;;   :lambda "lambda"
;;   ;; Types
;;   :null "None"
;;   :true "True"
;;   :false "False"
;;   :int "int"
;;   :str "str"
;;   :float "float"
;;   :bool "bool"
;;   :tuple "tuple"
;;   ;; Flow
;;   :not "not"
;;   :in "in" :not-in "not in"
;;   :and "and" :or "or"
;;   :for "for"
;;   :return "return" :yield "yield")

(set-pretty-symbols! 'emacs-lisp-mode
  :lambda "lambda")

(set-pretty-symbols! 'org-mode
  :name "#+NAME:"
  :src_block "#+begin_src"
  :src_block_end "#+end_src"
  :src_block "#+begin_latex"
  :src_block_end "#+end_latex"
  ;; :checkbox      "[ ]"
  ;; :pending       "[-]"
  ;; :checkedbox    "[X]"
  :list_property "::"
  :em_dash       "---"
  :ellipses      "..."
  :arrow_right   "->"
  :arrow_left    "<-"
  :title         "#+title:"
  :subtitle      "#+subtitle:"
  :author        "#+author:"
  :date          "#+date:"
  :property      "#+property:"
  :options       "#+options:"
  :latex_class   "#+latex_class:"
  :latex_header  "#+latex_header:"
  :beamer_header "#+beamer_header:"
  :attr_latex    "#+attr_latex:"
  :attr_html     "#+attr_html:"
  :begin_quote   "#+begin_quote"
  :end_quote     "#+end_quote"
  :caption       "#+caption:"
  :header        "#+header:"
  :begin_export  "#+begin_export"
  :end_export    "#+end_export"
  :results       "#+RESULTS:"
  :property      ":PROPERTIES:"
  :end           ":END:"
  ;; :priority_a    "[#A]"
  ;; :priority_b    "[#B]"
  ;; :priority_c    "[#C]"
  ;; :priority_d    "[#D]"
  )

;;;;

;;;; Highlight

;; Highlight the current line
(use-package hl-line
  :ensure nil
  :custom-face (hl-line ((t (:extend t))))
  :hook ((elpaca-after-init . global-hl-line-mode)
         ;; Opt these buffers out locally; `hl-line-unload-function' would
         ;; turn the highlight off in every buffer.
         ((term-mode ghostel-mode) . (lambda () (setq-local global-hl-line-mode nil)))))

;; Highlight symbols
(use-package symbol-overlay

  :functions (turn-off-symbol-overlay turn-on-symbol-overlay)
  :custom-face
  (symbol-overlay-default-face ((t (:inherit (region bold)))))
  (symbol-overlay-face-1 ((t (:inherit nerd-icons-blue :background unspecified :foreground unspecified :inverse-video t))))
  (symbol-overlay-face-2 ((t (:inherit nerd-icons-pink :background unspecified :foreground unspecified :inverse-video t))))
  (symbol-overlay-face-3 ((t (:inherit nerd-icons-yellow :background unspecified :foreground unspecified :inverse-video t))))
  (symbol-overlay-face-4 ((t (:inherit nerd-icons-orange :background unspecified :foreground unspecified :inverse-video t))))
  (symbol-overlay-face-5 ((t (:inherit nerd-icons-red :background unspecified :foreground unspecified :inverse-video t))))
  (symbol-overlay-face-6 ((t (:inherit nerd-icons-purple :background unspecified :foreground unspecified :inverse-video t))))
  (symbol-overlay-face-7 ((t (:inherit nerd-icons-green :background unspecified :foreground unspecified :inverse-video t))))
  (symbol-overlay-face-8 ((t (:inherit nerd-icons-cyan :background unspecified :foreground unspecified :inverse-video t))))
  :hook ((prog-mode . symbol-overlay-mode)
         (iedit-mode . turn-off-symbol-overlay)
         (iedit-mode-end . turn-on-symbol-overlay))
  :init (setq symbol-overlay-idle-time 0.1)
  :config
  ;; Disable symbol highlighting while selecting
  (defun turn-off-symbol-overlay (&rest _)
    "Turn off symbol highlighting."
    (interactive)
    (when (bound-and-true-p symbol-overlay-mode)
      (symbol-overlay-mode -1)))
  (advice-add #'set-mark :after #'turn-off-symbol-overlay)

  (defun turn-on-symbol-overlay (&rest _)
    "Turn on symbol highlighting."
    (interactive)
    ;; `deactivate-mark' runs constantly; skip the mode hooks when already on.
    (when (and (derived-mode-p 'prog-mode)
               (not (bound-and-true-p symbol-overlay-mode)))
      (symbol-overlay-mode 1)))
  (advice-add #'deactivate-mark :after #'turn-on-symbol-overlay))

;; Highlight brackets according to their depth
(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

;; Highlight TODO and similar keywords in comments and strings
(use-package hl-todo
  :hook ((prog-mode LaTeX-mode) . hl-todo-mode)
  :config
  (dolist (keyword '("BUG" "DEFECT" "ISSUE"))
    (cl-pushnew `(,keyword . ,(face-foreground 'error)) hl-todo-keyword-faces))
  (dolist (keyword '("WORKAROUND" "HACK" "TRICK"))
    (cl-pushnew `(,keyword . ,(face-foreground 'warning)) hl-todo-keyword-faces)))

;; Highlight uncommitted changes using VC
(use-package diff-hl
  :custom-face
  (diff-hl-change ((t (:foreground unspecified :background unspecified))))
  (diff-hl-insert ((t (:background unspecified))))
  (diff-hl-delete ((t (:background unspecified))))
  :hook ((find-file . diff-hl-mode)
         (vc-dir-mode . diff-hl-dir-mode)
         (dired-mode . diff-hl-dired-mode-unless-remote))
  :init (setq diff-hl-draw-borders nil)
  :config
  (add-hook 'after-change-major-mode-hook 'diff-hl-update-once)

  ;; Set fringe style
  (setq-default fringes-outside-margins t)

  ;; Define the bitmap once; diff-hl calls this function for every hunk.
  (define-fringe-bitmap 'my-diff-hl-bmp
    (vector (if *sys/mac* #b11100000 #b11111100))
    1 8
    '(center t))
  (defun my-diff-hl-fringe-bmp-function (_type _pos)
    "Fringe bitmap function for use as `diff-hl-fringe-bmp-function'."
    'my-diff-hl-bmp)
  (setq diff-hl-fringe-bmp-function #'my-diff-hl-fringe-bmp-function)

  ;; Integration with magit
  (with-eval-after-load 'magit
    (add-hook 'magit-pre-refresh-hook #'diff-hl-magit-pre-refresh)
    (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh)))

;;; Program
;;;; Paren
(use-package paren
  :ensure nil
  :hook (elpaca-after-init . show-paren-mode)
  :init (setq show-paren-when-point-inside-paren t
              show-paren-when-point-in-periphery t
              show-paren-style 'parenthesis
              show-paren-context-when-offscreen 'child-frame))

;; Automatic parenthesis pairing
(use-package elec-pair
  :ensure nil
  :hook (+my/first-input . electric-pair-mode)
  :init (setq electric-pair-inhibit-predicate 'electric-pair-conservative-inhibit)
  :config
  ;; disable <> auto pairing in electric-pair-mode for org-mode
  (add-hook 'org-mode-hook
            #'(lambda ()
                (setq-local electric-pair-inhibit-predicate
                            `(lambda (c)
                               (if (char-equal c ?<) t
                                 (,electric-pair-inhibit-predicate c)))))))

(with-eval-after-load 'evil
  (defconst my/evil-paren-pairs
    '((?\( . ?\)) (?\[ . ?\]) (?\{ . ?\}) (?< . ?>) (?\" . ?\") (?\' . ?\'))
    "Delimiter pairs used by `ig', `ag' and `my/edit-kill'.")

  (defun my/evil-select-pair (pair count beg end type inclusive)
    "Select PAIR with Evil, preserving point and match data."
    (save-excursion
      (save-match-data
        (condition-case nil
            (if (= (car pair) (cdr pair))
                (evil-select-quote (car pair) beg end type count inclusive)
              (evil-select-paren (car pair) (cdr pair) beg end type count inclusive))
          (error nil)))))

  (defun my/evil-paren-range (count beg end type inclusive)
    "Select the smallest enclosing pair, including delimiters if INCLUSIVE."
    (let (smallest selected)
      (dolist (pair my/evil-paren-pairs)
        ;; In Lisp, a single quote is a reader prefix, not a string delimiter.
        (unless (and (= (car pair) ?\') (derived-mode-p 'emacs-lisp-mode))
          ;; a" includes adjacent whitespace; compare the actual quote bounds.
          (let* ((quote-p (= (car pair) (cdr pair)))
                 (range (my/evil-select-pair pair (if quote-p 2 count)
                                             beg end type (not quote-p))))
            (when (and range (<= (car range) (point)) (< (point) (cadr range))
                       (or (null smallest)
                           (< (- (cadr range) (car range))
                              (- (cadr smallest) (car smallest)))))
              (setq smallest range selected pair)))))
      (when selected (my/evil-select-pair selected count beg end type inclusive))))

  (evil-define-text-object my/evil-a-paren (count &optional beg end type)
    "Select the smallest enclosing pair and its delimiters."
    :extend-selection t
    (my/evil-paren-range count beg end type t))

  (evil-define-text-object my/evil-inner-paren (count &optional beg end type)
    "Select the contents of the smallest enclosing pair."
    :extend-selection nil
    (my/evil-paren-range count beg end type nil))
  (define-key evil-inner-text-objects-map "g" #'my/evil-inner-paren)
  (define-key evil-outer-text-objects-map "g" #'my/evil-a-paren)

  (evil-define-command my/edit-kill (count)
    "Delete the pair at point, or the innermost pair's contents.
Use Evil's delete registers and support repeating with `.'."
    :repeat t
    (interactive "p")
    (barf-if-buffer-read-only)
    (let* ((char (char-after))
           (pair (and (not (save-excursion
                             (nth 5 (syntax-ppss))))
                      (cl-find-if (lambda (pair) (memq char (list (car pair) (cdr pair))))
                                  my/evil-paren-pairs)))
           (pair (unless (and pair (= char ?\') (derived-mode-p 'emacs-lisp-mode)) pair))
           (range (if pair (my/evil-select-pair pair count nil nil nil t)
                    (my/evil-paren-range count nil nil nil nil))))
      (unless (and range (or (null pair)
                            (<= (car range) (point) (1- (cadr range)))))
        (user-error "光标不在成对括号或引号中"))
      (evil-delete (evil-range-beginning range) (evil-range-end range)
                   (evil-type range))))

  (with-eval-after-load 'general
    (general-define-key
     :states 'normal :keymaps 'override
     "C-k" #'my/edit-kill)))

;;;; Indent
(setq-default indent-tabs-mode nil)
(setq-default indent-line-function 'insert-tab)
(setq-default tab-width 4)

(defun toggle-indent (&optional indent)
  "Toggle indent based on `evil-auto-indent'"
  (interactive (list evil-auto-indent))
  (if indent
      (progn
        (electric-indent-local-mode -1)
        (setq-local evil-auto-indent nil))
    (progn
      (electric-indent-local-mode 1)
      (setq-local evil-auto-indent t))))

(dolist (hook '(text-mode-hook conf-mode-hook conf-space-mode-hook))
  (add-hook hook (lambda ()
                   (toggle-indent t))))

(use-package indent-bars
  :disabled
  :ensure (indent-bars :type git :host github :repo "jdtsmith/indent-bars")
  :hook (prog-mode . indent-bars-mode)
  :custom-face
  (indent-bars-face ((t (:height 1.2))))
  :custom
  (indent-bars-treesit-support t)
  (indent-bars-no-descend-string t)
  (indent-bars-treesit-ignore-blank-lines-types '("module"))
  (indent-bars-prefer-character t)
  (indent-bars-treesit-wrap
   '((python
	  argument_list
	  parameters ; for python, as an example
	  list
	  list_comprehension
	  dictionary
	  dictionary_comprehension
	  parenthesized_expression
	  subscript)))
  (indent-bars-no-stipple-char ?\⎸)
  :init
  (require 'indent-bars-ts)
  )


;;;; Tree sitter
(use-package treesit
  :if (treesit-available-p)
  :ensure nil
  :init
  (add-to-list 'auto-mode-alist '("\\.ya?ml\\'" . yaml-ts-mode))
  :config
  (setq treesit-language-source-alist
        '((bash "https://github.com/tree-sitter/tree-sitter-bash")
          (cmake "https://github.com/uyha/tree-sitter-cmake")
          (css "https://github.com/tree-sitter/tree-sitter-css")
          (elisp "https://github.com/Wilfred/tree-sitter-elisp")
          (go "https://github.com/tree-sitter/tree-sitter-go")
          (html "https://github.com/tree-sitter/tree-sitter-html")
          (javascript "https://github.com/tree-sitter/tree-sitter-javascript" "master" "src")
          (json "https://github.com/tree-sitter/tree-sitter-json")
          (make "https://github.com/alemuller/tree-sitter-make")
          (markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
                    :commit "413285231ce8fa8b11e7074bbe265b48aa7277f9"
                    :source-dir "tree-sitter-markdown/src")
          (markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
                           :commit "413285231ce8fa8b11e7074bbe265b48aa7277f9"
                           :source-dir "tree-sitter-markdown-inline/src")
          (python "https://github.com/tree-sitter/tree-sitter-python")
          (toml "https://github.com/tree-sitter/tree-sitter-toml")
          (tsx "https://github.com/tree-sitter/tree-sitter-typescript" "master" "tsx/src")
          (typescript "https://github.com/tree-sitter/tree-sitter-typescript" "master" "typescript/src")
          (yaml "https://github.com/ikatyang/tree-sitter-yaml")))

  (setq major-mode-remap-alist
        '((latex-mode . LaTeX-mode)
          (yaml-mode . yaml-ts-mode)
          (bash-mode . bash-ts-mode)
          (js2-mode . js-ts-mode)
          (typescript-mode . typescript-ts-mode)
          (json-mode . json-ts-mode)
          (js-json-mode . json-ts-mode)
          (css-mode . css-ts-mode)
          (python-mode . python-ts-mode)))
  (setq major-mode-remap-defaults nil)
  )

(use-package evil-textobj-tree-sitter
  :defer nil
  :ensure (evil-textobj-tree-sitter :type git
                                    :host github
                                    :repo "meain/evil-textobj-tree-sitter"
                                    :files (:defaults "queries" "treesit-queries"))
  :config
  ;; bind `function.outer`(entire function block) to `f` for use in things like `vaf`, `yaf`
  (define-key evil-outer-text-objects-map "f" (evil-textobj-tree-sitter-get-textobj "function.outer"))
  ;; bind `function.inner`(function block without name and args) to `f` for use in things like `vif`, `yif`
  (define-key evil-inner-text-objects-map "f" (evil-textobj-tree-sitter-get-textobj "function.inner"))

  (define-key evil-outer-text-objects-map "c" (evil-textobj-tree-sitter-get-textobj "class.outer"))
  (define-key evil-inner-text-objects-map "c" (evil-textobj-tree-sitter-get-textobj "class.inner"))

  ;; You can also bind multiple items and we will match the first one we can find
  (define-key evil-outer-text-objects-map "a" (evil-textobj-tree-sitter-get-textobj ("conditional.outer" "loop.outer")))

  ;; ]f/[f: start of next/previous function, ]F/[F: end; likewise c/C for classes.
  (pcase-dolist (`(,key ,group ,previous ,end)
                 '(("]f" "function.outer" nil nil) ("[f" "function.outer" t nil)
                   ("]F" "function.outer" nil t) ("[F" "function.outer" t t)
                   ("]c" "class.outer" nil nil) ("[c" "class.outer" t nil)
                   ("]C" "class.outer" nil t) ("[C" "class.outer" t t)))
    (define-key evil-normal-state-map (kbd key)
                (lambda ()
                  (interactive)
                  (evil-textobj-tree-sitter-goto-textobj group previous end))))
  )

;;;; LSP
(use-package eglot
  :ensure nil
  :commands (eglot eglot-ensure)
  :hook (((python-mode python-ts-mode c-mode c++-mode) .
          (lambda ()
            (unless (my-project--ignored-p (buffer-file-name (current-buffer)))
              (eglot-ensure)))))
  :config
  ;; Bind once for Eglot's minor mode so these keys exist only in managed buffers.
  (leader-def :definer 'minor-mode :keymaps 'eglot--managed-mode
    "ca" '(eglot-code-actions :wk "Code Actions")
    "cr" '(eglot-rename :wk "Rename symbol")
    "cI" '(eglot-code-action-organize-imports :wk "Organize import")
    "cJ" '(consult-eglot-symbols :wk "Symbols in project")
    "cd" '(eglot-find-declaration :wk "Jump to definition")
    "cF" '(eglot-find-implementation :wk "Find implementation")
    "cD" '(eglot-find-typeDefinition :wk "Find type definition"))
  (fset 'lsp-capf 'eglot-completion-at-point)
  (setq eglot-stay-out-of '(flymake))
  (setq eglot-sync-connect 0
        eglot-connect-timeout 10
        eglot-autoshutdown t
        eglot-send-changes-idle-time 0.5
        eglot-events-buffer-config '(:size 0 :format full)
        eglot-watch-files-outside-project-root nil
        )
  (setq eldoc-echo-area-use-multiline-p nil)
  (setq eglot-ignored-server-capabilities '(:documentHighlightProvider :foldingRangeProvider :colorProvider :codeLensProvider :documentOnTypeFormattingProvider :executeCommandProvider))
  (add-to-list 'eglot-server-programs '((LaTeX-mode latex-mode tex-mode context-mode texinfo-mode bibtex-mode) "texlab"))

  )

(use-package consult-eglot
  :commands (consult-eglot-symbols))

(use-package eglot-booster
  :ensure (:host github :repo "jdtsmith/eglot-booster")
  :if (executable-find "emacs-lsp-booster")
  :commands (eglot-booster-mode)
  :after eglot
  :config
  (eglot-booster-mode 1))

;;;; Utils
(use-package devdocs
  :ensure (:host github :repo "astoff/devdocs.el")
  :commands (devdocs-lookup-at-point devdocs-search-at-point)
  :config
  (add-hook 'python-ts-mode-hook
            (lambda() (setq-local devdocs-current-docs '("python~3.9" "PyTorch" "NumPy~1.20"))))
  (defun devdocs-lookup-at-point()
    (interactive)
    (devdocs-lookup devdocs-current-docs (thing-at-point 'symbol)))
  (defun devdocs-search-at-point()
    (interactive)
    (devdocs-search (thing-at-point 'symbol))))

(use-package project
  :ensure nil
  :after-call +my/first-input-hook-fun
  :config
  (defun my/project-files-in-directory (dir)
    "Use `fd' to list files in DIR."
    (let* ((default-directory dir)
           (localdir (file-local-name (expand-file-name dir)))
           (command (format "fd -H -t f -0 . %s" (shell-quote-argument localdir))))
      (project--remote-file-names
       (sort (split-string (shell-command-to-string command) "\0" t)
             #'string<))))

  (cl-defmethod project-files ((project (head local)) &optional dirs)
    "Override `project-files' to use `fd' in local projects."
    (mapcan #'my/project-files-in-directory
            (or dirs (list (project-root project)))))

  (cl-defmethod project-root ((project (head local)))
    (nth 1 project))
  (defun my/project-try-local (dir)
    "Determine if DIR is a non-Git project."
    (catch 'ret
      (let ((pr-flags '((".project" ".projectile" ".rc_config" ".rs_config")
                        ("Makefile" "README.org" "README.md"))))
        (dolist (current-level pr-flags)
          (dolist (f current-level)
            (when-let* ((root (locate-dominating-file dir f)))
              (throw 'ret (list 'local root))))))))

  (setq project-find-functions '(project-try-vc my/project-try-local))

  ;;  auto remember project
  (defun my/project-remember-current ()
    "Remember the project of the visited local file."
    (when-let* ((file (buffer-file-name))
                ((not (file-remote-p file)))
                ((not (file-in-directory-p file elpaca-directory)))
                (project (project-current)))
      (project-remember-project project)))
  (add-hook 'find-file-hook #'my/project-remember-current))


(use-package format-all
  :commands format-all-buffer
  :hook ((prog-mode . format-all-ensure-formatter)
         (prog-mode . format-all-mode))
  :config
  ;; Ruff's isort rules (I) sort imports, then `ruff format' formats.
  ;; super-save strips format-all's save hook, so only manual saves run this.
  (define-format-all-formatter ruff-isort
    (:executable "ruff")
    (:install "pip install ruff")
    (:languages "Python")
    (:features)
    (:format (format-all--buffer-easy
              executable "check" "--select" "I" "--fix" "--exit-zero" "--silent"
              "--stdin-filename" (or (buffer-file-name) (buffer-name)) "-")))
  (setq-default format-all-formatters
                '(("Python" ruff-isort ruff))))

;;;; Language
;;;;; Python
(use-package python
  :ensure nil
  :defer t
  :mode ("\\.py\\'" . python-ts-mode)
  :hook (inferior-python-mode . (lambda ()
                                  (when-let* ((process (get-buffer-process (current-buffer))))
                                    (set-process-query-on-exit-flag process nil))))
  :init
  ;; Disable readline based native completion
  (setq python-shell-completion-native-enable nil)
  (setq python-indent-guess-indent-offset-verbose nil)

  :config
  (add-hook 'python-ts-mode-hook (lambda ()
                                   (setq-local tab-width 4)))

  (setq python-indent-offset 4
        python-shell-interpreter "python3")

  )


;;;;; Latex
;; Fontification taken from https://tex.stackexchange.com/a/86119/81279
(setq font-latex-match-reference-keywords
      '(;; biblatex
        ("printbibliography" "[{")
        ("addbibresource" "[{")
        ;; Standard commands
        ("cite" "[{")
        ("citep" "[{")
        ("citet" "[{")
        ("Cite" "[{")
        ("parencite" "[{")
        ("Parencite" "[{")
        ("footcite" "[{")
        ("footcitetext" "[{")
        ;; Style-specific commands
        ("textcite" "[{")
        ("Textcite" "[{")
        ("smartcite" "[{")
        ("Smartcite" "[{")
        ("cite*" "[{")
        ("parencite*" "[{")
        ("supercite" "[{")
        ;; Qualified citation lists
        ("cites" "[{")
        ("Cites" "[{")
        ("parencites" "[{")
        ("Parencites" "[{")
        ("footcites" "[{")
        ("footcitetexts" "[{")
        ("smartcites" "[{")
        ("Smartcites" "[{")
        ("textcites" "[{")
        ("Textcites" "[{")
        ("supercites" "[{")
        ;; Style-independent commands
        ("autocite" "[{")
        ("Autocite" "[{")
        ("autocite*" "[{")
        ("Autocite*" "[{")
        ("autocites" "[{")
        ("Autocites" "[{")
        ;; Text commands
        ("citeauthor" "[{")
        ("Citeauthor" "[{")
        ("citetitle" "[{")
        ("citetitle*" "[{")
        ("citeyear" "[{")
        ("citedate" "[{")
        ("citeurl" "[{")
        ;; Special commands
        ("fullcite" "[{")
        ;; cleveref
        ("cref" "{")
        ("Cref" "{")
        ("cpageref" "{")
        ("Cpageref" "{")
        ("cpagerefrange" "{")
        ("Cpagerefrange" "{")
        ("crefrange" "{")
        ("Crefrange" "{")
        ("labelcref" "{")))

(setq font-latex-match-textual-keywords
      '(;; biblatex brackets
        ("parentext" "{")
        ("brackettext" "{")
        ("hybridblockquote" "[{")
        ;; Auxiliary Commands
        ("textelp" "{")
        ("textelp*" "{")
        ("textins" "{")
        ("textins*" "{")
        ;; subcaption
        ("subcaption" "[{")))

(setq font-latex-match-variable-keywords
      '(;; amsmath
        ("numberwithin" "{")
        ;; enumitem
        ("setlist" "[{")
        ("setlist*" "[{")
        ("newlist" "{")
        ("renewlist" "{")
        ("setlistdepth" "{")
        ("restartlist" "{")
        ("crefname" "{")))

(use-package bibtex
  :ensure nil
  :after (org tex)
  :custom
  (bibtex-dialect 'biblatex)
  (bibtex-align-at-equal-sign t)
  (bibtex-text-indentation 20)
  )


(use-package latex
  :ensure  (auctex :pre-build (("./autogen.sh")
                               ("./configure"
                                "--without-texmf-dir"
                                "--with-lispdir=./"
                                "--with-datadir=./")
                               ("make"))
                   :build (:not elpaca--compile-info) ;; Make will take care of this step
                   :files ("*.el" "doc/*.info*" "etc" "images" "latex" "style")
                   :version (lambda (_) (require 'tex-site) AUCTeX-version))
  :hook (LaTeX-mode . outline-minor-mode)
  :custom
  (TeX-insert-braces nil)
  (TeX-parse-self t) ; parse on load
  (TeX-auto-save t)  ; parse on save
  ;; use hidden dirs for auctex files
  (TeX-auto-local ".auctex-auto")
  (TeX-style-local ".auctex-style")
  (TeX-source-correlate-mode t)
  (TeX-source-correlate-method 'synctex)
  ;; don't start the emacs server when correlating sources
  (TeX-source-correlate-start-server nil)
  ;; automatically insert braces after sub/superscript in math mode
  (TeX-electric-sub-and-superscript t)
  (TeX-master nil)

  (LaTeX-section-hook ; Add the toc entry to the sectioning hooks.
   '(LaTeX-section-heading
     LaTeX-section-title
     LaTeX-section-toc
     LaTeX-section-section
     LaTeX-section-label))
  (LaTeX-fill-break-at-separators nil)

  :config
  (add-hook 'LaTeX-mode-hook (lambda ()
                               (push
                                '("latexmk" "latexmk -pdf -pvc -view=none %s" TeX-run-TeX nil t :help "Run latexmk on file")
                                TeX-command-list)
                               (push
                                '("xelatex" "xelatex %s" TeX-run-TeX nil t :help "Run xelatex for CJK")
                                TeX-command-list)
                               (setq TeX-command-list (delete-dups TeX-command-list))
                               ))
  ;; use Skim as default pdf viewer
  ;; Skim's displayline is used for forward search (from .tex to .pdf)
  ;; option -b highlights the current line; option -g opens Skim in the background
  (setq TeX-view-program-list
        '(("PDF Viewer" "/Applications/Skim.app/Contents/SharedSupport/displayline -g %n %o %b")))
  (assq-delete-all 'output-pdf TeX-view-program-selection)
  (add-to-list 'TeX-view-program-selection '(output-pdf "PDF Viewer"))


  (defun latex/compile-commands-until-done (clean-first)
    (interactive "P")
    (save-buffer)
    (when clean-first (TeX-clean t))
    (message "Compilation started.")
    (let* ((initial-buffer (buffer-name))
           (TeX-process-asynchronous nil)
           (master-file (TeX-master-file))
           (next-command (TeX-command-default master-file))
           (counter 0))
      (while (and
              (> counter -1)
              (not (equal next-command TeX-command-Show)))
        (message "%d Doing: %s" (cl-incf counter) next-command)
        (set-buffer initial-buffer)
        (TeX-command next-command 'TeX-master-file)
        ;; `TeX-command' occasionally changes current buffer.
        (set-buffer initial-buffer)
        (if (null (plist-get TeX-error-report-switches (intern master-file)))
            ;; (if (string= next-command "BibTeX")
            ;;     (setq next-command "LaTeX")
            ;; (setq next-command (TeX-command-default master-file)))
            (setq next-command (TeX-command-default master-file))
          (setq counter -1)
          (when (y-or-n-p "Error found. Visit it? ")
            ;; `TeX-next-error' number of arguments changed at some
            ;; point.
            (call-interactively #'TeX-next-error))))
      (when (>= counter 0) ;;
        (set-buffer initial-buffer)
        (TeX-view))))

  (setcar (cdr (assoc "Check" TeX-command-list)) "chktex -v6 -H %s")

  (local-leader-def
    :keymaps 'LaTeX-mode-map
    "m" '(TeX-master-file-ask :wk "Master file")
    "c" '(latex/compile-commands-until-done :wk "Compile")
    "v" '(TeX-view :wk "View"))
  )

(use-package cdlatex
  :after tex
  :hook (LaTeX-mode . cdlatex-mode)
  :custom
  (cdlatex-sub-super-scripts-outside-math-mode nil)
  :config
  (add-to-list 'cdlatex-math-modify-alist-default '(?b "\\bm" "\\textbf" t nil nil))
  (add-to-list 'cdlatex-math-modify-alist-default '(?u nil "\\textul" t nil nil))
  (add-to-list 'cdlatex-math-modify-alist-default '(?B "\\mathbb" nil t t nil))

  (with-eval-after-load 'evil
    (with-eval-after-load 'cdlatex
      ;; 同时在 normal, visual, motion 状态下重定向 ' 键
      (evil-define-key '(normal visual motion) cdlatex-mode-map
        (kbd "'") 'cdlatex-math-modify)))
  )

(use-package asymbol
  :ensure (:host github :repo "dwuggh/asymbol" :depth 1)
  :hook (LaTeX-mode . asymbol-mode)
  :init
  (setq asymbol-help-symbol-linewidth 110
	    asymbol-help-tag-linewidth 110)

  :config
  (add-hook 'org-cdlatex-mode-hook
            (lambda () (define-key org-cdlatex-mode-map "`" 'asymbol-insert-text-or-symbol)))
  )

(use-package citar
  :hook
  (LaTeX-mode . citar-capf-setup))


;;;;; Org
;; Row/Column traversal

;;;###autoload
(defun +org/table-previous-row ()
  "Go to the previous row (same column) in the current table. Before doing so,
re-align the table if necessary. (Necessary because org-mode has a
`org-table-next-row', but not `org-table-previous-row')"
  (interactive)
  (org-table-maybe-eval-formula)
  (org-table-maybe-recalculate-line)
  (if (and org-table-automatic-realign
           org-table-may-need-update)
      (org-table-align))
  (let ((col (org-table-current-column)))
    (beginning-of-line 0)
    (when (or (not (org-at-table-p)) (org-at-table-hline-p))
      (beginning-of-line))
    (org-table-goto-column col)
    (skip-chars-backward "^|\n\r")
    (when (org-looking-at-p " ")
      (forward-char))))

;;;###autoload
(defun +org--refresh-inline-images-in-subtree ()
  "Refresh image previews in the current heading/tree."
  (if (> (length org-inline-image-overlays) 0)
      (org-remove-inline-images)
    (org-display-inline-images
     t t
     (if (org-before-first-heading-p)
         (line-beginning-position)
       (save-excursion (org-back-to-heading) (point)))
     (if (org-before-first-heading-p)
         (line-end-position)
       (save-excursion (org-end-of-subtree) (point))))))

(defun +org--insert-item (direction)
  (let* ((context
          (save-excursion
            (when (bolp)
              (back-to-indentation)
              (forward-char))
            (org-element-lineage
             (org-element-context)
             '(table table-row headline inlinetask item plain-list)
             t)))
         (type (org-element-type context)))
    (cond ((memq type '(item plain-list))
           (let ((marker (org-element-property :bullet context))
                 (pad (save-excursion
                        (org-beginning-of-item)
                        (back-to-indentation)
                        (- (point) (line-beginning-position)))))
             (save-match-data
               (pcase direction
                 (`below
                  (org-end-of-item)
                  (backward-char)
                  (end-of-line)
                  (if (and marker (string-match "\\([0-9]+\\)\\([).] *\\)" marker))
                      (let ((l (line-number-at-pos)))
                        (org-insert-item)
                        (when (= l (line-number-at-pos))
                          (org-next-item)
                          (org-end-of-line)))
                    (insert "\n" (make-string pad 32) (or marker ""))))
                 (`above
                  (org-beginning-of-item)
                  (if (and marker (string-match-p "[0-9]+[).]" marker))
                      (org-insert-item)
                    (insert (make-string pad 32) (or marker ""))
                    (save-excursion (insert "\n")))))))
           (when (org-element-property :checkbox context)
             (insert "[ ] ")))

          ((memq type '(table table-row))
           (pcase direction
             ('below (save-excursion (org-table-insert-row t))
                     (org-table-next-row))
             ('above (save-excursion (org-shiftmetadown))
                     (+org/table-previous-row))))

          ((let ((level (or (org-current-level) 1)))
             (pcase direction
               (`below
                (let (org-insert-heading-respect-content)
                  (goto-char (line-end-position))
                  (org-end-of-subtree)
                  (insert "\n" (make-string level ?*) " ")))
               (`above
                (org-back-to-heading)
                (insert (make-string level ?*) " ")
                (save-excursion (insert "\n"))))
             (when-let* ((todo-keyword (org-element-property :todo-keyword context))
                         (todo-type (org-element-property :todo-type context)))
               (org-todo (cond ((eq todo-type 'done)
                                (car (+org-get-todo-keywords-for todo-keyword)))
                               (todo-keyword)
                               ('todo)))))))

    (when (org-invisible-p)
      (org-show-hidden-entry))
    (when (and (bound-and-true-p evil-local-mode)
               (not (evil-emacs-state-p)))
      (evil-insert 1))))

;;;###autoload
(defun +org-get-todo-keywords-for (&optional keyword)
  "Returns the list of todo keywords that KEYWORD belongs to."
  (when keyword
    (cl-loop for (type . keyword-spec)
             in (cl-remove-if-not #'listp org-todo-keywords)
             for keywords =
             (mapcar (lambda (x) (if (string-match "^\\([^(]+\\)(" x)
                                     (match-string 1 x)
                                   x))
                     keyword-spec)
             if (eq type 'sequence)
             if (member keyword keywords)
             return keywords)))

;;
;; Commands

;;;###autoload
(defun +org/dwim-at-point (&optional arg)
  "Do-what-I-mean at point.

If on a:
- checkbox list item or todo heading: toggle it.
- clock: update its time.
- headline: toggle latex fragments and inline images underneath.
- footnote reference: jump to the footnote's definition
- footnote definition: jump to the first reference of this footnote
- table-row or a TBLFM: recalculate the table's formulas
- table-cell: clear it and go into insert mode. If this is a formula cell,
  recaluclate it instead.
- babel-call: execute the source block
- statistics-cookie: update it.
- latex fragment: toggle it.
- link: follow it
- otherwise, refresh all inline images in current tree."
  (interactive "P")
  (let* ((context (org-element-context))
         (type (org-element-type context)))
    ;; skip over unimportant contexts
    (while (and context (memq type '(verbatim code bold italic underline strike-through subscript superscript)))
      (setq context (org-element-property :parent context)
            type (org-element-type context)))
    (pcase type
      (`headline
       (cond ((and (fboundp 'toc-org-insert-toc)
                   (member "TOC" (org-get-tags)))
              (toc-org-insert-toc)
              (message "Updating table of contents"))
             ((string= "ARCHIVE" (car-safe (org-get-tags)))
              (org-force-cycle-archived))
             ;; Follow the first link in the headline before toggling it.
             ((save-excursion
                (beginning-of-line)
                (when (re-search-forward org-link-any-re (line-end-position) t)
                  (goto-char (match-beginning 0))
                  (org-open-at-point)
                  t)))
             ((or (org-element-property :todo-type context)
                  (org-element-property :scheduled context))
              (org-todo
               (if (eq (org-element-property :todo-type context) 'done)
                   (or (car (+org-get-todo-keywords-for (org-element-property :todo-keyword context)))
                       'todo)
                 'done)))
             (t
              (+org--refresh-inline-images-in-subtree)
              (org-clear-latex-preview)
              (org-latex-preview '(4)))))

      (`clock (org-clock-update-time-maybe))

      (`footnote-reference
       (org-footnote-goto-definition (org-element-property :label context)))

      (`footnote-definition
       (org-footnote-goto-previous-reference (org-element-property :label context)))

      ((or `planning `timestamp)
       (org-follow-timestamp-link))

      ((or `table `table-row)
       (if (org-at-TBLFM-p)
           (org-table-calc-current-TBLFM)
         (ignore-errors
           (save-excursion
             (goto-char (org-element-property :contents-begin context))
             (org-call-with-arg 'org-table-recalculate (or arg t))))))

      (`table-cell
       (org-table-blank-field)
       (org-table-recalculate)
       (when (and (string-empty-p (string-trim (org-table-get-field)))
                  (bound-and-true-p evil-local-mode))
         (evil-change-state 'insert)))

      (`src-block
       (org-ctrl-c-ctrl-c))

      (`babel-call
       (org-babel-lob-execute-maybe))

      (`statistics-cookie
       (save-excursion (org-update-statistics-cookies nil)))

      (`inline-src-block
       (org-babel-execute-src-block))

      ((or `latex-fragment `latex-environment)
       (org-latex-preview))

      (`link
       (let* ((lineage (org-element-lineage context '(link) t))
              (path (org-element-property :path lineage)))
         (if (or (equal (org-element-property :type lineage) "img")
                 (and path (image-type-from-file-name path)))
             (+org--refresh-inline-images-in-subtree)
           (org-open-at-point))))

      ((guard (org-element-property :checkbox (org-element-lineage context '(item) t)))
       (let ((match (and (org-at-item-checkbox-p) (match-string 1))))
         (org-toggle-checkbox (if (equal match "[ ]") '(16)))))

      (_ (+org--refresh-inline-images-in-subtree)))))


;; I use this instead of `org-insert-item' or `org-insert-heading' which are too
;; opinionated and perform this simple task incorrectly (e.g. whitespace in the
;; wrong places).
;;;###autoload
(defun +org/insert-item-below (count)
  "Inserts a new heading, table cell or item below the current one."
  (interactive "p")
  (dotimes (_ count) (+org--insert-item 'below)))

;;
;; Hooks

;;;###autoload
(defun +org-update-cookies-h ()
  "Update counts in headlines (aka \"cookies\")."
  (when (and buffer-file-name (file-exists-p buffer-file-name))
    (let (org-hierarchical-todo-statistics)
      (call-interactively 'org-update-statistics-cookies))))

;;;###autoload
(defun +org-enable-auto-update-cookies-h ()
  "Update statistics cookies when saving or exiting insert mode (`evil-mode')."
  (when (bound-and-true-p evil-local-mode)
    (add-hook 'evil-insert-state-exit-hook #'+org-update-cookies-h nil t))
  (add-hook 'before-save-hook #'+org-update-cookies-h nil t))

;;;###autoload
(defun +org/remove-link ()
  "Unlink the text at point."
  (interactive)
  (unless (org-in-regexp org-link-bracket-re 1)
    (user-error "No link at point"))
  (save-excursion
    (let ((label (if (match-end 2)
                     (match-string-no-properties 2)
                   (org-link-unescape (match-string-no-properties 1)))))
      (delete-region (match-beginning 0) (match-end 0))
      (insert label))))



;; REVIEW These are all proof-of-concept. Refactor me!

;;;###autoload
(defun +org/refile-to-current-file (arg &optional file)
  "Refile current heading to elsewhere in the current buffer.
If prefix ARG, copy instead of move."
  (interactive "P")
  (let ((org-refile-targets `((,file :maxlevel . 10)))
        (org-refile-use-outline-path nil)
        (org-refile-keep arg)
        current-prefix-arg)
    (call-interactively #'org-refile)))

;;;###autoload
(defun +org/refile-to-file (arg file)
  "Refile current heading to a particular org file.
If prefix ARG, copy instead of move."
  (interactive
   (list current-prefix-arg
         (read-file-name "Select file to refile to: "
                         default-directory
                         (buffer-file-name (buffer-base-buffer))
                         t nil
                         (lambda (f) (string-match-p "\\.org$" f)))))
  (+org/refile-to-current-file arg file))

;;;###autoload
(defun +org/refile-to-other-window (arg)
  "Refile current heading to an org buffer visible in another window.
If prefix ARG, copy instead of move."
  (interactive "P")
  (let ((org-refile-keep arg)
        org-refile-targets
        current-prefix-arg)
    (dolist (win (delq (selected-window) (window-list)))
      (with-selected-window win
        (let ((file (buffer-file-name (buffer-base-buffer))))
          (and (eq major-mode 'org-mode)
               file
               (cl-pushnew (cons file (cons :maxlevel 10))
                           org-refile-targets)))))
    (call-interactively #'org-refile)))

;;;###autoload
(defun +org/refile-to-running-clock (arg)
  "Refile current heading to the currently clocked in task.
If prefix ARG, copy instead of move."
  (interactive "P")
  (unless (bound-and-true-p org-clock-current-task)
    (user-error "No active clock to refile to"))
  (let ((org-refile-keep arg))
    (org-refile 2)))

;;;###autoload
(defun +org/refile-to-last-location (arg)
  "Refile current heading to the last node you refiled to.
If prefix ARG, copy instead of move."
  (interactive "P")
  (or (assoc (plist-get org-bookmark-names-plist :last-refile)
             bookmark-alist)
      (user-error "No saved location to refile to"))
  (let ((org-refile-keep arg)
        (completing-read-function
         (lambda (_p _coll _pred _rm _ii _h default &rest _)
           default)))
    (org-refile)))

(with-eval-after-load 'consult
  (defun +my/retrieve-todo-entries ()
    (require 'consult-org)
    (consult--read
     (consult--with-increased-gc
       (-filter (lambda (item)
                  (not (member
                        (car (cdr (get-text-property 0 'consult-org--heading item)))
                        '("DONE" "CANCELED" "UNDONE"))))
                (consult-org--headings nil nil (list +org-capture-file-gtd +org-capture-file-routine)))) ;; Only retrieve entries from `gtd' and `routine'
     :prompt "Go to heading: "
     :category 'consult-org-heading
     :sort nil
     :require-match t
     :history '(:input consult-org--history)
     :narrow (consult-org--narrow)
     :state (consult--jump-state)
     :group
     (lambda (cand transform)
       (let ((name (buffer-name
                    (marker-buffer
                     (get-text-property 0 'org-marker cand)))))
         (if transform cand name)))
     :lookup (apply-partially #'consult--lookup-prop 'org-marker)))

  (defun consult-clock-in ()
    "Clock into an Org agenda heading."
    (interactive)
    (save-window-excursion
      (+my/retrieve-todo-entries)
      (org-clock-in)
      (save-all-buffers)))
  (consult-customize consult-clock-in :prompt "Clock in: ")

  (defun consult-mark-done ()
    "Clock into an Org agenda heading."
    (interactive)
    (save-window-excursion
      (+my/retrieve-todo-entries)
      (org-todo 'done)
      (save-all-buffers)))
  (consult-customize consult-mark-done :prompt "Mark done: ")

  )
;; OrgPac
(defvar +org-capture-file-gtd (concat +self/org-base-dir "gtd.org"))
(defvar +org-capture-file-idea (concat +self/org-base-dir "ideas.org"))
(defvar +org-capture-file-note (concat +self/org-base-dir "notes.org"))
(defvar +org-capture-file-someday (concat +self/org-base-dir "someday.org"))
(defvar +org-capture-file-diary (concat +self/org-base-dir "diary.org"))
(defvar +org-capture-file-routine (concat +self/org-base-dir "routine.org"))
(defvar +org-capture-file-proj (concat +self/org-base-dir "proj.org"))

(defconst +org-capture-file-done
  (expand-file-name "done.org"
                    (file-name-directory (expand-file-name +org-capture-file-gtd))))

(defvar +org-files (list +org-capture-file-gtd
                         +org-capture-file-someday
                         +org-capture-file-note
                         +org-capture-file-idea
                         +org-capture-file-diary
                         +org-capture-file-routine
                         +org-capture-file-proj))

(defconst +org-todo-keywords-for-agenda
  '("CANCELED" "DONE" "WAITING" "WIP" "PROJ" "TODO" "UNDONE")
  "TODO keywords in the order the agenda should offer them.

`org-agenda' rebuilds `org-todo-keywords-for-agenda' from the agenda
files, possibly in another order, and calfw only filters entries when
it is non-nil.  Seed it once so both start from the same list.")

(setq org-todo-keywords-for-agenda +org-todo-keywords-for-agenda)

;; The list also orders `C-u N org-todo-list'; put the preferred order back
;; after every rebuild, including `r' refreshes.
(defun +my/org-restore-agenda-todo-keywords (&rest _)
  "Restore the agenda keyword list after `org-agenda' rebuilt it."
  (setq org-todo-keywords-for-agenda +org-todo-keywords-for-agenda))

(advice-add 'org-agenda :after #'+my/org-restore-agenda-todo-keywords)

;; Select plans on the original task instead of copying TODO entries.
(defconst +my/org-plan-specs
  '((day   "%F"     "FOCUS_DAY"   "PLAN_DAYS")
    (week  "%G-W%V" "FOCUS_WEEK"  "PLAN_WEEKS")
    (month "%Y-%m"  "FOCUS_MONTH" "PLAN_MONTHS"))
  "Time format, focus property and history property of each plan period.")

(defun +my/org-plan-spec (period)
  "Return the plan specification for PERIOD."
  (or (assq period +my/org-plan-specs)
      (user-error "Unknown plan period: %s" period)))

(defun +my/org-plan-period (period &optional time)
  "Return the current PERIOD identifier for TIME, using ISO weeks."
  (format-time-string (nth 1 (+my/org-plan-spec period))
                      (or time (current-time))))

(defun +my/org-plan-property (period)
  "Return the property used to select a task for PERIOD."
  (nth 2 (+my/org-plan-spec period)))

(defun +my/org-plan-history-property (period)
  "Return the property retaining selected PERIOD identifiers."
  (nth 3 (+my/org-plan-spec period)))

(defun +my/org-plan-selections (period)
  "Read retained PERIOD selections and the current task's FOCUS value."
  (delete-dups
   (append (split-string
            (or (org-entry-get nil (+my/org-plan-history-property period)) "")
            "[ \t]+" t)
           (when-let* ((value (org-entry-get nil (+my/org-plan-property period))))
             (list value)))))

(defun +my/org-plan-sync-tag ()
  "Keep the local plan tag while this task has any recorded plan selection."
  (let* ((tags (org-get-tags nil t))
         (planned (cl-some #'+my/org-plan-selections '(day week month)))
         (updated (if planned
                      (if (member "plan" tags) tags (append tags '("plan")))
                    (remove "plan" tags))))
    (unless (equal tags updated)
      (org-set-tags updated))))

(defun +my/org-plan-match (period &optional time)
  "Build a PERIOD query for TIME, including retained selections.
Without TIME, use the current date each time the agenda is refreshed."
  (let ((value (+my/org-plan-period period time)))
    (format "%s=\"%s\"|%s={\\b%s\\b}"
            (+my/org-plan-property period) value
            (+my/org-plan-history-property period) (regexp-quote value))))

(defun +my/org-plan-current-files ()
  "Use daily agenda files and their archives for current plans.
Read the done.org history file only when viewing a past period."
  (let ((history-file (file-truename +org-capture-file-done)))
    (cl-remove-if
     (lambda (file)
       (or (not (file-exists-p file))
           (equal (file-truename file) history-file)))
     (delete-dups (org-agenda-files t t)))))

(defun +my/org-plan-history-files ()
  "Include agenda files, their archives, and the done.org history file."
  (cl-remove-if-not
   #'file-exists-p
   (delete-dups
    (append (+my/org-plan-current-files)
            (list +org-capture-file-done)))))

(defun +my/org-plan-protected-file-p (file)
  "Return non-nil when FILE is the existing diary.org or done.org."
  (and file
       (member (file-truename file)
               (mapcar #'file-truename
                       (list +org-capture-file-diary +org-capture-file-done)))))

(defun +my/org-plan-writable-task-p ()
  "Allow plan changes only on gtd.org tasks, preserving historical files."
  (or (not buffer-file-name)
      (and +org-capture-file-gtd
           (equal (file-truename buffer-file-name)
                  (file-truename +org-capture-file-gtd)))))

(defun +my/org-plan-entries (period &optional time)
  "Read PERIOD's tasks, including history only when TIME is supplied."
  (let ((org-agenda-files (if time (+my/org-plan-history-files)
                            (+my/org-plan-current-files)))
        (org-use-property-inheritance nil)
        entries)
    (org-map-entries
     (lambda ()
       (when-let* ((state (org-get-todo-state)))
         (push (list :title (org-link-display-format (org-get-heading t t t t))
                     :state state :closed (org-entry-get nil "CLOSED"))
               entries)))
     (+my/org-plan-match period time) 'agenda)
    (nreverse entries)))

(defun +my/org-plan-stats (entries)
  "Count DONE, open, UNDONE, and CANCELED entries separately."
  (let ((done 0) (open 0) (undone 0) (canceled 0))
    (dolist (entry entries)
      (pcase (plist-get entry :state)
        ("DONE" (cl-incf done))
        ("UNDONE" (cl-incf undone))
        ((or "CANCELED" "CANCELLED" "CANCEL") (cl-incf canceled))
        (_ (cl-incf open))))
    (let ((total (length entries)))
      (list :total total :done done :open open :undone undone :canceled canceled
            :percent (if (zerop total) 0 (/ (* 100 done) total))))))

(defun +my/org-plan-summary (entries)
  "Format completion progress for ENTRIES without counting cancellations as DONE."
  (let ((stats (+my/org-plan-stats entries)))
    (format "DONE %d/%d (%d%%) | Open %d | UNDONE %d | CANCELED %d"
            (plist-get stats :done) (plist-get stats :total)
            (plist-get stats :percent) (plist-get stats :open)
            (plist-get stats :undone) (plist-get stats :canceled))))

(defvar +my/org-plan-header-cache nil
  "Plan headers cached only while building one agenda series.")

(defun +my/org-plan-headers (&optional time)
  "Calculate day, week, and month progress for TIME in one file scan."
  (let* ((periods '(day week month))
         (org-agenda-files (if time (+my/org-plan-history-files)
                             (+my/org-plan-current-files)))
         (org-use-property-inheritance nil)
         (queries (mapcar (lambda (period)
                            (cons period (+my/org-plan-match period time)))
                          periods))
         (matchers (mapcar (lambda (query)
                             (cons (car query) (cdr (org-make-tags-matcher (cdr query)))))
                           queries))
         entries)
    (org-map-entries
     (lambda ()
       (when-let* ((state (org-get-todo-state)))
         (dolist (matcher matchers)
           (when (funcall (cdr matcher) state nil (org-reduced-level (org-current-level)))
             (push (list :state state) (alist-get (car matcher) entries))))))
     (mapconcat #'cdr queries "|") 'agenda)
    (mapcar (lambda (period)
              (cons period
                    (format "%s %s: %s"
                            (capitalize (symbol-name period)) (+my/org-plan-period period time)
                            (+my/org-plan-summary (alist-get period entries)))))
            periods)))

(defun +my/org-plan-cache-headers (fn &rest args)
  "Share plan progress within FN's agenda build; recalculate on every refresh."
  (let ((+my/org-plan-header-cache (make-hash-table :test #'equal)))
    (apply fn args)))

(defun +my/org-plan-header (period &optional time)
  "Show the selected PERIOD and its actual task completion counts."
  (if +my/org-plan-header-cache
      (alist-get period
                 (or (gethash time +my/org-plan-header-cache)
                     (puthash time (+my/org-plan-headers time) +my/org-plan-header-cache)))
    (format "%s %s: %s"
            (capitalize (symbol-name period)) (+my/org-plan-period period time)
            (+my/org-plan-summary (+my/org-plan-entries period time)))))

(defun +my/org-plan-review-start (months now)
  "Return the start date MONTHS before NOW, clamping month-end dates."
  (require 'calendar)
  (let* ((date (decode-time now))
         (day (decoded-time-day date))
         (month (decoded-time-month date))
         (year (decoded-time-year date)))
    (calendar-increment-month month year (- months))
    (encode-time 0 0 0 (min day (calendar-last-day-of-month month year)) month year)))

(defun +my/org-plan-review-date (period value)
  "Read a plan PERIOD's VALUE, an ISO week or an ISO date string."
  (condition-case nil
      (if (and (eq period 'week)
               (string-match "\\`\\([0-9]\\{4\\}\\)-W\\([0-9]\\{2\\}\\)\\'" value))
          (let ((year (string-to-number (match-string 1 value)))
                (week (string-to-number (match-string 2 value))))
            (require 'cal-iso)
            (pcase-let* ((`(,month ,day ,year)
                          (calendar-gregorian-from-absolute
                           (calendar-iso-to-absolute (list week 1 year))))
                         (time (encode-time 0 0 0 day month year)))
              (when (equal value (+my/org-plan-period 'week time)) time)))
        (when (string-match-p
               (if (eq period 'month) "\\`[0-9]\\{4\\}-[0-9]\\{2\\}\\'"
                 "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'") value)
          (let ((time (org-time-string-to-time
                       (concat "<" value (if (eq period 'month) "-01" "") ">"))))
            (when (equal value (format-time-string
                                (if (eq period 'month) "%Y-%m" "%F") time)) time))))
    (error nil)))

(defun +my/org-plan-review-records (start end)
  "Read Goals selected for periods overlapping START..END, without writing.
A shared ID or the same source entry counts once; ordinary closed tasks are
excluded."
  (let ((org-use-property-inheritance nil)
        (seen (make-hash-table :test #'equal))
        (first-month (format-time-string "%Y-%m" start))
        records)
    (org-map-entries
     (lambda ()
       (when-let* ((state (org-get-todo-state)))
         (let (selections plans)
           (dolist (period '(day week month))
             (dolist (value (+my/org-plan-selections period))
               (push (cons period value) selections)))
           (dolist (selection (delete-dups selections))
             (let* ((period (car selection))
                    (value (cdr selection))
                    (time (+my/org-plan-review-date period value)))
               (when time
                 (let* ((date (decode-time time))
                        (next (if (eq period 'month) (+my/org-plan-review-start -1 time)
                                (encode-time 0 0 0 (+ (decoded-time-day date)
                                                      (if (eq period 'week) 7 1))
                                             (decoded-time-month date) (decoded-time-year date))))
                        (month (format-time-string "%Y-%m" time)))
                   (when (and (time-less-p time end) (time-less-p start next)
                              (not (string-lessp month first-month)))
                     (push (list :period period :value value :time time :month month) plans))))))
           (when plans
             (let* ((key (or (org-entry-get nil "ID") (list (current-buffer) (point))))
                    (record (gethash key seen)))
               (if record
                   (plist-put record :plans (delete-dups (append (plist-get record :plans) plans)))
                 (setq record (list :state state :plans plans
                                    :title (org-link-display-format (org-get-heading t t t t))
                                    :marker (point-marker)))
                 (puthash key record seen)
                 (push record records)))))))
     nil 'agenda)
    (dolist (record records)
      (plist-put record :time
                 (apply #'max (mapcar (lambda (plan) (float-time (plist-get plan :time)))
                                      (plist-get record :plans)))))
    (cl-stable-sort
     records
     (lambda (a b)
       (if (time-equal-p (plist-get a :time) (plist-get b :time))
           (string-lessp (plist-get a :title) (plist-get b :title))
         (time-less-p (plist-get b :time) (plist-get a :time)))))))

(defun +my/org-plan-review-summary (records)
  "Show goal completion, including open goals, with semantic state colors."
  (let ((stats (+my/org-plan-stats records)))
    (if (zerop (plist-get stats :total))
        (propertize "无 Goals" 'face 'shadow)
      (concat (propertize (format "✓ 完成 %d/%d（%d%%）"
                                  (plist-get stats :done) (plist-get stats :total)
                                  (plist-get stats :percent)) 'face 'success)
              "  " (propertize (format "○ 待完成 %d" (plist-get stats :open)) 'face 'warning)
              "  " (propertize (format "× 未达成 %d" (plist-get stats :undone)) 'face 'error)
              "  " (propertize (format "− 取消 %d" (plist-get stats :canceled)) 'face 'shadow)))))

(defun +my/org-plan-review-insert-month (month records)
  "Insert MONTH's summary and foldable state groups for sorted RECORDS."
  (insert (propertize (format "* %s    " month)
                      'face '(:inherit font-lock-keyword-face :weight bold))
          (+my/org-plan-review-summary records) "\n")
  (when records
    (dolist (period '(month week day))
      (insert (format "  %s  " (pcase period ('month "月 Goals") ('week "周 Goals") ('day "日 Goals")))
              (+my/org-plan-review-summary
               (cl-remove-if-not
                (lambda (record) (cl-find period (plist-get record :plans)
                                          :key (lambda (plan) (plist-get plan :period)))) records))
              "\n")))
  (dolist (group '(("○ 待完成" warning :open) ("× 未达成" error "UNDONE")
                   ("✓ 已完成" success "DONE")
                   ("− 已取消" shadow "CANCELED" "CANCELLED" "CANCEL")))
    (let ((tasks (cl-remove-if-not
                  (lambda (record)
                    (if (eq (nth 2 group) :open)
                        (not (member (plist-get record :state)
                                     '("DONE" "UNDONE" "CANCELED" "CANCELLED" "CANCEL")))
                      (member (plist-get record :state) (cddr group))))
                  records)))
      (when tasks
        (insert (propertize (format "** %s（%d）\n" (car group) (length tasks))
                            'face (list :inherit (cadr group) :weight 'bold)))
        (dolist (record tasks)
          (let ((marker (plist-get record :marker)))
            (insert (propertize
                     (concat (propertize
                              (format "  %s [%s] "
                                      (format-time-string "%m-%d" (plist-get record :time))
                                      (mapconcat (lambda (period)
                                                   (pcase period ('month "月") ('week "周") ('day "日")))
                                                 (cl-remove-if-not
                                                  (lambda (period)
                                                    (cl-find period (plist-get record :plans)
                                                             :key (lambda (plan) (plist-get plan :period))))
                                                  '(month week day)) "/"))
                              'face 'shadow)
                             (propertize (plist-get record :title) 'face (cadr group))
                             "\n")
                     'org-marker marker 'org-hd-marker marker
                     'todo-state (plist-get record :state) 'type "tags"
                     'mouse-face 'highlight 'help-echo "RET 跳转原任务"))))))))

(defun +my/org-plan-review-toggle ()
  "Expand or collapse the review month or state group at point."
  (interactive)
  (when-let* ((month (org-get-at-bol 'org-plan-review-month)))
    (goto-char (point-min))
    (re-search-forward (concat "^\\* " (regexp-quote month) "[ \t]")))
  (outline-back-to-heading t)
  (if (outline-invisible-p (line-end-position))
      (outline-show-subtree)
    (outline-hide-subtree)))

(defun +my/org-plan-review-open ()
  "Visit the original task, or toggle the review heading at point."
  (interactive)
  (if (org-get-at-bol 'org-marker)
      (org-agenda-switch-to)
    (+my/org-plan-review-toggle)))

(defun +my/org-plan-history (&optional now)
  "Review Goals by their planned periods.
Read the done.org history archive only on demand.  NOW is the reference date
for tests or programmatic use; interactive use never prompts for a period or
date."
  (interactive)
  (require 'org-agenda)
  (require 'outline)
  (let* ((reference now)
         (now (or now (current-time)))
         (year-start (+my/org-plan-review-start 12 now))
         (date (decode-time now))
         (month-start (encode-time 0 0 0 1 (decoded-time-month date) (decoded-time-year date)))
         (previous-start (+my/org-plan-review-start 1 month-start))
         (end (encode-time 0 0 0 (1+ (decoded-time-day date))
                           (decoded-time-month date) (decoded-time-year date)))
         (org-agenda-files (+my/org-plan-history-files))
         (records (+my/org-plan-review-records year-start end))
         (groups (make-hash-table :test #'equal))
         (first-month (concat (format-time-string "%Y-%m" year-start) "-01"))
         (cursor month-start)
         (buffer (get-buffer-create org-agenda-buffer-name)))
    (dolist (record records)
      (dolist (month (delete-dups (mapcar (lambda (plan) (plist-get plan :month))
                                          (plist-get record :plans))))
        (let* ((copy (copy-sequence record))
               (plans (cl-remove-if-not (lambda (plan) (equal (plist-get plan :month) month))
                                        (plist-get record :plans))))
          (plist-put copy :plans plans)
          (plist-put copy :time (apply #'max (mapcar (lambda (plan) (float-time (plist-get plan :time))) plans)))
          (push copy (gethash month groups)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (remove-overlays)
        (erase-buffer)
        (org-agenda-mode)
        (setq-local org-agenda-this-buffer-name (buffer-name)
                    org-agenda-type 'tags
                    truncate-lines t
                    outline-regexp "^\\(\\*+\\) "
                    outline-level (lambda () (length (match-string 1))))
        (insert (propertize (format "Goals 复盘  截至 %s\n\n" (format-time-string "%F" now))
                            'face '(:inherit org-agenda-structure :height 1.15 :weight bold)))
        (insert (propertize
                 (format "%s  %s — %s\n  %s\n\n"
                         (propertize "这个月" 'face '(:inherit font-lock-keyword-face :weight bold))
                         (format-time-string "%F" month-start) (format-time-string "%F" now)
                         (+my/org-plan-review-summary (gethash (format-time-string "%Y-%m" month-start) groups)))
                 'org-plan-review-month (format-time-string "%Y-%m" month-start))
                (propertize
                 (format "%s  %s — %s\n  %s\n\n"
                         (propertize "上个月" 'face '(:inherit font-lock-keyword-face :weight bold))
                         (format-time-string "%F" previous-start)
                         (format-time-string "%F" (time-subtract month-start 1))
                         (+my/org-plan-review-summary (gethash (format-time-string "%Y-%m" previous-start) groups)))
                 'org-plan-review-month (format-time-string "%Y-%m" previous-start))
                (format "%s  %s — %s\n  %s\n\n"
                        (propertize "过去一年" 'face '(:inherit font-lock-keyword-face :weight bold))
                        (format-time-string "%F" year-start) (format-time-string "%F" now)
                        (+my/org-plan-review-summary records))
                "TAB / RET 展开月份或状态组；任务上 RET 跳转；r 刷新。\n\n")
        (while (not (string-lessp (format-time-string "%F" cursor) first-month))
          (let ((month (format-time-string "%Y-%m" cursor)))
            (+my/org-plan-review-insert-month
             month (cl-stable-sort
                    (gethash month groups)
                    (lambda (a b)
                      (if (= (plist-get a :time) (plist-get b :time))
                          (string-lessp (plist-get a :title) (plist-get b :title))
                        (> (plist-get a :time) (plist-get b :time)))))))
          (setq cursor (+my/org-plan-review-start 1 cursor)))
        (let ((redo (list '+my/org-plan-history (list 'quote reference))))
          (setq-local org-agenda-redo-command redo)
          (put-text-property (point-min) (point-max) 'org-series-redo-cmd redo))
        (use-local-map (copy-keymap (current-local-map)))
        (dolist (binding '(("TAB" . +my/org-plan-review-toggle)
                           ("<tab>" . +my/org-plan-review-toggle)
                           ("RET" . +my/org-plan-review-open)
                           ("<return>" . +my/org-plan-review-open)
                           ("r" . org-agenda-redo)))
          (local-set-key (kbd (car binding)) (cdr binding))
          (when (fboundp 'evil-define-key*)
            (evil-define-key* '(motion normal) (current-local-map)
              (kbd (car binding)) (cdr binding))))
        (when (fboundp 'evil-normalize-keymaps)
          (evil-normalize-keymaps))
        (outline-minor-mode 1)
        (goto-char (point-min))
        (outline-hide-sublevels 1)
        (setq buffer-read-only t)
        (set-buffer-modified-p nil)))
    (pop-to-buffer-same-window buffer)))

(defun +my/org-plan-toggle (period)
  "Toggle the task at point in the current PERIOD plan.
In an agenda, operate on bulk-marked tasks when there are any.
If every selected task is already in this plan, remove them all;
otherwise add them all.  Task states and scheduling stay independent."
  (require 'org)
  (require 'org-agenda)
  (let* ((agenda (derived-mode-p 'org-agenda-mode))
         (property (+my/org-plan-property period))
         (value (+my/org-plan-period period))
         (markers
          (cond
           (agenda
            (or (copy-sequence org-agenda-bulk-marked-entries)
                (list (org-get-at-bol 'org-hd-marker))))
           ((derived-mode-p 'org-mode)
            (list (save-excursion
                    (org-back-to-heading t)
                    (point-marker))))
           (t (user-error "Select a task in Org or an agenda"))))
         buffers remove)
    (setq markers (cl-remove-duplicates markers :test #'equal))
    ;; Validate the whole selection before changing any task.
    (dolist (marker markers)
      (unless (and (markerp marker) (marker-buffer marker))
        (user-error "No task at point, or the marked task is unavailable"))
      (org-with-point-at marker
        (unless (and (derived-mode-p 'org-mode)
                     (org-at-heading-p) (org-get-todo-state))
          (user-error "Only TODO entries can be selected for a plan"))
        (unless (+my/org-plan-writable-task-p)
          (user-error "Plan tasks in gtd.org; other files stay unchanged"))
        (barf-if-buffer-read-only)))
    (setq remove
          (cl-every
           (lambda (marker)
             (org-with-point-at marker
               (member value (+my/org-plan-selections period))))
           markers))
    (dolist (marker markers)
      (org-with-point-at marker
        (let* ((history-property (+my/org-plan-history-property period))
               (selections (+my/org-plan-selections period)))
          (if remove
              (progn
                (setq selections (delete value selections))
                (when (equal (org-entry-get nil property) value)
                  (org-entry-delete nil property)))
            (cl-pushnew value selections :test #'equal)
            (org-entry-put nil property value))
          (if selections
              (org-entry-put nil history-property
                             (mapconcat #'identity (sort selections #'string<) " "))
            (org-entry-delete nil history-property))
          (+my/org-plan-sync-tag))
        (cl-pushnew (current-buffer) buffers)))
    (dolist (buffer buffers)
      (with-current-buffer buffer
        (when buffer-file-name (save-buffer))))
    (when agenda
      (org-agenda-bulk-unmark-all)
      (org-agenda-redo t))
    (message "%s %d task(s) %s plan %s"
             (if remove "Removed" "Added") (length markers)
             (if remove "from" "to") value)))

(defun +my/org-plan-toggle-day ()
  "Toggle selected tasks in today's plan."
  (interactive)
  (+my/org-plan-toggle 'day))

(defun +my/org-plan-toggle-week ()
  "Toggle selected tasks in this week's plan."
  (interactive)
  (+my/org-plan-toggle 'week))

(defun +my/org-plan-toggle-month ()
  "Toggle selected tasks in this month's plan."
  (interactive)
  (+my/org-plan-toggle 'month))

(defun my/org-skip-fold-end ()
  "Keep normal-state TAB on a closing delimiter from jumping to its opener."
  (and (evil-normal-state-p)
       (not current-prefix-arg)
       (let ((case-fold-search t))
         (org-match-line (rx (* blank) (or ":end:" "#+end:" "#+end_"))))))

(use-package org
  :ensure nil
  :commands (+my/open-org-agenda)
  :hook ((org-mode . org-indent-mode)
         (org-cycle-tab-first . my/org-skip-fold-end)
         (org-mode . +org-enable-auto-update-cookies-h)
         (org-mode . (lambda () (show-paren-local-mode -1) (eldoc-mode -1))))
  :bind (:map org-mode-map
              ([tab] . org-cycle)
              ("C-c s" . my-org-insert-sub-task))
  :init
  (setq
   org-id-link-to-org-use-id t
   org-cycle-global-at-bob nil
   org-src-window-setup 'current-window
   org-element-use-cache t
   org-src-preserve-indentation nil
   org-edit-src-content-indentation 0
   org-capture-bookmark nil
   org-log-done 'time
   org-hide-emphasis-markers t
   org-export-backends (quote (html icalendar latex md))
   org-use-speed-commands t
   org-confirm-babel-evaluate 'nil
   org-directory (expand-file-name +self/org-base-dir)
   org-ellipsis " ▼ "
   org-babel-python-command "python3"

   org-indirect-buffer-display 'current-window
   ;; org-eldoc-breadcrumb-separator " → "
   org-enforce-todo-dependencies t
   org-entities-user
   '(("flat"  "\\flat" nil "" "" "266D" "♭")
     ("sharp" "\\sharp" nil "" "" "266F" "♯"))
   org-fontify-done-headline t
   org-fontify-quote-and-verse-blocks t
   org-fontify-whole-heading-line t
   org-footnote-auto-label 'plain
   org-hide-leading-stars t
   org-hide-leading-stars-before-indent-mode t
   org-image-actual-width nil
   org-list-description-max-indent 4
   org-priority-faces
   '((?A . error)
     (?B . warning)
     (?C . success))
   org-startup-indented t
   org-use-sub-superscripts '{}
   )

  :config
  (require 'org-id)
  (setq org-modules '(org-habit))
  (setq org-habit-graph-column 60)

  ;; babel
  (defun my/org-babel-execute-src-block (&optional _arg info _params)
    "Load the current Org Babel language on demand."
    (let* ((lang (downcase (or (nth 0 info) "")))
           (sym (cond
                 ((member lang '("c" "cpp" "c++"))
                  'C)
                 ((member lang '("sh" "shell" "bash" "zsh" "fish" "dash" "ksh" "mksh" "ash" "csh"))
                  'shell)
                 ((string-prefix-p "jupyter" lang)
                  'jupyter)
                 (t
                  (intern lang))))
           (backup-languages org-babel-load-languages)
           (pair (assoc sym backup-languages)))
      (unwind-protect
          (org-babel-do-load-languages
           'org-babel-load-languages
           (list (cons sym t)))
        (setq-default org-babel-load-languages
                      (if pair
                          backup-languages
                        (append (list (cons sym t)) backup-languages))))))
  (advice-add 'org-babel-execute-src-block :before #'my/org-babel-execute-src-block )

  ;; ui
  ;; (set-face-attribute 'org-table nil :family "Sarasa Mono SC" :weight 'semi-bold)
  (setq org-format-latex-options (plist-put org-format-latex-options :scale 2.0))
  (add-hook 'org-capture-mode-hook #'evil-insert-state)

  (custom-set-faces
   '(org-agenda-done ((t (:strike-through t :foreground "#857f8f"))))
   '(org-done ((t (:strike-through t :foreground "gray"))))
   '(org-headline-done ((t (:strike-through t :foreground "gray")))))

  (defface org-checkbox-done-text
    '((t (:strike-through t)))
    "Face for the text part of a checked org-mode checkbox.")
  (font-lock-add-keywords
   'org-mode
   `(("^[ \t]*\\(?:[-+*]\\|[0-9]+[).]\\)[ \t]+\\(\\(?:\\[@\\(?:start:\\)?[0-9]+\\][ \t]*\\)?\\[\\(?:X\\|\\([0-9]+\\)/\\2\\)\\][^\n]*\n\\)"
      1 'org-checkbox-done-text prepend))
   'append)

  ;; log
  (setq org-log-into-drawer "LOGBOOK")

  ;; misc
  (setq org-refile-use-outline-path 'file)
  (setq org-refile-targets '((+org-capture-file-gtd :level . 3)
                             (+org-capture-file-someday :level . 3)))
  (setq org-tag-alist '(("academic" . ?a) ("personal" . ?p) ("emacs" . ?e) ("work" . ?w) ("company" . ?c) ("habit" . ?h) ("joy" . ?j) ("computer" . ?C) ("program" . ?P) ("home" . ?H) ("plan" . ?l)))
  (setq org-capture-templates
        '(("t" "Todo" entry
           (file +org-capture-file-gtd)
           "* TODO %i%? \n:LOGBOOK: \n:CREATED: %U \n:END:" :prepend t :kill-buffer t)
          ("w" "Watting for" entry
           (file +org-capture-file-gtd)
           "* WAITING %?\n%i" :prepend t :kill-buffer t)
          ("n" "Note" entry
           (file+headline +org-capture-file-note "Notes")
           "* %u %?\n%i" :prepend t :kill-buffer t)
          ("s" "Someday maybe" entry
           (file +org-capture-file-someday)
           "* %?\n%i" :prepend t :kill-buffer t)
          ("i" "Idea" entry
           (file+headline +org-capture-file-idea "Ideas")
           "* %u %?\n%i" :prepend t :kill-buffer t)
          ("p" "Planned task")
          ("pd" "Today" entry
           (file +org-capture-file-gtd)
           "* TODO %? :plan:\n:PROPERTIES:\n:FOCUS_DAY: %(+my/org-plan-period 'day)\n:CREATED: %U\n:END:\n"
           :prepend t :empty-lines 1)
          ("pw" "This week" entry
           (file +org-capture-file-gtd)
           "* TODO %? :plan:\n:PROPERTIES:\n:FOCUS_WEEK: %(+my/org-plan-period 'week)\n:CREATED: %U\n:END:\n"
           :prepend t :empty-lines 1)
          ("pm" "This month" entry
           (file +org-capture-file-gtd)
           "* TODO %? :plan:\n:PROPERTIES:\n:FOCUS_MONTH: %(+my/org-plan-period 'month)\n:CREATED: %U\n:END:\n"
           :prepend t :empty-lines 1)
          ))
  (setq org-todo-keywords
        '((sequence
           "TODO(t)"  ; A task that needs doing & is ready to do
           "PROJ(p)"  ; An ongoing project that cannot be completed in one step
           "WIP(i)"  ; A task that is in progress
           "WAITING(w)"  ; Something is holding up this task; or it is paused
           "|"
           "DONE(d)"  ; Task successfully completed
           "UNDONE(u)"  ; Task is not completed
           "CANCELED(c)") ; Task was cancelled, aborted or is no longer applicable
          ))

  ;; https://emacs-china.org/t/topic/2119/15
  (defun my--diary-chinese-anniversary (lunar-month lunar-day &optional year mark)
    (require 'cal-china)
    (if year
        (let* ((d-date (diary-make-date lunar-month lunar-day year))
               (a-date (calendar-absolute-from-gregorian d-date))
               (c-date (calendar-chinese-from-absolute a-date))
               (cycle (car c-date))
               (yy (cadr c-date))
               (y (+ (* 100 cycle) yy)))
          (diary-chinese-anniversary lunar-month lunar-day y mark))
      (diary-chinese-anniversary lunar-month lunar-day year mark)))

  ;; binding
  (with-eval-after-load 'general
    (general-define-key :states '(normal insert)
                        :keymaps 'org-mode-map
                        "C-<return>" #'+org/insert-item-below
                        "C-S-<return>" 'org-insert-subheading)
    (define-key org-src-mode-map (kbd "C-c C-c") 'org-edit-src-exit)
    (general-define-key :states '(normal)
                        :keymaps 'org-src-mode-map
                        ", '" 'org-edit-src-exit)
    (general-define-key :states '(normal)
                        :keymaps 'org-mode-map
                        "<tab>" 'org-cycle
                        "TAB" 'org-cycle
                        "za" 'org-cycle
                        "zc" 'org-fold-hide-subtree
                        "zo" 'org-fold-show-subtree
                        "zM" 'org-overview
                        "zR" 'org-fold-show-all
                        "<return>" #'+org/dwim-at-point
                        )
    (local-leader-def
      :keymaps 'org-mode-map
      "'" 'org-edit-special
      "*" 'org-ctrl-c-star
      "+" 'org-ctrl-c-minus
      "," 'org-switchb
      ;; "." 'org-goto

      "." 'consult-org-heading

      "A" 'org-archive-subtree
      "e" 'org-export-dispatch
      "f" 'org-set-property
      "I" 'org-toggle-inline-images
      "q" 'org-set-tags-command
      "t" 'org-todo
      "T" 'org-todo-list
      "x" 'org-toggle-checkbox

      "a" '(:wk "attackments")
      "aa" 'org-attach
      "ad" 'org-attach-delete-one
      "aD" 'org-attach-delete-all
      "an" 'org-attach-new
      "ao" 'org-attach-open
      "aO" 'org-attach-open-in-emacs
      "ar" 'org-attach-reveal
      "aR" 'org-attach-reveal-in-emacs
      "au" 'org-attach-url
      "as" 'org-attach-set-directory
      "aS" 'org-attach-sync

      "b"  '(:wk "tables")
      "b-" 'org-table-insert-hline
      "ba" 'org-table-align
      "bb" 'org-table-blank-field
      "bc" 'org-table-create-or-convert-from-region
      "be" 'org-table-edit-field
      "bf" 'org-table-edit-formulas
      "bh" 'org-table-field-info
      "bs" 'org-table-sort-lines
      "br" 'org-table-recalculate
      "bR" 'org-table-recalculate-buffer-tables
      "bd" '(:wk "delete")
      "bdc" 'org-table-delete-column
      "bdr" 'org-table-kill-row
      "bi" '(:wk "insert")
      "bic" 'org-table-insert-column
      "bih" 'org-table-insert-hline
      "bir" 'org-table-insert-row
      "biH" 'org-table-hline-and-move
      "bt" '("toggle")
      "btf" 'org-table-toggle-formula-debugger
      "bto" 'org-table-toggle-coordinate-overlays

      "c" '(:wk "clock")
      "cc" 'org-clock-cancel
      "cd" 'org-clock-mark-default-task
      "ce" 'org-clock-modify-effort-estimate
      "cE" 'org-set-effort
      "cg" 'org-clock-goto
      "ci" 'org-clock-in
      "cI" 'org-clock-in-last
      "co" 'org-clock-out
      "cr" 'org-resolve-clocks
      "cR" 'org-clock-report
      "ct" 'org-evaluate-time-range
      "c=" 'org-clock-timestamps-up
      "c-" 'org-clock-timestamps-down

      "d" '(:wk "date/deadline")
      "dd" 'org-deadline
      "ds" 'org-schedule
      ;; "dt" 'org-time-stamp
      "dt" '(lambda () (interactive) (when (eq evil-state 'normal) (evil-append 1)) (call-interactively 'org-time-stamp))
      "dT" 'org-time-stamp-inactive
      "dp" 'org-timestamp-up
      "dn" 'org-timestamp-down

      "D" '(+my-org/mark-done :wk "Archive to diary")

      "v" '(:wk "plan")
      "vd" '(+my/org-plan-toggle-day :wk "Today (toggle)")
      "vw" '(+my/org-plan-toggle-week :wk "This week (toggle)")
      "vm" '(+my/org-plan-toggle-month :wk "This month (toggle)")
      "vh" '(+my/org-plan-history :wk "Review month/year")

      "g" '(:wk "goto")
      "gc" 'org-clock-goto
      "gi" 'org-id-goto
      "gr" 'org-refile-goto-last-stored
      "gx" 'org-capture-goto-last-stored

      "l" '(:wk "links")
      "lc" 'org-cliplink
      "ld" '+org/remove-link
      "li" 'org-id-store-link
      "ll" 'org-insert-link
      "lL" 'org-insert-all-links
      "ls" 'org-store-link
      "lS" 'org-insert-last-stored-link
      "lt" 'org-toggle-link-display

      "P" '(:wk "publish")
      "Pa" 'org-publish-all
      "Pf" 'org-publish-current-file
      "Pp" 'org-publish
      "PP" 'org-publish-current-project
      "Ps" 'org-publish-sitemap

      "r" '(:wk "refile")
      "r." '+org/refile-to-current-file
      "rc" '+org/refile-to-running-clock
      "rl" '+org/refile-to-last-location
      "rf" '+org/refile-to-file
      "ro" '+org/refile-to-other-window
      "rr" 'org-refile

      "s" '(:wk "tree/subtree")
      "sa" 'org-toggle-archive-tag
      "sb" 'org-tree-to-indirect-buffer
      "sd" 'org-cut-subtree
      "sh" 'org-promote-subtree
      "sj" 'org-move-subtree-down
      "sk" 'org-move-subtree-up
      "sl" 'org-demote-subtree
      "sn" 'org-narrow-to-subtree
      "sr" 'org-refile
      "ss" 'org-sparse-tree
      "sA" 'org-archive-subtree
      "sN" 'widen
      "sS" 'org-sort

      "p" '(:wk "priority")
      "pd" 'org-priority-down
      "pp" 'org-priority
      "pu" 'org-priority-up

      "z" '(:wk "Download")
      "zc" 'org-download-clipboard
      "zd" 'org-download-delete
      "zi" 'org-download-image
      "zy" 'org-download-yank
      "ze" 'org-download-edit
      "zr" 'org-download-rename-at-point
      "zR" 'org-download-rename-last-file
      "zs" 'org-download-screenshot
      )

    )

  (defun my/org-sort-entries ()
    (interactive)
    (org-sort-entries
     nil ?f
     (lambda ()
       (let* ((todo (org-entry-get (point) "TODO"))
              (done-p (if (member todo org-done-keywords) 1 0))
              (todo-int
               (or (cl-loop for seq in org-todo-keywords
                            thereis
                            (cl-position
                             todo
                             (mapcar (lambda (x)
                                       (car (split-string x "(")))
                                     (cdr seq))
                             :test #'equal))
                   (apply #'max (mapcar #'length org-todo-keywords))))
              (priority (org-entry-get (point) "PRIORITY"))
              (priority-int (if priority
                                (string-to-char priority)
                              org-default-priority))
              (timestamp (or (org-entry-get (point) "SCHEDULED")
                             (org-entry-get (point) "DEADLINE")
                             "<2100-12-31>")))
         (format "%d %03d %03d %s"
                 done-p priority-int todo-int timestamp)))))

  (defvar-local my/org-auto-sort nil)
  (put 'my/org-auto-sort 'safe-local-variable #'booleanp)

  (defvar-local my/org--was-visible nil)
  (defvar-local my/org--pending-sort nil)

  ;; `org-sort-entries' reorders text with `sort-subr', which invalidates
  ;; every position and marker pointing into the sorted region -- point
  ;; included.  So the position an agenda jump (or a bookmark, or the mark
  ;; ring) recorded no longer designates the same entry once the sort has
  ;; run.  Remember the entry at point by identity and jump back to it
  ;; after sorting.
  (defun my/org--entry-at-point ()
    "Return an identity for the entry containing point, or nil.
The identity is the entry's ID when it has one, else its outline path,
else the plain text of its subtree (which is what locates headings that
are not unique in the file)."
    (save-excursion
      (when (ignore-errors (org-back-to-heading t))
        (list (org-entry-get nil "ID")
              (org-get-outline-path t)
              (buffer-substring-no-properties (point) (org-end-of-subtree t))))))

  (defun my/org--goto-entry (entry)
    "Move point back to ENTRY, an identity from `my/org--entry-at-point'.
Reveal the entry and return non-nil if it could be located."
    (save-restriction
      (widen)
      (let ((pos (or (and (car entry) (org-find-entry-with-id (car entry)))
                     ;; Errors out when the heading is missing or not unique.
                     (and (cadr entry)
                          (ignore-errors (org-find-olp (cadr entry) t)))
                     (and (caddr entry)
                          (save-excursion
                            (goto-char (point-min))
                            (when (search-forward (caddr entry) nil t)
                              (- (point) (length (caddr entry)))))))))
        (when pos
          (goto-char pos)
          (org-fold-show-context 'agenda)
          t))))

  (defun my/org--sort-buffer ()
    "Sort the whole buffer, leaving point on the entry it is on."
    ;; Align first so that the entry identity below matches the text as it
    ;; will be after sorting.
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (org-align-tags t)))
    (let ((entry (my/org--entry-at-point)))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (my/org-sort-entries)
          (org-overview)))
      (when entry
        (my/org--goto-entry entry))))

  (defun my/org--sort-when-idle (buf)
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (setq my/org--pending-sort nil)
        (when (and my/org-auto-sort
                   (get-buffer-window buf 'visible)
                   (not (cl-some
                         (lambda (b)
                           (with-current-buffer b
                             (bound-and-true-p org-capture-mode)))
                         (buffer-list))))
          (my/org--sort-buffer)
          (when (buffer-modified-p)
            (save-buffer))))))

  (defun my/org--track-visibility (_frame)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (and my/org-auto-sort
                   (not (buffer-base-buffer buf)))
          (let ((visible (and (get-buffer-window buf 'visible) t)))
            (when (and visible
                       (not my/org--was-visible)
                       (not my/org--pending-sort))
              (setq my/org--pending-sort
                    (run-with-idle-timer
                     0 nil #'my/org--sort-when-idle buf)))
            (setq my/org--was-visible visible))))))

  (add-hook 'window-buffer-change-functions #'my/org--track-visibility)

  ;; functions
;;;###autoload
  (defun +my/open-org-agenda ()
    "open org agenda in left window"
    (interactive)
    (org-agenda nil "p"))

  ;; inherit schedule time from parent
  (defun my-org-insert-sub-task ()
    (interactive)
    (let ((parent-schedule (org-get-scheduled-time nil)))
      (org-goto-sibling)
      (org-insert-todo-subheading t)
      (when parent-schedule
        (org-schedule nil parent-schedule))))


;;;###autoload
  (defun org-clock-merge (arg)
    "Merge the org CLOCK line with the next CLOCK line.

Requires that the time ranges in two lines overlap, i.e. the
start time of the first line and the second time of the second
line are identical.

If the testing fails, move the cursor one line down.

Universal argument ARG overrides the test and merges
the lines even if the ranges do not overlap."

    (interactive "P")
    (let* ((org-clock-regexp (concat "CLOCK: " org-ts-regexp3 "--" org-ts-regexp3))
           (first-line-start (line-beginning-position))
           (first-line (buffer-substring
                        (line-beginning-position) (line-end-position)))
           (first-line-t1 (if (string-match org-clock-regexp first-line)
                              (match-string 1 first-line)
                            (progn
                              (forward-line)
                              (user-error "The first line must have a valid CLOCK range"))))
           (first-line-t2 (match-string 9 first-line))
           (second-line (progn
                          (forward-line)
                          (buffer-substring
                           (line-beginning-position) (line-end-position))))
           (second-line-t1 (if (string-match org-clock-regexp second-line)
                               (match-string 1 second-line)
                             (user-error "The second line must have a valid CLOCK range")))
           (second-line-t2 (match-string 9 second-line)))

      ;; check if lines should be merged
      (unless (or arg (equal first-line-t1 second-line-t2))
        (user-error "Clock ranges not continuous. Override with universal argument"))

      ;; remove the two lines
      (delete-region first-line-start (line-end-position))
      ;; indent
      (org-cycle)
      ;; insert new time range
      (insert (concat "CLOCK: [" second-line-t1 "]--[" first-line-t2 "]"))
      ;; generate duration
      (org-ctrl-c-ctrl-c)))


  (defun my/org-add-id-if-scheduled-or-deadline ()
    "Add ID to the current entry if it has SCHEDULED or DEADLINE."
    (when (or (org-entry-get nil "SCHEDULED")
              (org-entry-get nil "DEADLINE"))
      (org-id-get-create)))

  (add-hook 'org-capture-prepare-finalize-hook 'my/org-add-id-if-scheduled-or-deadline)

  (defun my/org-add-ids-to-headlines-in-file ()
    "Add ID properties to all headlines in the current file which
        have scheduled or deadline and do not already have an ID."
    (interactive)
    (org-map-entries
     (lambda ()
       (when (or (org-entry-get nil "SCHEDULED")
                 (org-entry-get nil "DEADLINE"))
         (org-id-get-create)))))

  (add-hook 'org-mode-hook
            (lambda ()
              (add-hook 'before-save-hook 'my/org-add-ids-to-headlines-in-file nil 'local)))
  )
;; ;; -OrgPac

(use-package org-agenda
  :ensure nil
  :after org
  ;; :bind
  ;; (:map org-agenda-mode-map
  ;;       ("q" . winner-undo))
  :init
  (setq org-agenda-files (list +org-capture-file-gtd
                               +org-capture-file-diary
                               +org-capture-file-routine)

        ;; org-agenda-window-setup 'only-window
        org-agenda-window-setup 'current-window
        org-agenda-block-separator ?-
        org-agenda-span 3
        org-agenda-start-with-log-mode t
        org-agenda-start-with-clockreport-mode nil
        org-agenda-start-on-weekday 1
        org-agenda-todo-ignore-scheduled 'future
        org-deadline-warning-days 60
        org-agenda-sorting-strategy
        '((agenda habit-down time-up todo-state-down timestamp-up priority-down category-keep)
          (todo priority-down category-keep) (tags priority-down category-keep)
          (search category-keep))
        )
  :config

  (advice-add 'org-agenda-run-series :around #'+my/org-plan-cache-headers)

  (defvar my/org-habit-show-graphs-everywhere t
    "If non-nil, show habit graphs in all types of agenda buffers.

Normally, habits display consistency graphs only in
\"agenda\"-type agenda buffers, not in other types of agenda
buffers.  Set this variable to any non-nil variable to show
consistency graphs in all Org mode agendas.")

  (defun my/org-agenda-mark-habits ()
    "Mark all habits in current agenda for graph display.

This function enforces `my/org-habit-show-graphs-everywhere' by
marking all habits in the current agenda as such.  When run just
before `org-agenda-finalize' (such as by advice; unfortunately,
`org-agenda-finalize-hook' is run too late), this has the effect
of displaying consistency graphs for these habits.

When `my/org-habit-show-graphs-everywhere' is nil, this function
has no effect."
    (when (and my/org-habit-show-graphs-everywhere
               (not (get-text-property (point) 'org-series)))
      (let ((cursor (point))
            item data)
        (while (setq cursor (next-single-property-change cursor 'org-marker))
          (setq item (get-text-property cursor 'org-marker))
          (when (and item (org-is-habit-p item))
            (with-current-buffer (marker-buffer item)
              (setq data (org-habit-parse-todo item)))
            (put-text-property cursor
                               (next-single-property-change cursor 'org-marker)
                               'org-habit-p data))))))

  (advice-add #'org-agenda-finalize :before #'my/org-agenda-mark-habits)

  (plist-put org-agenda-clockreport-parameter-plist :maxlevel 3)
  (setq org-agenda-custom-commands
        `(("p" "Plans"
           (,@(mapcar
               (lambda (period)
                 `(tags (+my/org-plan-match ',period)
                        ((org-agenda-files (+my/org-plan-current-files))
                         (org-agenda-overriding-header (+my/org-plan-header ',period))
                         (org-use-property-inheritance nil)
                         (org-agenda-skip-function '(org-agenda-skip-entry-if 'nottodo '("*"))))))
               '(day week month))
            (agenda "")
            (tags-todo "STYLE=\"habit\"" ((org-agenda-overriding-header "Habits")))
            (alltodo "" ((org-agenda-overriding-header "Task Pool (m to mark, , v d/w/m to plan):")
                         (org-agenda-files (list +org-capture-file-gtd))))))
          ("n" "本周所有事项"
           agenda ""
           ((org-agenda-span 'week)
            (org-agenda-start-on-weekday 1)))
          ))
  (setq-default
   org-agenda-inhibit-startup t
   org-agenda-skip-unavailable-files t)
  (with-eval-after-load 'general
    (local-leader-def
      :keymaps 'org-agenda-mode-map
      "v" '(:wk "plan")
      "vd" '(+my/org-plan-toggle-day :wk "Today (toggle)")
      "vw" '(+my/org-plan-toggle-week :wk "This week (toggle)")
      "vm" '(+my/org-plan-toggle-month :wk "This month (toggle)")
      "vh" '(+my/org-plan-history :wk "Review month/year")
      "d" '(:wk "date/deadline")
      "dd" 'org-agenda-deadline
      "ds" 'org-agenda-schedule

      "c" '(:wk "clock")
      "cc" 'org-agenda-clock-cancel
      "cg" 'org-agenda-clock-goto
      "ci" 'org-agenda-clock-in
      "co" 'org-agenda-clock-out
      "cr" 'org-agenda-clockreport-mode
      "cs" 'org-agenda-show-clocking-issues

      "p" '(:wk "priority")
      "pd" 'org-agenda-priority-down
      "pp" 'org-agenda-priority
      "pu" 'org-agenda-priority-up

      "q" 'org-agenda-set-tags
      "r" 'org-agenda-refile
      "t" 'org-agenda-todo)
    )

  ;; evil-collection binds `r' to refiling in normal state; refiling stays
  ;; available as `,r' in the leader map above, so use `r' for refreshing.
  (defun my/org-agenda-bind-refresh (&rest _)
    (when (and (fboundp 'evil-define-key*)
               (keymapp org-agenda-mode-map))
      (evil-define-key* 'normal org-agenda-mode-map "r" #'org-agenda-redo)))
  ;; This runs once org-agenda is loaded: apply now, in case evil-collection
  ;; already set up the mode, and again whenever it sets up a mode later.
  (my/org-agenda-bind-refresh)
  (add-hook 'evil-collection-setup-hook #'my/org-agenda-bind-refresh)

  (defun my/org-save-after-command (&rest _)
    "Save Org changes, preserving the old diary and done files, then refresh."
    (dolist (buffer (org-buffer-list))
      (with-current-buffer buffer
        (when (and buffer-file-name (buffer-modified-p)
                   (not (+my/org-plan-protected-file-p buffer-file-name)))
          (save-buffer))))
    (when (fboundp 'org-id-locations-save)
      (org-id-locations-save))
    (when (derived-mode-p 'org-agenda-mode)
      (org-agenda-redo t)))

  (dolist (command '(org-agenda-todo org-agenda-clock-in org-agenda-clock-out
                     org-agenda-clock-cancel org-agenda-schedule org-agenda-deadline))
    (advice-add command :after #'my/org-save-after-command))

  (run-with-timer 3 nil
                  (lambda ()
                    (with-eval-after-load 'org
                      (require 'appt)

                      (setq appt-display-interval '5) ;; warn every 5 minutes from t - appt-message-warning-time
                      (setq
                       appt-message-warning-time '15 ;; send first warning 15 minutes before appointment
                       appt-display-mode-line nil ;; don't show in the modeline
                       appt-display-format 'window) ;; pass warnings to the designated window function
                      (setq appt-disp-window-function (function ct/appt-display-native))

                      (appt-activate 1) ;; activate appointment notification

                      ;; brew install terminal-notifier
                      (defun ct/appt-display-native (min-to-app _new-time msg)
                        "Notify about an appointment in MIN-TO-APP minutes with MSG."
                        (start-process
                         "Appointment Alert"
                         nil
                         (executable-find "terminal-notifier")
                         "-message" (format "%s" msg)
                         "-title" (format "Appointment in %s minutes" min-to-app)
                         "-sender" "org.gnu.Emacs"
                         "-activate" "org.gnu.Emacs"))
                      ;; Agenda-to-appointent hooks
                      (run-at-time nil 900
                                   (lambda ()
                                     (setq appt-time-msg-list nil)
                                     (org-agenda-to-appt)))
                      (add-hook 'org-agenda-finalize-hook 'org-agenda-to-appt) ;; update appt list on agenda view
                      )))
  )
(use-package org-download
  :commands (org-download-clipboard org-download-delete org-download-image org-download-yank org-download-edit org-download-rename-at-point org-download-rename-last-file org-download-screenshot)
  :after org
  :custom
  (org-download-image-dir "img/")
  (org-download-heading-lvl nil)
  :config
  (cond (*sys/mac*
         (setq org-download-screenshot-method "screencapture -i %s")))

  (require 'cl-lib)

  (defun +org/cleanup-orphaned-images-safe ()
    "安全清理当前目录下所有 Org 文件未引用的图片文件（防止跨文件误删）。"
    (interactive)
    ;; 确保当前 buffer 有关联的真实文件，并且是 org-mode
    (when (and (buffer-file-name) (eq major-mode 'org-mode))
      (let* ((current-dir (file-name-directory (buffer-file-name)))
             ;; 动态获取当前 org-download 的图片目录
             (img-dir (expand-file-name (or (bound-and-true-p org-download-image-dir) "img/") current-dir))
             (referenced-images (make-hash-table :test 'equal))
             (deleted-count 0))

        (when (file-directory-p img-dir)
          ;; A. 扫描当前目录下所有的 .org 文件建立白名单
          (dolist (org-file (directory-files current-dir t "\\.org$"))
            (with-temp-buffer
              (insert-file-contents org-file)
              (goto-char (point-min))
              ;; Match described links too: [[file:img/a.png][caption]]
              (while (re-search-forward "\\[\\[file:\\([^]]+\\)\\]" nil t)
                (let ((path (expand-file-name (match-string 1) current-dir)))
                  (puthash path t referenced-images)))))

          ;; B. 遍历 img 目录，清理不在白名单中的真实图片
          (dolist (file (directory-files img-dir t "\\(?:png\\|jpe?g\\|gif\\|svg\\|webp\\|bmp\\)$"))
            (unless (or (file-directory-p file) (gethash file referenced-images))
              (delete-file file)
              (message "🧹 [Auto-GC] 已自动清理无用图片: %s" (file-name-nondirectory file))
              (cl-incf deleted-count)))

          ;; C. 只有在真正删除了图片时，才在底部状态栏提示，避免日常保存时的噪音干扰
          (when (> deleted-count 0)
            (message "✅ 保存触发: 自动清理完成！共移除了 %d 张废弃图片。" deleted-count))))))

  )

(use-package calendar
  :ensure nil
  :custom
  (calendar-week-start-day 1))

(use-package org-habit
  :ensure nil
  :custom
  (org-habit-show-all-today nil))

(use-package calfw
  :commands (cfw:open-org-calendar cfw:open-org-week-calendar)
  :ensure (calfw :includes (calfw-org calfw-cal) :host github :repo "theFool32/emacs-calfw" :branch "codex/macos-calendar-modern-ui" :files ("*.el" "calfw-macos.swift"))
  :bind (:map cfw:calendar-mode-map
              ("s" . cfw:show-details-command))
  :custom
  (cfw:display-calendar-holidays nil)
  (cfw:display-item-separators nil)
  (cfw:org-calendar-default-view 'two-weeks)
  (cfw:display-style 'modern)
  (cfw:macos-helper-directory
   (expand-file-name "var/calfw-macos/" user-emacs-directory))
  ;; (cfw:org-calendar-default-view 'month)
  :config
  (require 'calfw-org)

  ;; `cfw:face-today' is only used by the classic style; the default
  ;; `modern' style marks the header with `cfw:modern-today' instead.  A
  ;; background here would mask the TODO keyword backgrounds underneath.
  (custom-set-faces
   '(cfw:face-today ((((class color) (background light))
                      :foreground "#a84c1b" :weight bold)
                     (((class color) (background dark))
                      :foreground "Cyan" :weight bold))))
  )

(use-package org-pomodoro
  :after org
  :commands org-pomodoro
  :config
  (setq alert-default-style 'notifier)

  (defun +my/org-pomodoro-clock-in (orig &rest args)
    "Clock in with `consult-clock-in' when `org-pomodoro' runs outside Org."
    (if (and (null current-prefix-arg)
             (null (car args))
             (not (derived-mode-p 'org-mode 'org-agenda-mode 'org-journal-mode)))
        (cl-letf (((symbol-function 'org-clock-in)
                   (lambda (&rest _)
                     (interactive)
                     (call-interactively #'consult-clock-in))))
          (apply orig args))
      (apply orig args)))
  (advice-add #'org-pomodoro :around #'+my/org-pomodoro-clock-in)
  )

(use-package org-reverse-datetree
  :ensure (:host github :repo "theFool32/org-reverse-datetree")
  :after org
  :init
  (defun +my/org-datetree-week-start (time)
    "Return Monday at midnight for TIME's week, using calendar-day arithmetic."
    (let* ((date (decode-time time))
           (offset (mod (1- (decoded-time-weekday date)) 7)))
      (encode-time 0 0 0 (- (decoded-time-day date) offset)
                   (decoded-time-month date) (decoded-time-year date))))

  ;; Keep a whole week under its Monday's year and month, including year changes.
  (setq-default org-reverse-datetree-level-formats
                '((lambda (time)
                    (format-time-string "%Y" (+my/org-datetree-week-start time)))
                  (lambda (time)
                    (format-time-string "%Y-%m %B" (+my/org-datetree-week-start time)))
                  (lambda (time)
                    (let* ((start (+my/org-datetree-week-start time))
                           (date (decode-time start))
                           (end (encode-time 0 0 0 (+ (decoded-time-day date) 6)
                                             (decoded-time-month date) (decoded-time-year date))))
                      (format "W%s (%s - %s)"
                              (format-time-string "%V" start)
                              (format-time-string "%F" start)
                              (format-time-string "%F" end))))
                  "%Y-%m-%d %A"))
  )

(use-package org-tidy
  :disabled
  :ensure t
  :hook
  (org-mode . org-tidy-mode)
  :config
  (setq org-tidy-properties-style 'invisible)
  )

;;;;; Markdown
;; `markdown-mode' is intentionally not installed: its autoloads prepend a
;; `\\.md\\'' entry to `auto-mode-alist' after init runs, shadowing this one.
(use-package markdown-ts-mode
  :ensure nil
  :mode ("\\.\\(?:md\\|markdown\\|mkd\\|mdown\\|mkdn\\|mdwn\\|mdx\\)\\'"))

;; Some packages still `require' `markdown-mode', whose autoloads prepend a
;; shadowing `\\.md\\'' entry when Elpaca activates them.  Runs after Elpaca's
;; own `after-init-hook' entry, so this association always wins.
(add-hook 'after-init-hook
          (lambda ()
            ;; `alist-get' with `equal': same key, so overwrite in place.
            (setf (alist-get "\\.\\(?:md\\|markdown\\|mkd\\|mdown\\|mkdn\\|mdwn\\|mdx\\)\\'"
                             auto-mode-alist nil nil #'equal)
                  'markdown-ts-mode)))

(use-package markdown-ts-appear
  :ensure (:repo "https://github.com/Thysrael/markdown-ts-appear")
  :hook (markdown-ts-mode . markdown-ts-appear-mode)
  :config
  ;; Emacs 32 merged `markdown-ts-mode' per-node fontifiers
  ;; (`fontify-atx-heading', `fontify-setext-heading',
  ;; `fontify-unordered-list-marker') into `fontify-heading' and
  ;; `fontify-delimiter', so retarget the package's advice (it still
  ;; expects the Emacs 31 names).
  (setq markdown-ts-appear--visible-fontifiers
        '(markdown-ts--fontify-heading
          markdown-ts--fontify-link-ref-label
          markdown-ts--fontify-link-ref-destination
          markdown-ts--fontify-checkbox
          markdown-ts--fontify-autolink
          markdown-ts--fontify-backslash-escape
          markdown-ts--fontify-entity
          markdown-ts--fontify-hard-line-break
          markdown-ts--fontify-thematic-break))
  (setq markdown-ts-appear--advice-bindings
        (append
         '((markdown-ts--fontify-delimiter . markdown-ts-appear--fontify-delimiter)
           (markdown-ts--fontify-link-destination . markdown-ts-appear--fontify-link-destination)
           (markdown-ts--fontify-link-node . markdown-ts-appear--fontify-link)
           (markdown-ts--fontify-image . markdown-ts-appear-image--fontify)
           (markdown-ts--fontify-latex-block . markdown-ts-appear--fontify-node)
           (line-move . markdown-ts-appear-table--line-move))
         (mapcar (lambda (function)
                   (cons function 'markdown-ts-appear--fontify-visible-markup))
                 markdown-ts-appear--visible-fontifiers)))
  ;; `markdown-ts--code-block-language-mode' does `(car (alist-get ...))', so
  ;; entries must be 2-element lists; a dotted cons makes it `(car 'python-ts-mode)'
  ;; and every python fence errors during redisplay.
  (add-to-list 'markdown-ts-code-block-modes '(python python-ts-mode))
  ;; `markdown-ts-appear-table--tables' memoizes a lazily compiled query for the
  ;; whole session.  Once the grammar has been unloaded and reloaded (last
  ;; Markdown buffer killed, elpaca rebuild) the cached query keeps pointing at
  ;; the dead language and silently captures only a subset of tables, so the
  ;; next render pass wipes every table overlay and recreates nothing.
  ;; Recompile eagerly for each Markdown buffer, and render again if a buffer
  ;; ends up with no overlays while its tables are still visible.
  (defun +my/markdown-ts-table-query ()
    (setq markdown-ts-appear-table--query
          (treesit-query-compile 'markdown '((pipe_table) @table) t)))
  (add-hook 'markdown-ts-mode-hook #'+my/markdown-ts-table-query -50)
  (defun +my/markdown-ts-table-rescue ()
    (when (and (eq markdown-ts-appear-table-style 'wrapped)
               (markdown-ts-appear--active-p)
               (null markdown-ts-appear-table--overlays)
               (seq-some (lambda (table)
                           (not (outline-invisible-p (treesit-node-start table))))
                         (markdown-ts-appear-table--tables)))
      (markdown-ts-appear-table--render)))
  (advice-add 'markdown-ts-appear-table--post-command :after
              #'+my/markdown-ts-table-rescue)
  ;; U+2500 is ambiguous-width and renders double-width in CJK fonts, so the
  ;; full-width rule built by `markdown-ts--fontify-thematic-break' overflows
  ;; the window.  Use ASCII hyphens, which are always width 1.
  (setq markdown-ts-thematic-break-character '(?- . ?-)))

(defun +my/left-decoration-width (window)
  "Return the display width in columns of WINDOW's left decorations.
That is line numbers and margins: what `window-body-width' counts but
the rule must not draw over.  Measured against a visible line, because
`posn-at-point' on a blank line reports the preceding newline and on a
display string reports the start of the string (which is fine here:
its column minus the buffer column is exactly the decoration width)."
  (save-excursion
    (goto-char (window-start window))
    (while (and (< (point) (window-end window t)) (eolp))
      (forward-line 1))
    (unless (< (point) (window-end window t))
      (goto-char (window-start window))
      (while (and (> (point) (point-min)) (eolp))
        (forward-line -1)))
    (let* ((pos (min (1+ (line-beginning-position)) (point-max)))
           (measured
            (and (not (eolp))
                 (when-let* ((posn (posn-at-point pos window)))
                   (- (car (posn-col-row posn))
                      (save-excursion (goto-char pos) (current-column)))))))
      (max 0 (if (and measured (< 0 measured) (< measured (window-body-width)))
                 measured
               (line-number-display-width))))))

(defun +my/markdown-ts-rule-fit (function node &rest args)
  "Keep the rule drawn by `markdown-ts--fontify-thematic-break' on one line.
It emits `window-body-width' characters plus a newline, ignoring the
column where the rule starts and putting the newline one past the edge,
so the rule always wraps.  Rebuild the display to end at the edge."
  (prog1 (apply function node args)
    (when-let* ((start (treesit-node-start node))
                (display (get-text-property start 'display))
                ((stringp display))
                ((> (length display) 1))
                ((equal (substring display -1) "\n")))
      (let* ((char (aref display 0))
             (indent (save-excursion (goto-char start) (current-column)))
             (col (+ indent (+my/left-decoration-width (selected-window))))
             (width (- (window-body-width) col 1)))
        (when (> width 0)
          (put-text-property start (treesit-node-end node) 'display
                             (concat (make-string width char) "\n")))))))

(advice-add 'markdown-ts--fontify-thematic-break :around
            #'+my/markdown-ts-rule-fit)

;; Rules are sized from the gutter at fontification time; re-render them when
;; line numbers are toggled.
(add-hook 'display-line-numbers-mode-hook
          (lambda ()
            (when (derived-mode-p 'markdown-ts-mode)
              (font-lock-flush))))

;;;;; Web
(use-package web-mode
  :mode
  ("\\.phtml\\'" "\\.tpl\\.php\\'" "\\.[agj]sp\\'" "\\.as[cp]x\\'" "\\.vue\\'"
   "\\.erb\\'" "\\.mustache\\'" "\\.djhtml\\'" "\\.[t]?html?\\'" "\\.wxml\\'")
  :custom
  (web-mode-style-padding 0)
  (web-mode-script-padding 0)
  (web-mode-block-padding 0)
  (web-mode-part-padding 0)
  :config
  (setq web-mode-markup-indent-offset 2)
  (setq web-mode-css-indent-offset 2)
  (setq web-mode-code-indent-offset 2)
  (setq web-mode-enable-comment-annotation t)
  (setq web-mode-enable-comment-interpolation t)
  (setq web-mode-enable-current-element-highlight t)
  (setq web-mode-comment-formats '(("java" . "//") ("javascript" . "//") ("php" . "//")))
  (modify-syntax-entry ?' "\"" web-mode-syntax-table)
  (modify-syntax-entry ?` "\"" web-mode-syntax-table)
  ;; "-" as word so company completes kabeb-case
  (modify-syntax-entry ?_ "w" web-mode-syntax-table)
  (modify-syntax-entry ?- "w" web-mode-syntax-table)
  (modify-syntax-entry ?# "_" web-mode-syntax-table)
  )

(use-package css-mode
  :ensure nil
  :mode ("\\.css\\'" "\\.wxss\\'"))

;; EmmetPac
(use-package emmet-mode
  :hook (web-mode css-mode scss-mode sgml-mode rjsx-mode)
  ;; :bind (:map web-mode-map
  ;;             ("C-j" . emmet-expand-yas))
  :config
  (add-hook 'emmet-mode-hook (lambda()
                               (setq emmet-indent-after-insert t))))
;; -EmmetPac


;;; Edit
(use-package ediff
  :ensure nil
  :hook (ediff-quit . winner-undo))

;;;; Fold

;; Match the header on this line only.  A generic toggle can walk up to
;; an enclosing function, tag or outline heading from anywhere in its body.
(defun my/fold-brace-end ()
  "Find a multiline brace pair opening on this line, ignoring strings and comments."
  (let ((eol (line-end-position))
        (web (derived-mode-p 'web-mode))
        end)
    (while (and (not end) (search-forward "{" eol t))
      (let* ((start (1- (point)))
             (close
              (if web
                  (when (and (get-text-property start 'part-side)
                             (not (web-mode-is-comment-or-string start)))
                    (when-let* ((pos (web-mode-closing-paren-position
                                      start (web-mode-part-end-position start))))
                      (1+ pos)))
                (unless (save-excursion (nth 8 (syntax-ppss start)))
                  (scan-sexps start 1)))))
        (when (and close (> close eol))
          (setq end close))))
    end))

(defun my/fold-web-end ()
  "Match the opening tag at point, or braces in embedded script and style."
  (web-mode-scan)
  (if (and (get-text-property (point) 'tag-beg)
           (eq (get-text-property (point) 'tag-type) 'start))
      (when-let* ((close (web-mode-tag-match-position))
                  ((> close (point)))
                  ((eq (get-text-property close 'tag-type) 'end))
                  ((equal (get-text-property close 'tag-name)
                          (get-text-property (point) 'tag-name)))
                  (last (web-mode-tag-end-position close)))
        (1+ last))
    (my/fold-brace-end)))

(defun my/markdown-heading-level (node)
  "Return the level of an ATX or Setext heading NODE."
  (if (equal (treesit-node-type node) "setext_heading")
      (if (equal (treesit-node-type (treesit-node-child node -1 t))
                 "setext_h1_underline") 1 2)
    (save-excursion
      (goto-char (treesit-node-start node))
      (skip-chars-forward " \t")
      (skip-chars-forward "#"))))

(defun my/fold-markdown-end ()
  "Find the end of a Markdown section or paired code fence starting here."
  (when-let* ((at (treesit-node-at (point) 'markdown))
              (node (treesit-parent-until
                     at (rx bos (or "atx_heading" "setext_heading"
                                    "fenced_code_block") eos) t))
              ((<= (pos-bol) (treesit-node-start node) (point))))
    (if (equal (treesit-node-type node) "fenced_code_block")
        (let ((last (treesit-node-child node -1 t)))
          (when (equal (treesit-node-type last) "fenced_code_block_delimiter")
            (goto-char (treesit-node-end last))
            (pos-eol)))
      (let ((level (my/markdown-heading-level node)))
        (while (and (setq node (treesit-search-forward
                                node (rx bos (or "atx_heading" "setext_heading") eos)))
                    (or (not (equal (treesit-node-type (treesit-node-parent node))
                                    "section"))
                        (> (my/markdown-heading-level node) level))))
        (goto-char (if node (treesit-node-start node) (point-max)))
        (skip-chars-backward " \t\n")
        (pos-eol)))))

(defun my/fold-code-end ()
  "Return the end of a multiline construct beginning on this line."
  (save-excursion
    (back-to-indentation)
    (let* ((eol (line-end-position))
           (end
            (condition-case nil
                (cond
                 ((derived-mode-p 'emacs-lisp-mode)
                  (when (and (eq (char-after) ?\() (not (nth 8 (syntax-ppss))))
                    (scan-sexps (point) 1)))
                 ((derived-mode-p 'python-base-mode)
                  (when (and (not (nth 8 (syntax-ppss)))
                             (python-info-looking-at-beginning-of-block)
                             (python-nav-end-of-block))
                    (point)))
                 ((derived-mode-p 'markdown-ts-mode) (my/fold-markdown-end))
                 ((derived-mode-p 'web-mode) (my/fold-web-end))
                 (t (my/fold-brace-end)))
              (scan-error nil))))
      (and end (> end eol) end))))

(defun my/fold-at-line (&optional action)
  "Toggle a fold starting here, or explicitly perform ACTION (open or close)."
  (interactive)
  (save-excursion
    (let* ((beg (line-end-position))
           (ov (and (bound-and-true-p hs-minor-mode) (hs-overlay-at beg))))
      (cond
       ((derived-mode-p 'markdown-ts-mode)
        ;; Notify markdown-ts-appear so inline images and tables follow the fold.
        (when-let* ((end (my/fold-code-end)))
          (outline-flag-region beg end (if action (eq action 'close)
                                         (not (outline-invisible-p beg))))
          end))
       ((and (bound-and-true-p outli-mode) (outline-on-heading-p))
        (if (or (eq action 'open)
                (and (not action) (outline-invisible-p beg)))
            (outline-show-subtree)
          (outline-hide-subtree)))
       (ov
        (when (and (= beg (overlay-start ov)) (not (eq action 'close)))
          (delete-overlay ov)))
       ((not (eq action 'open))
        (when-let* ((end (my/fold-code-end)))
          (unless (bound-and-true-p hs-minor-mode)
            (require 'hideshow)
            (hs-minor-mode 1))
          (hs-make-overlay beg end 'code)))))))

(defun my/fold-open ()
  (interactive)
  (my/fold-at-line 'open))

(defun my/fold-close ()
  (interactive)
  (my/fold-at-line 'close))

(defun my/fold-open-all ()
  (interactive)
  (when (bound-and-true-p hs-minor-mode) (hs-show-all))
  (when (or (bound-and-true-p outli-mode) (derived-mode-p 'markdown-ts-mode))
    (outline-show-all)))

(defun my/fold-close-all ()
  "Close outermost code blocks without scanning their bodies again."
  (interactive)
  (let ((origin (point)))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((header (point))
              (result (my/fold-close)))
          (cond
           ((and (derived-mode-p 'markdown-ts-mode) result)
            (goto-char result))
           ((and (bound-and-true-p outli-mode) (outline-on-heading-p))
            (outline-end-of-subtree))
           ((bound-and-true-p hs-minor-mode)
            (when-let* ((ov (hs-overlay-at (line-end-position))))
              (goto-char (overlay-end ov)))))
          (when (and (<= header origin (point)) (invisible-p origin))
            (setq origin header)))
        (forward-line 1)))
    (goto-char origin)))

(defun my/smart-fold-toggle ()
  "Toggle fold based on the active minor mode."
  (interactive)
  (cond
   ((bound-and-true-p treesit-fold-mode)
    (treesit-fold-toggle))

   ;; LaTeX
   ((bound-and-true-p outline-minor-mode)
    (outline-toggle-children))

   ;; 最后的保底：使用 Evil 自带的折叠 (vimish-fold 或 hideshow)
   (t
    (evil-toggle-fold))))

(defun my/enable-treesit-fold ()
  "Leave modes with line-based folding to hideshow."
  (unless (derived-mode-p 'emacs-lisp-mode 'python-base-mode 'web-mode
                          'js-mode 'js-ts-mode 'typescript-ts-mode 'tsx-ts-mode
                          'css-mode 'css-ts-mode)
    (treesit-fold-mode 1)))

(use-package treesit-fold
  :ensure (:host github :repo "emacs-tree-sitter/treesit-fold")
  :commands treesit-fold-mode
  :hook (prog-mode . my/enable-treesit-fold)
  :config
  ;; treesit-fold registers its own Evil handlers when the mode is active.
  (setq treesit-fold-summary-format " <...%d lines...> "))

(use-package vimish-fold
  :ensure t
  :defer t
  :init (vimish-fold-global-mode 1))

(use-package evil-vimish-fold
  :after vimish-fold
  :hook ((prog-mode conf-mode text-mode) . evil-vimish-fold-mode))

(with-eval-after-load 'evil
  (evil-define-key 'normal LaTeX-mode-map
    (kbd "za") 'outline-toggle-children
    (kbd "zc") 'outline-hide-subtree
    (kbd "zo") 'outline-show-subtree
    (kbd "zM") 'outline-hide-body
    (kbd "zR") 'outline-show-all))

;; end of fold



(use-package outli
  :ensure (:host github :repo "jdtsmith/outli")
  :hook ((emacs-lisp-mode . outli-mode)
         ;; (outli-mode . (lambda () (call-interactively #'outline-hide-sublevels)))
         ))


;;; Binding

(use-package which-key
  :hook (+my/first-input . which-key-mode)

  :custom
  (which-key-separator " ")
  (which-key-prefix-prefix "+"))


;;; End

(defun +my/desktop-finalize-rime ()
  "Release Rime before process teardown destroys its native dependencies."
  (when (and (bound-and-true-p rime--lib-loaded)
             (fboundp 'rime-lib-finalize))
    (rime-lib-finalize)
    (setq rime--lib-loaded nil)))

(add-hook 'kill-emacs-hook #'+my/desktop-finalize-rime t)

(defun +my/desktop-preload-rime ()
  "Warm Rime's native engine in a daemon without activating an input method."
  (when (and (daemonp) (bound-and-true-p +self/use-rime))
    (condition-case error-data
        (progn
          (require 'rime)
          (unless (bound-and-true-p rime--lib-loaded)
            ;; A first-time deployment prompts for confirmation.  Leave that
            ;; setup to an interactive frame instead of blocking the daemon.
            (unless (file-directory-p (expand-file-name rime-user-data-dir))
              (error "Initialize Rime interactively first: %s" rime-user-data-dir))
            (rime--load-dynamic-module)))
      (error (message "Rime preload failed: %s" (error-message-string error-data))))))

(defun +my/desktop-startup-finished ()
  "Finish startup without opening an agenda on the daemon's terminal frame."
  (setq +my/desktop-ready t)
  (mapc #'+my/desktop-setup-frame (frame-list))
  (when (and (not (daemonp)) (display-graphic-p)
             (not (buffer-file-name)))
    (+my/open-org-agenda))
  (message "Start in %s s with %d gc"
           (float-time (time-subtract (current-time) +my/start-time)) gcs-done)
  ;; The engine is normally started at the top of this file, while few
  ;; libraries are mapped.  Retry here on idle when that failed (e.g. the
  ;; module was not built yet); `rime-activate' covers the in-between.
  (run-with-idle-timer 15 nil #'+my/desktop-preload-rime))

;; Daemons enable the former first-input modes as soon as packages are ready.
(when (daemonp)
  (add-hook 'elpaca-after-init-hook #'+my/first-input-hook-fun t))
(add-hook 'elpaca-after-init-hook #'+my/desktop-startup-finished t)

;; Packages declared since the last `elpaca-wait' are still queued, and their
;; forms (the lazy triggers above all) only run when the queue is finalized.
;; Drain it here: while `after-init-time' is nil the hook below cannot fire
;; early, so every trigger is registered before startup finishes.
(when (daemonp) (elpaca-wait))

(provide 'init)

;;; init.el ends here
