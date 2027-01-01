;; -*- lexical-binding: t; -*-
(require 'package)

(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)

(defvar package-list
      '(
        display-line-numbers
        ef-themes
        elfeed-org
        fontaine
        git-timemachine
        helpful
        magit
        marginalia
        markdown-mode
        orderless
        org-contacts
        org-drill
        org-ql
        org-roam
        org-super-agenda
        pdf-tools         ;; to do not need to compile the epdinfo, install the deps
                          ;; prior to the installation of the package
                          ;; sudo dnf install autoconf automake gcc libpng-devel make \
                          ;; poppler-devel poppler-glib-devel zlib-devel pkgconf
        spacious-padding
        switch-window
        vertico
        vterm
        yascroll)
      "Packages to install on startup")

;; Initialize the packaging systems and prepares it to be used
(package-initialize)

;; Fetch the list of available packages in the case it does not exist locally
(unless package-archive-contents
  (package-refresh-contents))

;; Try to install the packages within the package-list variable previously set
(dolist (package package-list)
  (unless (package-installed-p package)
    (package-install package)))

(blink-cursor-mode -1)           ; disable the blinking of the cursor
(scroll-bar-mode -1)             ; disable the scroll bar
(recentf-mode 1)                 ; remember recently edited files
(savehist-mode 1)                ; remember minibuffer prompt history
(save-place-mode 1)              ; remember the last place you visited in a file
(global-auto-revert-mode 1)      ; automatically revert buffers when the underlying file has changed
(setq use-dialog-box nil)        ; prevent using UI dialogs for prompts
(setq require-final-newline nil) ; prevent Emacs from automatcally adding a new line to the end of a file even
                                 ; when I try to remove it

;; tell Emacs to write customizable variables on another file
;; so that this init.el file don't get polluted
(setq custom-file (locate-user-emacs-file "custom-vars.el"))
(load custom-file 'noerror 'nomessage)

;; enable which-key minor mode, that displays the key
;; bindings following the currently entered incomplete
;; command (a prefix) in a popup
(which-key-mode)

;; disable menu bar if running GUI Emacs
(if window-system (menu-bar-mode -1))

;; disable tool bar if running GUI Emacs
(if window-system (tool-bar-mode -1))

;; configure newlines and indentations to use spaces by default
(setq-default indent-tabs-mode nil)

;; set eww (Emacs Web Wowser) as default browser
(setq browse-url-browser-function 'eww-browse-url)

(setq org-directory "~/org")

(defgroup my nil
  "Personal configuration."
  :group 'convenience)

(defcustom my/path-aliases
  (list :emacs    "~/.emacs.d"
        :org      org-directory
        :gtd      (expand-file-name "gtd" org-directory)
        :personal (expand-file-name "personal" org-directory)
        :redhat   "~/org-redhat/gtd")
    "Plist of path aliases for ease of usage."
  :type '(plist :key-type symbol :value-type directory)
  :group 'my)

(defun my/path (dir &optional subpath)
  (let ((dir (file-name-as-directory
              (cl-getf my/path-aliases dir
                       (format "~/%s" dir))))
        (subpath (or subpath "")))
    (concat dir subpath)))

(defcustom myinbox (my/path :gtd "inbox.org")
  "Path to the inbox org file"
  :type 'file
  :group 'my)
(defcustom myphoneinbox (my/path :gtd "inbox-smartphone.org")
  "Path to the inbox written by the phone"
  :type 'file
  :group 'my)
(defcustom mypersonal (my/path :gtd "personal.org")
  "Path to the personal org file"
  :type 'file
  :group 'my)
(defcustom mywork (my/path :redhat "work.org")
  "Path to the work org file"
  :type 'file
  :group 'my)
(defcustom mymasters (my/path :gtd "masters.org")
  "Path to the master's org file"
  :type 'file
  :group 'my)
(defcustom mysomeday (my/path :gtd "someday.org")
  "Path to the someday/maybe org file"
  :type 'file
  :group 'my)
(defcustom myworkinbox (my/path :redhat "inbox.org")
  "Path to the work inbox org file"
  :type 'file
  :group 'my)
(defcustom mymeetings (my/path :redhat "meetings.org")
  "Path to the work meetings org file"
  :type 'file
  :group 'my)

(defvar my/work-machine-p (file-directory-p (my/path :redhat))
  "Non-nil when this machine has the Red Hat org directory.")
(defvar my/capture-inbox (if my/work-machine-p myworkinbox myinbox)
  "Inbox that receives captures on this machine.")

(add-to-list 'exec-path (expand-file-name "~/.local/bin"))
(setenv "PATH" (concat (expand-file-name "~/.local/bin") ":" (getenv "PATH")))

;; Line numbers on the side of the window
(use-package display-line-numbers
  :ensure nil
  :bind
  ("<f7>" . display-line-numbers-mode)
  :config
  (setq-default display-line-numbers-type t)
  ;; Those two variables were introduced in Emacs 27.1
  (setq display-line-numbers-major-tick 0)
  (setq display-line-numbers-minor-tick 0)
  ;; Use absolute numbers in narrowed buffers
  (setq-default display-line-numbers-widen t))

(global-yascroll-bar-mode 1)

(require 'fontaine)

(setq fontaine-latest-state-file
      (locate-user-emacs-file "fontaine-latest-state.eld"))

;; Aporetic is my highly customised build of Iosevka:
;; <https://github.com/protesilaos/aporetic>.
(setq fontaine-presets
      '((small
         :default-family "Aporetic Serif Mono"
         :default-height 120
         :variable-pitch-family "Aporetic Sans")
        (regular) ; like this it uses all the fallback values and is named `regular'
        (medium
         :default-weight semilight
         :default-height 140
         :bold-weight extrabold)
        (large
         :inherit medium
         :default-height 180)
        (presentation
         :default-height 220)
        (t
         ;; I keep all properties for didactic purposes, but most can be
         ;; omitted.  See the fontaine manual for the technicalities:
         ;; <https://protesilaos.com/emacs/fontaine>.
         :default-family "Aporetic Sans Mono"
         :default-weight regular
         :default-height 150

         :fixed-pitch-family nil ; falls back to :default-family
         :fixed-pitch-weight nil ; falls back to :default-weight
         :fixed-pitch-height 1.0

         :fixed-pitch-serif-family nil ; falls back to :default-family
         :fixed-pitch-serif-weight nil ; falls back to :default-weight
         :fixed-pitch-serif-height 1.0

         :variable-pitch-family "Aporetic Serif"
         :variable-pitch-weight nil
         :variable-pitch-height 1.0

         :mode-line-active-family nil ; falls back to :default-family
         :mode-line-active-weight nil ; falls back to :default-weight
         :mode-line-active-height 0.9

         :mode-line-inactive-family nil ; falls back to :default-family
         :mode-line-inactive-weight nil ; falls back to :default-weight
         :mode-line-inactive-height 0.9

         :header-line-family nil ; falls back to :default-family
         :header-line-weight nil ; falls back to :default-weight
         :header-line-height 0.9

         :line-number-family nil ; falls back to :default-family
         :line-number-weight nil ; falls back to :default-weight
         :line-number-height 0.9

         :tab-bar-family nil ; falls back to :default-family
         :tab-bar-weight nil ; falls back to :default-weight
         :tab-bar-height 1.0

         :tab-line-family nil ; falls back to :default-family
         :tab-line-weight nil ; falls back to :default-weight
         :tab-line-height 1.0

         :bold-family nil ; use whatever the underlying face has
         :bold-weight bold

         :italic-family nil
         :italic-slant italic

         :line-spacing nil)))

;; Set the last preset or fall back to desired style from `fontaine-presets'
;; (the `regular' in this case).
(fontaine-set-preset (or (fontaine-restore-latest-preset) 'regular))

;; Persist the latest font preset when closing/starting Emacs and
;; while switching between themes.
(fontaine-mode 1)

;; fontaine does not define any key bindings.  This is just a sample that
;; respects the key binding conventions.  Evaluate:
;;
;;     (info "(elisp) Key Binding Conventions")
(define-key global-map (kbd "C-c f") #'fontaine-set-preset)

;; ref: https://protesilaos.com/emacs/ef-themes-pictures

;; Make customisations that affect Emacs faces BEFORE loading a theme
;; (any change needs a theme re-load to take effect).
(require 'ef-themes)

;; If you like two specific themes and want to switch between them, you
;; can specify them in `ef-themes-to-toggle' and then invoke the command
;; `ef-themes-toggle'.  All the themes are included in the variable
;; `ef-themes-collection'.
(setq ef-themes-to-toggle '(ef-melissa-light ef-melissa-dark))

;; define a keyboard shortcut to toggle between the predefined themes
(define-key global-map (kbd "C-c t") #'ef-themes-toggle)

(setq ef-themes-headings ; read the manual's entry or the doc string
      '((0 variable-pitch light 1.9)
        (1 variable-pitch light 1.8)
        (2 variable-pitch regular 1.7)
        (3 variable-pitch regular 1.6)
        (4 variable-pitch regular 1.5)
        (5 variable-pitch 1.4) ; absence of weight means `bold'
        (6 variable-pitch 1.3)
        (7 variable-pitch 1.2)
        (t variable-pitch 1.1)))

;; They are nil by default...
(setq ef-themes-mixed-fonts t
      ef-themes-variable-pitch-ui t)

;; Disable all other themes to avoid awkward blending:
(mapc #'disable-theme custom-enabled-themes)

;; Load the theme of choice:
(load-theme 'ef-melissa-light :no-confirm)

;; The themes we provide are recorded in the `ef-themes-dark-themes',
;; `ef-themes-light-themes'.

;; We also provide these commands, but do not assign them to any key:
;;
;; - `ef-themes-toggle'
;; - `ef-themes-select'
;; - `ef-themes-select-dark'
;; - `ef-themes-select-light'
;; - `ef-themes-load-random'
;; - `ef-themes-preview-colors'
;; - `ef-themes-preview-colors-current'

(require 'eglot)

;; Server programs
(add-to-list 'eglot-server-programs '((c++-mode c-mode) . ("clangd")))
(add-to-list 'eglot-server-programs '((yaml-mode yaml-ts-mode) . ("ansible-language-server" "--stdio")))
(add-to-list 'eglot-server-programs '((python-mode python-ts-mode) . ("basedpyright-langserver" "--stdio")))

;; Hooks
(add-hook 'c-mode-hook 'eglot-ensure)
(add-hook 'c++-mode-hook 'eglot-ensure)
(add-hook 'python-ts-mode-hook 'eglot-ensure)

;; Load elfeed-org
(require 'elfeed-org)

;; Initialize elfeed-org
;; This hooks up elfeed-org to read the configuration when elfeed
;; is started with =M-x elfeed=
(elfeed-org)

;; Optionally specify a number of files containing elfeed
;; configuration. If not set then the location below is used.
;; Note: The customize interface is also supported.
(setq rmh-elfeed-org-files (list "~/org/elfeed.org"))

(setq gdb-many-windows t)
(setq gdb-show-main t)
(setq gdb-use-separate-frame nil)
(setq gdb-inferior-tty nil)
(setq gdb-display-io-nopopup t)
(setq gdb-non-stop-setting nil)

  (when (eq system-type 'darwin)
    (add-to-list 'load-path "/opt/homebrew/share/emacs/site-lisp/mu/mu4e/"))
  (use-package mu4e
    :ensure nil
    :commands (mu4e mu4e-headers-search)
    :config
    (setq mu4e-maildir "~/Maildir"
          mu4e-get-mail-command "mbsync alerts"
          mu4e-update-interval 300
          mu4e-change-filenames-when-moving t
          mail-user-agent 'mu4e)

    ;; alerts bookmark + shortcut
    (add-to-list 'mu4e-bookmarks
                 '(:name "Unread alerts"
                         :query "maildir:/alerts/INBOX AND flag:unread"
                         :key ?a))
    (add-to-list 'mu4e-maildir-shortcuts '("/alerts/INBOX" . ?A)))

  ;; Unread-alerts indicator (mode line)
  (defvar my/alerts-mode-line-string ""
    "Cached mode-line segment for unread pi-main alerts.")
  (put 'my/alerts-mode-line-string 'risky-local-variable t)

  (defun my/alerts-refresh-count ()
    "Recount unread alerts (read-only mu query) and refresh the mode line."
    (interactive)
    (let ((n (with-temp-buffer
               (if (zerop (call-process "mu" nil t nil
                                        "find" "maildir:/alerts/INBOX" "flag:unread"))
                   (count-lines (point-min) (point-max))
                 0))))
      (setq my/alerts-mode-line-string
            (if (> n 0)
                (propertize (format " ✉%d" n)
                            'face 'mode-line-emphasis
                            'help-echo "Unread pi-main alerts")
              ""))
      (force-mode-line-update t)
      n))

  (add-to-list 'global-mode-string 'my/alerts-mode-line-string t)

(defun my/org-mode-setup ()
  (org-indent-mode)       ; prefixes text lines with virtual spaces to vertically
                          ; align with the headline text
  (visual-line-mode 1))   ; wrap the line at word boundaries near the right window edge

(use-package org
  :ensure nil ; don't try to install it as it's built-in
  :hook (org-mode . my/org-mode-setup)
  :config
  (setq org-M-RET-may-split-line '((default . nil)))
  (setq org-insert-heading-respect-content t)
  (setq org-log-done 'time)
  (setq org-log-into-drawer t)
  (setq org-ellipsis " ⮧")
  (setq org-src-preserve-indentation t)     ; here and next line: preserve indentation
  (setq org-edit-src-content-indentation 0) ; on org tangled files
  (setq org-todo-keywords
        '((sequence "TODO(t)" "NEXT(n)" "WAIT(w@)" "|" "DONE(d!)" "CANCEL(c@)")))

  ;;(setq org-hide-emphasis-markers t)

  (set-face-underline 'org-ellipsis nil)

  (global-set-key (kbd "C-c l") #'org-store-link)
  (global-set-key (kbd "C-c a") #'org-agenda)
  (global-set-key (kbd "C-c c") #'org-capture)

  ;; Note that the built-in `describe-function' includes both functions
  ;; and macros. `helpful-function' is functions only, so we provide
  ;; `helpful-callable' as a drop-in replacement.
  (global-set-key (kbd "C-h f") #'helpful-callable)

  (global-set-key (kbd "C-h v") #'helpful-variable)
  (global-set-key (kbd "C-h k") #'helpful-key)
  (global-set-key (kbd "C-h x") #'helpful-command)

  ;; Lookup the current symbol at point. C-c C-d is a common keybinding
  ;; for this in lisp modes.
  (global-set-key (kbd "C-c C-d") #'helpful-at-point)

  (org-babel-do-load-languages
   'org-babel-load-languages
   '((eshell . t)
     (latex . t)
     (python . t)
     (sql . t))))

(setq org-confirm-babel-evaluate nil) ; remove the need for confirmation when evaluating code with Babel

(with-eval-after-load 'org-capture
  (add-to-list 'org-capture-templates
      '("t" "Todo (inbox)" entry (file+headline my/capture-inbox "Inbox")
         "* TODO %?\n:PROPERTIES:\n:CREATED: %U\n:END:")))

(when my/work-machine-p
  (with-eval-after-load 'org-capture
    (add-to-list 'org-capture-templates
                 '("m" "Meeting" entry (file+olp+datetree mymeetings)
                   "* %<%H:%M> %^{Title} %^g\n- Participants :: %^{Participants}\n- Notes ::\n"
                   :immediate-finish t
                   :jump-to-captured t))))

(add-hook 'org-mode-hook (lambda () (setq indent-tabs-mode nil)))

(use-package org-drill
  :config
  (setq org-drill-maximum-items-per-session nil
        org-drill-spaced-repetition-algorithm 'sm2))

;;(setq org-agenda-start-with-log-mode t)
;;(setq org-agenda-skip-scheduled-if-done t)
;;(setq org-agenda-skip-deadline-if-done t)
;;(setq org-agenda-skip-scheduled-if-deadline-is-shown t)

(setq org-agenda-files
      (append (list myinbox mymasters mypersonal)
              (when my/work-machine-p (list myworkinbox mywork))))

(setq org-refile-targets
      `(((,mymasters ,mypersonal
          ,@(when my/work-machine-p (list mywork)))
         :maxlevel . 2)
        (,mysomeday :maxlevel . 1)))

(setq org-refile-use-outline-path 'file
      org-outline-path-complete-in-steps nil
      org-refile-allow-creating-parent-nodes 'confirm)

(defun my/refile-target-p ()
  "Accept only headings without a TODO keyword as refile targets."
  (not (org-get-todo-state)))
(setq org-refile-target-verify-function #'my/refile-target-p)

(defun my/save-after-refile (&rest _)
  "Save all org buffers after a refile."
  (org-save-all-org-buffers))
(advice-add 'org-refile :after #'my/save-after-refile)

(advice-add 'org-refile :before #'my/link-action-to-meeting)
(require 'org-id)
(defun my/link-action-to-meeting (&optional arg &rest _)
  "Before refiling an action out of a meeting, link it to the meeting."
  (when (and (null arg)
             (derived-mode-p 'org-mode)
             buffer-file-name
             (file-equal-p buffer-file-name mymeetings)
             (org-get-todo-state)
             (not (org-entry-get nil "MEETING")))
    (let ((link (save-excursion
                  (when (org-up-heading-safe)
                    (org-link-make-string
                     (concat "id:" (org-id-get-create))
                     (org-get-heading t t t t))))))
      (when link
        (org-entry-put nil "MEETING" link)))))

(setq org-archive-location "archive.org::* From %s")
(advice-add 'org-archive-subtree :after #'my/save-after-refile)

(setq org-agenda-todo-ignore-scheduled 'all)
(defun my/unprocessed-files ()
  "Return the existing files whose TODO items still need processing."
  (seq-filter #'file-exists-p
              (list myinbox myphoneinbox myworkinbox mymeetings)))

(use-package org-super-agenda
  :config
  (org-super-agenda-mode 1)
  (setq org-agenda-span 'day)
  (setq org-habit-show-habits-only-for-today t)

  (setq org-agenda-custom-commands
        '(("u" "Super view"
           ((agenda "" ((org-super-agenda-groups
                         '((:name "Personal habits"
                                  :and (:file-path "personal" :habit t)
                                  :order 4)
                           (:name "Work habits"
                                  :and (:file-path "work" :habit t)
                                  :order 5)
                           (:name "Overdue"
                                  :deadline past
                                  :order 1)
                           (:name "Due today"
                                  :deadline today
                                  :order 2)
                           (:name "Important"
                                  :priority>= "B"
                                  :order 3)
                           (:name "Schedule"
                                  :time-grid t
                                  :order 0)
                           (:name "Today"
                                  :date today
                                  :scheduled today
                                  :scheduled past
                                  :order 6)
                           (:name "Upcoming deadlines"
                                  :deadline future
                                  :order 7)))))
            (todo "NEXT" ((org-agenda-overriding-header "Next actions")
                          (org-super-agenda-groups '((:auto-category t)))))
            (todo "WAIT" ((org-agenda-overriding-header "Waiting for")
                          (org-agenda-todo-ignore-scheduled nil)
                          (org-super-agenda-groups nil)))
            (todo "TODO" ((org-agenda-overriding-header "To process")
                          (org-agenda-todo-ignore-scheduled nil)
                          (org-agenda-files (my/unprocessed-files))
                          (org-super-agenda-groups nil)))
            (agenda "" ((org-agenda-overriding-header "Anniversaries")
                        (org-agenda-files '("~/org/contacts.org"))
                        (org-agenda-entry-types '(:sexp))
                        (org-agenda-span 7)
                        (org-agenda-start-day nil)
                        (org-agenda-start-on-weekday nil)
                        (org-agenda-show-all-dates nil)
                        (org-agenda-use-time-grid nil)
                        (org-agenda-include-diary nil)
                        (org-agenda-prefix-format '((agenda . "  ")))
                        (org-agenda-format-date "%a %d/%m")
                        (org-super-agenda-groups nil))))))))

;; org-ql evaluates its query grammar with dynamic binding, which the
;; peg library in Emacs 31 rejects. Remove this when upstream fixes it:
;; https://github.com/alphapapa/org-ql/issues/498
(with-eval-after-load 'peg
  (define-advice with-peg-rules (:around (fn rules &rest body) lexical)
    "Expand under lexical binding, which Emacs 31 requires."
    (if lexical-binding
        (apply fn rules body)
      `(eval '(with-peg-rules ,rules ,@body) t))))

(require 'org-ql-search)
(require 'org-ql-find)

(add-to-list 'org-agenda-custom-commands
             '("w" "Weekly review"
               ((todo "TODO" ((org-agenda-overriding-header "1. To process")
                              (org-agenda-todo-ignore-scheduled nil)
                              (org-agenda-files (my/unprocessed-files))
                              (org-super-agenda-groups nil)))
                (org-ql-block '(and (level 2)
                                    (not (todo)) (not (done))
                                    (parent (heading "Projects"))
                                    (not (descendants (todo "NEXT" "WAIT"))))
                              ((org-ql-block-header "2. Projects without NEXT or WAIT")
                               (org-super-agenda-groups nil)))
                (org-ql-block '(todo "NEXT")
                              ((org-ql-block-header "3. NEXT: still true this week?")
                               (org-super-agenda-groups '((:auto-category t)))))
                (org-ql-block '(todo "WAIT")
                              ((org-ql-block-header "4. WAIT: anyone to chase?")
                               (org-super-agenda-groups nil)))
                (org-ql-block '(and (todo "TODO")
                                    (not (scheduled)) (not (deadline))
                                    (not (category "inbox"))
                                    (not (ancestors (heading "Someday"))))
                              ((org-ql-block-header "5. TODO: promote to NEXT?")
                               (org-super-agenda-groups '((:auto-category t)))))
                (org-ql-block '(and (todo)
                                    (or (category "someday")
                                        (ancestors (heading "Someday"))))
                              ((org-ql-block-header "6. Someday")
                               (org-agenda-files (cons mysomeday (org-agenda-files)))
                               (org-super-agenda-groups nil)))
                (org-ql-block '(and (done) (parent (heading "Actions")))
                              ((org-ql-block-header "7. Done: archive")
                               (org-super-agenda-groups nil))))))

(defun my/org-find ()
  "Find an entry in all GTD files, including meetings and archives."
  (interactive)
  (org-ql-find
   (seq-filter
    (lambda (file)
      (with-current-buffer (find-file-noselect file)
        (org-with-wide-buffer
         (goto-char (point-min))
         (re-search-forward org-outline-regexp-bol nil t))))
    (seq-mapcat (lambda (dir)
                  (when (file-directory-p dir)
                    (directory-files dir t "\\`[^.#].*\\.org\\'")))
                (list (my/path :gtd) (my/path :redhat))))))
(global-set-key (kbd "C-c s") #'my/org-find)

(use-package orderless
  :ensure t
  :config
  (setq completion-styles '(orderless basic)))

(vertico-mode)

(marginalia-mode 1)

(require 'spacious-padding)

;; These are the default values, but I keep them here for visibility.
(setq spacious-padding-widths
      '( :internal-border-width 15
         :header-line-width 4
         :mode-line-width 6
         :tab-width 4
         :right-divider-width 30
         :scroll-bar-width 8
         :fringe-width 8))

;; Read the doc string of `spacious-padding-subtle-mode-line' as it
;; is very flexible and provides several examples.
(setq spacious-padding-subtle-frame-lines
      `( :mode-line-active 'default
         :mode-line-inactive vertical-border))

;; Make the underlines appear below the base line, to create a more
;; consistent effect between overlines and underlines.
(setq x-underline-at-descent-line t)

(spacious-padding-mode 1)

;; Set a key binding if you need to toggle spacious padding.
(define-key global-map (kbd "<f8>") #'spacious-padding-mode)

(use-package switch-window
  :config
  (setq switch-window-threshold 3)
  :bind
  ("C-x o"     . 'switch-window)
  ("C-x 1"     . 'switch-window-then-maximize)
  ("C-x 2"     . 'switch-window-then-split-below)
  ("C-x 3"     . 'switch-window-then-split-right)
  ("C-x 0"     . 'switch-window-then-delete)
  ("C-x 4 d"   . 'switch-window-then-dired)
  ("C-x 4 f"   . 'switch-window-then-find-file)
  ("C-x 4 m"   . 'switch-window-then-compose-mail)
  ("C-x 4 r"   . 'switch-window-then-find-file-read-only)
  ("C-x 4 C-f" . 'switch-window-then-find-file)
  ("C-x 4 C-o" . 'switch-window-then-display-buffer)
  ("C-x 4 0"   . 'switch-window-then-kill-buffer))

(use-package pdf-tools
  :config
  (pdf-tools-install :no-query)
  (setq pdf-view-resize-factor 1.05))

(use-package git-timemachine
  :after magit)

(use-package org-contacts
  :after org
  :custom
  (org-contacts-files '("~/org/contacts.org"))
  (org-contacts-birthday-format "%l"))

(require 'calendar)
(require 'seq)

(defun my/org-contacts--read (prompt)
  "read a string; returns nil if empty. escape % to org-capture"
  (let ((s (string-trim (read-string prompt))))
    (unless (string-empty-p s)
      (replace-regexp-in-string "%" "\\%" s t t))))

(defun my/org-contacts--read-birthday ()
  "reads dd/mm or dd/mm/aaaa and returns AAAA-MM-DD. without year, uses 1904"
  (let (result)
    (while (not result)
      (let ((s (string-trim
                (read-string "Anniversary (DD/MM or DD/MM/AAAA): "))))
        (if (string-empty-p s)
            (setq result 'skip)
          (if (string-match
               "\\`\\([0-9]\\{1,2\\}\\)/\\([0-9]\\{1,2\\}\\)\\(?:/\\([0-9]\\{4\\}\\)\\)?\\'" s)
              (let ((d (string-to-number (match-string 1 s)))
                    (m (string-to-number (match-string 2 s)))
                    (y (if (match-string 3 s)
                           (string-to-number (match-string 3 s))
                         1904)))
                (if (calendar-date-is-valid-p (list m d y))
                    (setq result (format "%04d-%02d-%02d" y m d))
                  (message "inexistent date: %s" s)
                  (sit-for 1.5)))
            (message "invalid format: %s" s)
            (sit-for 1.5)))))
    (unless (eq result 'skip) result)))

(defun my/org-contacts-capture-template ()
  "mount the entry of the contact only with the filled fields"
  (let* ((name (or (my/org-contacts--read "Nome: ")
                   (user-error "O nome é obrigatório")))
         (props (seq-filter
                 #'cdr
                 (list (cons "EMAIL"    (my/org-contacts--read "Email: "))
                       (cons "PHONE"    (my/org-contacts--read "Telephone: "))
                       (cons "BIRTHDAY" (my/org-contacts--read-birthday))
                       (cons "NICKNAME" (my/org-contacts--read "Nickname: "))
                       (cons "ADDRESS"  (my/org-contacts--read "Address: "))
                       (cons "NOTE"     (my/org-contacts--read "Note: "))))))
    (concat "* " name "\n"
            (when props
              (concat ":PROPERTIES:\n"
                      (mapconcat (lambda (p)
                                   (format ":%-9s %s" (concat (car p) ":") (cdr p)))
                                 props "\n")
                      "\n:END:\n"))
            "%?")))

(with-eval-after-load 'org-capture
  (add-to-list 'org-capture-templates
               '("c" "Contato" entry
                 (file+headline "~/org/contacts.org" "Contacts")
                 (function my/org-contacts-capture-template)
                 :empty-lines 0)))

(use-package org-roam
  :init
  (make-directory (expand-file-name "roam" org-directory) t)
  :custom
  (org-roam-directory (file-truename (expand-file-name "roam" org-directory)))
  (org-roam-node-display-template
   (concat "${title:*} " (propertize "${tags:25}" 'face 'org-tag)))
  (org-roam-capture-templates
   '(("d" "Concept" plain "%?"
      :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                         "#+title: ${title}\n#+filetags: :concept:\n")
      :unnarrowed t)
     ("p" "Paper" plain
      "- Authors :: %^{Authors}\n- Venue :: %^{Venue and year}\n\n* Problem\n%?\n* Idea\n\n* Evidence\n\n* Limitations\n\n* My questions\n"
      :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                         ":PROPERTIES:\n:ROAM_REFS: %^{DOI or URL}\n:END:\n#+title: ${title}\n#+filetags: :paper:\n")
      :unnarrowed t)))
  :bind (("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n b" . org-roam-buffer-toggle)
         ("C-c n s" . my/roam-search))
  :config
  (org-roam-db-autosync-mode 1))

(defun my/roam-search (regexp)
  "Search the full text of all org-roam notes for REGEXP."
  (interactive "sSearch notes: ")
  (require 'org-roam)
  (require 'grep)
  (grep-compute-defaults)
  (rgrep regexp "*.org" org-roam-directory))

  (add-hook 'emacs-startup-hook (lambda () (mu4e t)))
  (with-eval-after-load 'mu4e
    (add-hook 'mu4e-index-updated-hook #'my/alerts-refresh-count))
  (run-with-timer 30 300 #'my/alerts-refresh-count)

  (add-hook 'emacs-startup-hook
            (lambda ()
              (org-agenda nil "u")
              (delete-other-windows)))
