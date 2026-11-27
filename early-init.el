;; -*- lexical-binding: t; -*-
(setq inhibit-splash-screen t
      inhibit-startup-buffer-menu t
      inhibit-startup-message t
      inhibit-startup-screen t
      inhibit-x-resources t
      initial-buffer-choice nil
      ring-bell-function 'ignore
      use-file-dialog t
      use-short-answers t)

(add-to-list 'initial-frame-alist '(fullscreen . maximized))

;; distribution files in /usr/share/emacs/site-lisp are loaded as source
;; before init.el and predate the Emacs 31 cookie check. They are
;; RPM-owned, so suppress the warning instead of editing them.
(setq warning-suppress-types '((files missing-lexbind-cookie)))
