;; -*- lexical-binding: t; -*-

(defvar ls/cache-directory (expand-file-name ".cache/" user-emacs-directory)
  "Directory used for cached files")
(defvar ls/templates-directory (expand-file-name "templates/" user-emacs-directory)
  "Directory used for templates")

(setq byte-compile-warnings nil)

(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(push '(fullscreen . maximized) default-frame-alist)

(setopt package-user-dir (expand-file-name "packages/elpa" ls/cache-directory))
(startup-redirect-eln-cache (expand-file-name "packages/eln/" ls/cache-directory))
(setopt package-gnupghome-dir (expand-file-name "packages/gnupg" ls/cache-directory))
