;; -*- lexical-binding: t; -*-
(setq gc-cons-threshold most-positive-fixnum
      package-enable-at-startup nil
      inhibit-startup-screen t
      inhibit-startup-message t
      inhibit-startup-echo-area-message user-login-name)
(menu-bar-mode -1)
(tool-bar-mode -1)
(scroll-bar-mode -1)
(put 'dired-find-alternate-file 'disabled nil)
