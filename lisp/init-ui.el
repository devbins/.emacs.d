;;; init-ui.el --- -*- lexical-binding: t no-byte-compile: t; -*-
;;
;; Filename: init-ui.el
;; Description:
;; Author: devbins
;; Maintainer:
;; Copyright (C) 2019 devbins
;; Created: Wed Feb 12 19:19:57 2020 (+0800)
;; Version:
;; Package-Requires: ()
;; Last-Updated:
;;           By:
;;     Update #: 318
;; URL:
;; Doc URL:
;; Keywords:
;; Compatibility:
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Commentary:
;;
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Change Log:
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or (at
;; your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <https://www.gnu.org/licenses/>.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;;; Code:


;; Logo
(setq fancy-splash-image nil)

(setq-default cursor-in-non-selected-windows nil)
(setq highlight-nonselected-windows nil)

(setq fast-but-imprecise-scrolling t)
(setq redisplay-skip-fontification-on-input t)

;; Title
(setq frame-title-format '("Emacs - %b")
      icon-title-format frame-title-format)

(when sys/mac-x-p
  (add-to-list 'default-frame-alist '(ns-transparent-titlebar . t))
  (add-to-list 'default-frame-alist '(ns-appearance . dark))
  (add-hook 'server-after-make-frame-hook
            (lambda ()
              (if (display-graphic-p)
                  (menu-bar-mode 1)
                (menu-bar-mode -1))))
  (add-hook 'after-load-theme-hook
            (lambda ()
              (let ((bg (frame-parameter nil 'background-mode)))
                (set-frame-parameter nil 'ns-appearance bg)
                (setcdr (assq 'ns-appearance default-frame-alist) bg)))))

;; Inhibit resizing frame
(setq frame-inhibit-implied-resize t
      frame-resize-pixelwise t)

;; Theme
(use-package doom-themes
  :custom-face
  (doom-modeline-buffer-file ((t (:inherit (mode-line bold)))))
  :custom
  (doom-themes-treemacs-theme "doom-colors")
  :init (load-theme 'doom-one)
  :config
  (when (featurep 'nerd-icons)
    (with-eval-after-load 'lsp-treemacs
      (doom-themes-treemacs-config))))

(use-package flucui-themes)

(use-package doom-modeline
  :hook (after-init . doom-modeline-mode)
  :init
  (setq doom-modeline-icon (display-graphic-p)
        doom-modeline-minor-modes t)
  ;; prevent flash of unstyled modeline at startup
  (unless after-init-time
    (setq-default mode-line-format nil))
  :config
  (require 'color)

  ;; Evil 状态图标与配色：(state icon bg fg)
  (defvar my-ml-evil-specs
    '((normal   "[  ]" "#7aa2f7" "black")
      (insert   "[  ]" "#9ece6a" "black")
      (visual   "[  ]" "#e0af68" "black")
      (replace  "[  ]" "#f7768e" "black")
      (motion   "[  ]" "#bb9af7" "black")
      (operator "[  ]" "#ff9e64" "black")
      (emacs    "[  ]" "#9d7cd8" "black"))
    "Evil 状态对应的图标与配色.")

  (defvar my-ml-file-bg  "#3b4261"
    "文件名段底色.")
  (defvar my-ml-matches-bg "#4e628c"
    "匹配/大小段底色（左侧第 2 阶）.")
  (defvar my-ml-mode-bg  "#303850"
    "主模式段底色（右侧第 1 阶）.")
  (defvar my-ml-vcs-bg   "#3e4d6e"
    "Git 分支段底色（右侧第 2 阶）.")
  (defvar my-ml-check-bg "#4e628c"
    "语法检查段底色（右侧第 3 阶）.")

  (defvar my-ml--evil-active-alist nil)
  (defvar my-ml--evil-inactive-alist nil)
  (defvar my-ml--evil-default-active "")
  (defvar my-ml--evil-default-inactive "")
  (defvar my-ml--evil-to-matches-active-alist nil)
  (defvar my-ml--evil-to-matches-default-active "")
  (defvar my-ml--evil-to-matches-inactive "")
  (defvar my-ml--evil-to-file-active-alist nil)
  (defvar my-ml--evil-to-file-default-active "")
  (defvar my-ml--evil-to-file-inactive "")
  (defvar my-ml--matches-spc-active " ")
  (defvar my-ml--matches-spc-inactive " ")
  (defvar my-ml--matches-left-active "")
  (defvar my-ml--matches-left-inactive "")
  (defvar my-ml--matches-right-active "")
  (defvar my-ml--matches-right-inactive "")
  (defvar my-ml--matches-shown nil)
  (defvar my-ml--file-spc-active " ")
  (defvar my-ml--file-spc-inactive " ")
  (defvar my-ml--file-left-active "")
  (defvar my-ml--file-left-inactive "")
  (defvar my-ml--file-right-active "")
  (defvar my-ml--file-right-inactive "")
  (defvar my-ml--mode-left-active "")
  (defvar my-ml--mode-left-inactive "")
  (defvar my-ml--vcs-left-active "")
  (defvar my-ml--vcs-left-inactive "")
  (defvar my-ml--check-from-vcs-active "")
  (defvar my-ml--check-from-vcs-inactive "")
  (defvar my-ml--check-from-mode-active "")
  (defvar my-ml--check-from-mode-inactive "")

  (defun my-ml--hex-to-rgb (color)
    "将 COLOR 解析为 (R G B)（范围 0..255），优先直解 #RRGGBB 以规避 TTY 色彩量化."
    (if (and (stringp color)
             (string-match
              "^#\\([0-9a-fA-F]\\{2\\}\\)\\([0-9a-fA-F]\\{2\\}\\)\\([0-9a-fA-F]\\{2\\}\\)$"
              color))
        (list (string-to-number (match-string 1 color) 16)
              (string-to-number (match-string 2 color) 16)
              (string-to-number (match-string 3 color) 16))
      (if-let* ((rgb (and (stringp color) (color-name-to-rgb color))))
          (mapcar (lambda (c) (min 255 (max 0 (round (* c 255))))) rgb)
        '(0 0 0))))

  (defun my-ml--blend (c1 c2 alpha)
    "线性混合 C1 与 C2，ALPHA=1.0 返回 C1，ALPHA=0.0 返回 C2."
    (let* ((rgb1 (my-ml--hex-to-rgb c1))
           (rgb2 (my-ml--hex-to-rgb c2))
           (mix (lambda (a b)
                  (min 255 (max 0 (round (+ (* alpha a) (* (- 1.0 alpha) b))))))))
      (format "#%02x%02x%02x"
              (funcall mix (nth 0 rgb1) (nth 0 rgb2))
              (funcall mix (nth 1 rgb1) (nth 1 rgb2))
              (funcall mix (nth 2 rgb1) (nth 2 rgb2)))))

  (defun my-ml--resolve-bg (face)
    "获取 FACE 背景色，未指定时回退为 #000000."
    (let ((c (face-background face nil t)))
      (if (and (stringp c) (not (string-prefix-p "unspecified" c)))
          c
        "#000000")))

  (defun my-ml-setup (&rest _)
    "配置 Evil、文件与右侧各段 face，并预构建一阶分层次 Powerline 箭头缓存."
    (dolist (f '(mode-line mode-line-inactive))
      (set-face-attribute f nil :slant 'normal :box nil :underline nil))
    (set-face-attribute 'doom-modeline nil :slant 'normal :weight 'normal)
    (let* ((base-bg (my-ml--resolve-bg 'mode-line))
           (inact-bg (my-ml--resolve-bg 'mode-line-inactive))
           (normal-bg (nth 2 (assq 'normal my-ml-evil-specs)))
           (inact-evil-bg  (my-ml--blend normal-bg inact-bg 0.35))
           (inact-matches-bg (my-ml--blend my-ml-matches-bg inact-bg 0.48))
           (inact-file-bg  (my-ml--blend my-ml-file-bg inact-bg 0.50))
           (inact-mode-bg  (my-ml--blend my-ml-mode-bg inact-bg 0.50))
           (inact-vcs-bg   (my-ml--blend my-ml-vcs-bg inact-bg 0.55))
           (inact-check-bg (my-ml--blend my-ml-check-bg inact-bg 0.60))
           (matches-fg (if (> (apply #'+ (my-ml--hex-to-rgb my-ml-matches-bg)) 384)
                           "#1b2229"
                         "#e0e6f8"))
           (inact-evil-fg (if (> (apply #'+ (my-ml--hex-to-rgb inact-evil-bg)) 384)
                              "#333333"
                            "#b4c2e0"))
           (make-arrow
            (lambda (name dir c-left c-right)
              (let ((glyph (if (eq dir 'left) "" ""))
                    (fg (if (eq dir 'left) c-left c-right))
                    (bg (if (eq dir 'left) c-right c-left))
                    (face (intern (format "my-ml-arrow-%s" name))))
                (unless (facep face) (make-face face))
                (set-face-attribute face nil
                                    :inherit 'doom-modeline
                                    :weight 'bold :slant 'normal
                                    :foreground fg :background bg)
                (propertize glyph 'face face)))))
      (pcase-dolist (`(,face . ,bg)
                     `((my-ml-matches-pill-inactive . ,inact-matches-bg)
                       (my-ml-file-pill             . ,my-ml-file-bg)
                       (my-ml-file-pill-inactive    . ,inact-file-bg)
                       (my-ml-mode-pill             . ,my-ml-mode-bg)
                       (my-ml-mode-pill-inactive    . ,inact-mode-bg)
                       (my-ml-vcs-pill              . ,my-ml-vcs-bg)
                       (my-ml-vcs-pill-inactive     . ,inact-vcs-bg)
                       (my-ml-check-pill            . ,my-ml-check-bg)
                       (my-ml-check-pill-inactive   . ,inact-check-bg)))
        (unless (facep face) (make-face face))
        (set-face-attribute face nil :background bg :slant 'normal))
      (unless (facep 'my-ml-matches-pill) (make-face 'my-ml-matches-pill))
      (set-face-attribute 'my-ml-matches-pill nil
                          :background my-ml-matches-bg :foreground matches-fg :slant 'normal)
      (unless (facep 'my-ml-evil-inactive) (make-face 'my-ml-evil-inactive))
      (set-face-attribute 'my-ml-evil-inactive nil
                          :inherit 'doom-modeline
                          :weight 'bold :slant 'normal
                          :background inact-evil-bg :foreground inact-evil-fg)
      (setq my-ml--evil-active-alist nil
            my-ml--evil-inactive-alist nil
            my-ml--evil-to-matches-active-alist nil
            my-ml--evil-to-file-active-alist nil)
      (pcase-dolist (`(,state ,icon ,bg ,fg) my-ml-evil-specs)
        (let ((face (intern (format "doom-modeline-evil-%s-state" state))))
          (unless (facep face) (make-face face))
          (set-face-attribute face nil
                              :inherit 'doom-modeline
                              :weight 'bold :slant 'normal
                              :background bg :foreground fg)
          (push (cons state (propertize icon 'face face))
                my-ml--evil-active-alist)
          (push (cons state (propertize icon 'face 'my-ml-evil-inactive))
                my-ml--evil-inactive-alist)
          (push (cons state (funcall make-arrow (format "%s-mat" state) 'left bg my-ml-matches-bg))
                my-ml--evil-to-matches-active-alist)
          (push (cons state (funcall make-arrow (format "%s-file" state) 'left bg my-ml-file-bg))
                my-ml--evil-to-file-active-alist)))
      (setq my-ml--evil-default-active
            (propertize "[  ]" 'face 'doom-modeline-evil-normal-state)
            my-ml--evil-default-inactive
            (propertize "[  ]" 'face 'my-ml-evil-inactive)
            my-ml--evil-to-matches-default-active
            (funcall make-arrow 'default-mat 'left normal-bg my-ml-matches-bg)
            my-ml--evil-to-matches-inactive
            (funcall make-arrow 'evil-mat-inact 'left inact-evil-bg inact-matches-bg)
            my-ml--evil-to-file-default-active
            (funcall make-arrow 'default-file 'left normal-bg my-ml-file-bg)
            my-ml--evil-to-file-inactive
            (funcall make-arrow 'evil-file-inact 'left inact-evil-bg inact-file-bg)
            my-ml--matches-spc-active      (propertize " " 'face 'my-ml-matches-pill)
            my-ml--matches-spc-inactive    (propertize " " 'face 'my-ml-matches-pill-inactive)
            my-ml--matches-left-active     (funcall make-arrow 'mat-l-act   'left base-bg my-ml-matches-bg)
            my-ml--matches-left-inactive   (funcall make-arrow 'mat-l-inact 'left inact-bg inact-matches-bg)
            my-ml--matches-right-active    (funcall make-arrow 'mat-r-act   'left my-ml-matches-bg my-ml-file-bg)
            my-ml--matches-right-inactive  (funcall make-arrow 'mat-r-inact 'left inact-matches-bg inact-file-bg)
            my-ml--file-spc-active         (propertize " " 'face 'my-ml-file-pill)
            my-ml--file-spc-inactive      (propertize " " 'face 'my-ml-file-pill-inactive)
            my-ml--file-left-active       (funcall make-arrow 'file-l-act   'left  base-bg my-ml-file-bg)
            my-ml--file-left-inactive     (funcall make-arrow 'file-l-inact 'left  inact-bg inact-file-bg)
            my-ml--file-right-active      (funcall make-arrow 'file-r-act   'left  my-ml-file-bg base-bg)
            my-ml--file-right-inactive    (funcall make-arrow 'file-r-inact 'left  inact-file-bg inact-bg)
            my-ml--mode-left-active       (funcall make-arrow 'mode-l-act   'right base-bg my-ml-mode-bg)
            my-ml--mode-left-inactive     (funcall make-arrow 'mode-l-inact 'right inact-bg inact-mode-bg)
            my-ml--vcs-left-active        (funcall make-arrow 'vcs-l-act    'right my-ml-mode-bg my-ml-vcs-bg)
            my-ml--vcs-left-inactive      (funcall make-arrow 'vcs-l-inact  'right inact-mode-bg inact-vcs-bg)
            my-ml--check-from-vcs-active   (funcall make-arrow 'chk-vcs-act  'right my-ml-vcs-bg my-ml-check-bg)
            my-ml--check-from-vcs-inactive (funcall make-arrow 'chk-vcs-ina  'right inact-vcs-bg inact-check-bg)
            my-ml--check-from-mode-active  (funcall make-arrow 'chk-mod-act  'right my-ml-mode-bg my-ml-check-bg)
            my-ml--check-from-mode-inactive (funcall make-arrow 'chk-mod-ina 'right inact-mode-bg inact-check-bg))))

  (my-ml-setup)
  (advice-add 'enable-theme :after #'my-ml-setup)

  ;; 定制 modals（Evil 图标），并用 advice 为内置段添加分层次底色与一阶箭头
  (doom-modeline-def-segment modals
    (setq my-ml--matches-shown nil)
    (when doom-modeline-modal
      (let ((state (and (boundp 'evil-state) evil-state)))
        (if (doom-modeline--active)
            (or (cdr (assq state my-ml--evil-active-alist))
                my-ml--evil-default-active)
          (or (cdr (assq state my-ml--evil-inactive-alist))
              my-ml--evil-default-inactive)))))

  (defun my-ml--evil-arrow (active-alist default-active inactive-arrow)
    "返回当前 Evil 状态对应的右侧一阶箭头."
    (if (doom-modeline--active)
        (let ((state (and (boundp 'evil-state) evil-state)))
          (or (cdr (assq state active-alist))
              default-active))
      inactive-arrow))

  (defun my-ml--paint-bg (str pill-act pill-inact)
    "复制 STR 并为其叠加激活/非激活底色 face，不修改原缓存字符串."
    (if (and (stringp str) (not (string-empty-p str)))
        (let ((out (copy-sequence str)))
          (add-face-text-property 0 (length out)
                                  (if (doom-modeline--active) pill-act pill-inact)
                                  nil out)
          out)
      str))

  (defun my-ml--wrap-pill (str pill-act pill-inact left-act right-act left-inact right-inact
                               &optional spc-act spc-inact)
    "为非空 modeline 段 STR 添加底色与左右一阶 Powerline 箭头."
    (if (and (stringp str) (not (string-empty-p str)))
        (let ((out (my-ml--paint-bg str pill-act pill-inact)))
          (if (doom-modeline--active)
              (concat left-act out spc-act right-act)
            (concat left-inact out spc-inact right-inact)))
      str))

  (defun my-ml--wrap-buffer-info (str)
    "为内置 `buffer-info' 段添加一阶箭头与底色."
    (let ((from-matches my-ml--matches-shown))
      (setq my-ml--matches-shown nil)
      (my-ml--wrap-pill str
                        'my-ml-file-pill 'my-ml-file-pill-inactive
                        (cond (from-matches nil)
                              (doom-modeline-modal
                               (my-ml--evil-arrow my-ml--evil-to-file-active-alist
                                                  my-ml--evil-to-file-default-active
                                                  my-ml--evil-to-file-inactive))
                              (t my-ml--file-left-active))
                        my-ml--file-right-active
                        (cond (from-matches nil)
                              (doom-modeline-modal my-ml--evil-to-file-inactive)
                              (t my-ml--file-left-inactive))
                        my-ml--file-right-inactive
                        my-ml--file-spc-active
                        my-ml--file-spc-inactive)))

  (defun my-ml--wrap-matches (str)
    "为内置 `matches' 段添加一阶箭头与底色."
    (if (and (stringp str) (not (string-match-p "\\`[[:space:]]*\\'" str)))
        (let* ((active (doom-modeline--active))
               (out (my-ml--paint-bg str 'my-ml-matches-pill 'my-ml-matches-pill-inactive))
               (spc (if active my-ml--matches-spc-active my-ml--matches-spc-inactive))
               (left (if doom-modeline-modal
                         (my-ml--evil-arrow my-ml--evil-to-matches-active-alist
                                            my-ml--evil-to-matches-default-active
                                            my-ml--evil-to-matches-inactive)
                       (if active my-ml--matches-left-active my-ml--matches-left-inactive)))
               (right (if active my-ml--matches-right-active my-ml--matches-right-inactive)))
          (setq my-ml--matches-shown t)
          (concat left
                  (unless (string-prefix-p " " str) spc)
                  out
                  (unless (string-suffix-p " " str) spc)
                  right))
      (setq my-ml--matches-shown nil)
      str))

  (defun my-ml--wrap-major-mode (str)
    "为内置 `major-mode' 段添加左侧一阶箭头与底色，保证右侧至少有一个箭头."
    (my-ml--wrap-pill str
                      'my-ml-mode-pill 'my-ml-mode-pill-inactive
                      my-ml--mode-left-active nil
                      my-ml--mode-left-inactive nil))

  (defun my-ml--wrap-process (str)
    "为内置 `process' 段统一主模式区底色，保证右侧衔接连续."
    (my-ml--paint-bg str 'my-ml-mode-pill 'my-ml-mode-pill-inactive))

  (defun my-ml--wrap-vcs (str)
    "为内置 `vcs' 段添加左侧一阶箭头与底色."
    (my-ml--wrap-pill str
                      'my-ml-vcs-pill 'my-ml-vcs-pill-inactive
                      my-ml--vcs-left-active nil
                      my-ml--vcs-left-inactive nil))

  (defun my-ml--wrap-check (str)
    "为内置 `check' 段添加左侧一阶箭头与底色."
    (let ((has-vcs (bound-and-true-p doom-modeline--vcs)))
      (my-ml--wrap-pill str
                        'my-ml-check-pill 'my-ml-check-pill-inactive
                        (if has-vcs my-ml--check-from-vcs-active my-ml--check-from-mode-active)
                        nil
                        (if has-vcs my-ml--check-from-vcs-inactive my-ml--check-from-mode-inactive)
                        nil)))

  (advice-add 'doom-modeline-segment--buffer-info :filter-return #'my-ml--wrap-buffer-info)
  (advice-add 'doom-modeline-segment--matches :filter-return #'my-ml--wrap-matches)
  (advice-add 'doom-modeline-segment--major-mode :filter-return #'my-ml--wrap-major-mode)
  (advice-add 'doom-modeline-segment--process :filter-return #'my-ml--wrap-process)
  (advice-add 'doom-modeline-segment--vcs :filter-return #'my-ml--wrap-vcs)
  (advice-add 'doom-modeline-segment--check :filter-return #'my-ml--wrap-check)

  (let ((byte-compile-warnings nil))
    (dolist (fn '(doom-modeline-segment--modals
                  my-ml--evil-arrow
                  my-ml--paint-bg
                  my-ml--wrap-pill
                  my-ml--wrap-buffer-info
                  my-ml--wrap-matches
                  my-ml--wrap-major-mode
                  my-ml--wrap-process
                  my-ml--wrap-vcs
                  my-ml--wrap-check))
      (unless (byte-code-function-p (symbol-function fn))
        (byte-compile fn)))))

;; A minor-mode menu for mode-line
(use-package minions
  :hook (doom-modeline-mode . minions-mode))

(use-package nerd-icons
  :config
  (when (and (display-graphic-p) (not (font-installed-p nerd-icons-font-family)))
    (nerd-icons-install-fonts t)))

;; Show native line numbers if possible, otherwise use `linum'
(if (fboundp 'display-line-numbers-mode)
    (use-package display-line-numbers
      :ensure nil
      :config (setq display-line-numbers-type 'relative)
      :hook (prog-mode . display-line-numbers-mode))
  (use-package linum-off
    :demand
    :defines linum-format
    :hook (after-init . global-linum-mode)
    :init (setq linum-format "%4d ")
    :config
    ;; Highlight current line number
    (use-package hlinum
      :defines linum-highlight-in-all-buffersp
      :custom-face (linum-highlight-face ((t (:inherit default :background nil :foreground nil))))
      :hook (global-linum-mode . hlinum-activate)
      :init (setq linum-highlight-in-all-buffersp t))))

;; Suppress GUI features
(setq use-file-dialog nil
      use-dialog-box nil
      inhibit-startup-screen t
      inhibit-startup-echo-area-message t)

;; Display dividers between windows
(setq window-divider-default-places t
      window-divider-default-bottom-width 1
      window-divider-default-right-width 1)
(add-hook 'window-setup-hook #'window-divider-mode)

(when sys/macp
  ;; Render thinner fonts
  (setq ns-use-thin-smoothing t)
  ;; Don't open a file in a new frame
  (setq ns-pop-up-frames nil))

;; Don't use GTK+ tooltip
(when (boundp 'x-gtk-use-system-tooltips)
  (setq x-gtk-use-system-tooltips nil))

;;beacon
(use-package beacon
  :defer t
  :if (display-graphic-p)
  :diminish
  :hook (after-init . beacon-mode)
  :config
  ;; only flash on window/buffer changes...
  (setq beacon-blink-when-window-changes t
        ;; ... don't be excessive:
        beacon-blink-when-point-moves-vertically nil
        beacon-blink-duration .5       ; default .3
        beacon-blink-delay .2          ; default .3
        beacon-size 20))

(defvar active-transparency 80
  "A value from the range (0..100), in increasing opacity, which describes the
transparency level of a frame when it's active or selected. Transparency
can be toggled through `toggle-transparency'.")

(defvar inactive-transparency 75
  "A value from the range (0..100), in increasing opacity, which describes the
transparency level of a frame when it's inactive or deselected. Transparency
can be toggled through `toggle-transparency'.")


(defun toggle-transparency (&optional frame)
  "Toggle between transparent and opaque state for FRAME.
If FRAME is nil, it defaults to the selected frame."
  (interactive)
  (let ((alpha (frame-parameter frame 'alpha))
        (dotfile-setting (cons active-transparency
                               inactive-transparency)))
    (if (equal alpha dotfile-setting)
        (disable-transparency frame)
      (enable-transparency frame dotfile-setting))))

(defun enable-transparency (&optional frame alpha)
  "Enable transparency for FRAME.
If FRAME is nil, it defaults to the selected frame.
ALPHA is a pair of active and inactive transparency values. The
default value for ALPHA is based on
`active-transparency' and
`inactive-transparency'."
  (interactive)
  (let ((alpha-setting (or alpha
                           (cons active-transparency
                                 inactive-transparency))))
    (set-frame-parameter frame 'alpha alpha-setting)))

(defun disable-transparency (&optional frame)
  "Disable transparency for FRAME.
If FRAME is nil, it defaults to the selected frame."
  (interactive)
  (set-frame-parameter frame 'alpha '(100 . 100)))

(defun increase-transparency (&optional frame)
  "Increase transparency for FRAME.
If FRAME is nil, it defaults to the selected frame."
  (interactive)
  (let* ((current-alpha (or (car (frame-parameter frame 'alpha)) 100))
         (increased-alpha (- current-alpha 5)))
    (when (>= increased-alpha frame-alpha-lower-limit)
      (set-frame-parameter frame 'alpha
                           (cons increased-alpha increased-alpha)))))

(defun decrease-transparency (&optional frame)
  "Decrease transparency for FRAME.
If FRAME is nil, it defaults to the selected frame."
  (interactive)
  (let* ((current-alpha (or (car (frame-parameter frame 'alpha)) 100))
         (decreased-alpha (+ current-alpha 5)))
    (when (<= decreased-alpha 100)
      (set-frame-parameter frame 'alpha
                           (cons decreased-alpha decreased-alpha)))))

;; Fonts
(when (display-graphic-p)
  ;; Set default font
  (cl-loop for font in '("Maple Mono NF CN" "Iosevka Mono" "LXGW WenKai Mono" "Sarasa Mono SC" "SF Mono" "JetBrains Mono" "Source Code Pro" "Fira Code"
                         "Menlo" "Monaco" "DejaVu Sans Mono" "Consolas")
           when (font-installed-p font)
           return (set-face-attribute 'default nil :font (font-spec :family font :slant 'italic :size 18)))

  (cl-loop for font in '("Apple Symbols" "Segoe UI Symbol" "Symbola" "Symbol" "icons-in-terminal")
           when (font-installed-p font)
           return (set-fontset-font t 'symbol (font-spec :family font) nil 'prepend))

  (cl-loop for font in '("Noto Color Emoji" "Apple Color Emoji" "Segoe UI Emoji")
           when (font-installed-p font)
           return (set-fontset-font t 'emoji (font-spec :family font) nil 'prepend))

  ;; Specify font for Chinese characters
  (cl-loop for font in '("LXGW WenKai Mono" "Maple Mono NF CN" "STKaiti" "Xingkai SC" "LingWai SC" "HanziPen SC" "WenQuanYi Micro Hei" "Microsoft Yahei")
           when (font-installed-p font)
           return (dolist (charset '(han symbol bopomofo kana)) (set-fontset-font t charset (font-spec :family font :slant 'normal)))))

(setq initial-frame-alist '((fullscreen . maximized)))

;; Display dividers between windows
(setq window-divider-default-places 'right-only
      window-divider-default-right-width 1)
(add-hook 'window-setup-hook #'window-divider-mode)

;; fix chinese & english can't sync scale
(use-package default-text-scale
  :hook (after-init . default-text-scale-mode))

;; Scrolling
;; Scroll one line at a time (less "jumpy" than defaults)
(setq hscroll-step 1
      hscroll-margin 2
      scroll-step 1
      scroll-margin 0
      scroll-conservatively 100000
      scroll-preserve-screen-position t
      auto-window-vscroll nil
      ;; mouse
      mouse-wheel-scroll-amount-horizontal 1
      mouse-wheel-progressive-speed nil)

;; Smooth scrolling
(when (fboundp 'pixel-scroll-precision-mode) ;; 29+
  (use-package ultra-scroll
    :hook (after-init . ultra-scroll-mode)))

;; Child frame
(when (childframe-workable-p)
  (use-package posframe
    :hook (after-load-theme . posframe-delete-all)
    :init
    (defface posframe-border
      `((t (:inherit region)))
      "Face used by the `posframe' border."
      :group 'posframe)

    :config
    (with-no-warnings
      (defun my-posframe--prettify-frame (&rest _)
        (set-face-background 'fringe nil posframe--frame))
      (advice-add #'posframe--create-posframe :after #'my-posframe--prettify-frame)

      (defun posframe-poshandler-frame-center-near-bottom (info)
        (cons (/ (- (plist-get info :parent-frame-width)
                    (plist-get info :posframe-width))
                 2)
              (/ (+ (plist-get info :parent-frame-height)
                    (* 2 (plist-get info :font-height)))
                 2))))))

(use-package shrface
  :config
  (shrface-basic)
  (shrface-trial)
  (setq shrface-href-versatile t))

(provide 'init-ui)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; init-ui.el ends here
