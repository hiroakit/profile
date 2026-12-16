;;; init.el --- Initialize Emacs -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2020 Hiroaki ENDOH
;;
;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Initialization file for Emacs
;; You should compile using the following command:
;; Example: $emacs --batch -f batch-byte-compile init.el
;;

;;; Code:
;;
;; this enables this running method
;;   emacs -q -l path/to/your/.emacs.d/init.el

;; ネイティブコンパイル時にmacOS SDKのシステムライブラリを参照する。
(when (eq system-type 'darwin)
  (with-eval-after-load 'comp
    (when-let* ((sdk (car (process-lines "/usr/bin/xcrun"
                                       "--sdk" "macosx" "--show-sdk-path"))))
      (add-to-list 'native-comp-driver-options
                   (concat "-Wl,-syslibroot," sdk)))))

;; Org 9.7 のネイティブコンパイルによる invalid-function エラーを回避する。
(with-eval-after-load 'comp-run
  (add-to-list 'native-comp-jit-compilation-deny-list ".*org-element.*"))

;;------------------------------------
;; 設定の変数
;;------------------------------------

(defgroup user-default-appearance nil
  "Customizations for the theme loader."
  :group nil)

(defcustom user-default-custom-theme 'modus-vivendi-tinted
  "The theme to be checked for availability and loaded."
  :type 'symbol
  :group 'user-default-appearance)

(defcustom user-default-font-name "Cica"
  "The font you want to use as the standard it in emacs frame"
  :type 'string
  :group 'user-default-appearance)

(defcustom user-default-font-size 18
  "The default font size to be used in the frame."
  :type 'integer
  :group 'user-default-appearance)

;;------------------------------------
;; キープリフィックス
;;
;; https://www.emacswiki.org/emacs/PrefixKey
;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Key-Binding-Commands.html
;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Prefix-Keys.html#index-define_002dprefix_002dcommand
;;------------------------------------

;; M-z zap-to-charは手元の環境では使わないのでプリフィックスコマンドに変える
(define-prefix-command 'my-prefix-command)
(global-set-key (kbd "M-z") 'my-prefix-command)

;;------------------------------------
;; Install leaf.el & configure
;;------------------------------------

(eval-and-compile
  (when (or load-file-name byte-compile-current-file)
    (setq user-emacs-directory
          (expand-file-name
           (file-name-directory (or load-file-name byte-compile-current-file))))))

(eval-and-compile
  (customize-set-variable
   'package-archives '(("melpa" . "https://melpa.org/packages/")
                       ("gnu"   . "https://elpa.gnu.org/packages/")
                       ("nongnu" . "https://elpa.nongnu.org/nongnu/")))
  ;; 通常起動では Emacs が init.el より先にパッケージを有効化する。
  ;; -q -l init.el や初回インストール時はここで有効化する。
  (unless (bound-and-true-p package--activated)
    (package-initialize))

  (unless (package-installed-p 'exec-path-from-shell)
    (package-refresh-contents)
    (package-install 'exec-path-from-shell))

  (unless (package-installed-p 'leaf)
    (package-refresh-contents)
    (package-install 'leaf))

  (require 'leaf))

(leaf leaf
  :config
  (leaf leaf-convert :ensure t)

  ;;
  ;; M-x leaf-tree-mode
  ;;
  (leaf leaf-tree
    :ensure t))

;; https://qiita.com/conao3/items/347d7e472afd0c58fbd7
(leaf cus-edit
  :doc "tools for customizing Emacs and Lisp packages"
  :tag "builtin" "faces" "help"
  :custom `((custom-file . ,(locate-user-emacs-file "custom.el"))))

(set-language-environment "Japanese")
(setq vc-follow-symlinks t)

;;-------------------------
;; 日本語入力
;;
;; ns-inline-patchのmac-input-method-modeにより、ミニバッファでは
;; 一時的に半角英数へ切り替え、抜けたら元の入力ソースへ戻す。
;; ns-inline-patchの無いEmacsでは何もしない。
;;-------------------------
(when (fboundp 'mac-input-method-mode)
  (mac-input-method-mode 1))

(defun hp-org-on-heading-star-p ()
  "Return non-nil when point is on any of the stars starting an Org heading."
  (and (eq (char-after) ?*)
       (save-excursion
         (skip-chars-backward "*")
         (and (bolp) (looking-at-p org-outline-regexp)))))

(defvar hp-org-speed-ime-state nil
  "Saved NS key routing while waiting for a speed command.")

(defun hp-org-speed-restore-ime ()
  (when hp-org-speed-ime-state
    (setq mac-keys-passed-to-system (car hp-org-speed-ime-state)
          mac-use-input-method-on-system t
          hp-org-speed-ime-state nil)))

(defun hp-org-speed-update-ime ()
  "Prepare NS key routing whenever point is on an Org heading star."
  (hp-org-speed-restore-ime)
  (when (and (eq window-system 'ns)
             (bound-and-true-p mac-input-method-mode)
             mac-use-input-method-on-system
             (derived-mode-p 'org-mode)
             org-use-speed-commands
             (hp-org-on-heading-star-p)
             (not (active-minibuffer-window))
             (not ns-put-text-p))
    ;; Prepare this even in ASCII: macOS can change the input source
    ;; between Emacs commands, including while another app has focus.
    ;; NS can send ordinary keys directly to Emacs and pass exceptions to
    ;; the system IME. Preserve other modifiers' routing as configured.
    (let ((ime-keys (seq-remove
                     (lambda (entry) (memq (car entry) (list 0 ns-shift-key-mask)))
                     mac-keys-passed-to-system)))
      (cl-loop for char from 32 to 126
               unless (cdr (assoc (char-to-string char) org-speed-commands))
               do (push (cons 0 char) ime-keys)
                  (push (cons ns-shift-key-mask char) ime-keys))
      (setq hp-org-speed-ime-state (list mac-keys-passed-to-system)
            mac-keys-passed-to-system ime-keys
            mac-use-input-method-on-system nil))))

(defun hp-org-speed-focus-change ()
  "Refresh routing for the window receiving keyboard input."
  (let ((frame (seq-find (lambda (frame)
                           (and (eq (window-system frame) 'ns)
                                (eq (frame-focus-state frame) t)))
                         (frame-list))))
    (if frame
        (with-selected-window (frame-selected-window frame)
          (hp-org-speed-update-ime))
      (hp-org-speed-restore-ime))))

(when (and (boundp 'mac-use-input-method-on-system)
           (boundp 'mac-keys-passed-to-system))
  (add-hook 'pre-command-hook #'hp-org-speed-restore-ime)
  (add-hook 'post-command-hook #'hp-org-speed-update-ime)
  (add-function :after after-focus-change-function #'hp-org-speed-focus-change))

;;-------------------------
;; フレームサイズ調整
;;-------------------------

(defun adjust-pos-and-size-of-current-frame-to-center ()
  "Center the frame with up to 90 columns within its monitor work area."
  (interactive)
  (when (and (display-graphic-p) (not (frame-parameter nil 'fullscreen)))
    (pcase-let* ((`(,left ,top ,work-width ,work-height) (frame-monitor-workarea))
                 (char-width (frame-char-width))
                 (extra-width (- (frame-outer-width) (frame-text-width)))
                 (extra-height (- (frame-outer-height) (frame-text-height)))
                 ;; Leave space around the frame on smaller displays.
                 (columns (max 1 (min 90 (/ (- (/ (* work-width 4) 5) extra-width)
                                              char-width))))
                 (width (* columns char-width))
                 (height (max 1 (- (/ (* work-height 4) 5) extra-height)))
                 (x (+ left (/ (- work-width width extra-width) 2)))
                 (y (+ top (/ (- work-height height extra-height) 2))))
      (set-frame-size nil width height t)
      (modify-frame-parameters nil `((left + ,x) (top + ,y))))))

;;-------------------------
;; 環境変数
;;
;; https://www.emacswiki.org/emacs/ExecPath
;; https://github.com/purcell/exec-path-from-shell
;;-------------------------

;; (dolist (x (split-string
;;             (shell-command-to-string "eval $(/usr/libexec/path_helper -s) && printf $PATH")
;;             path-separator))
;;   (print x))

(when (equal window-system 'ns)
  ;; zsh は .zprofile までで PATH が整うので対話用の .zshrc を省く。
  (when (equal (file-name-nondirectory (or (getenv "SHELL") "")) "zsh")
    (setq exec-path-from-shell-arguments '("-l")))
  (exec-path-from-shell-initialize))

;;-------------------------
;; サーバー
;;
;; emacsclientから接続できるようにサーバーを起動する。
;; GUI (Emacs.app) でもターミナル (emacs -nw) でも起動する。
;; 先に起動したEmacsがサーバーを持っている時は何もしない。
;;
;; emacsclientの使い方:
;;   emacsclient -n file   ... 起動済みのフレームでファイルを開く
;;   emacsclient -c file   ... 新しいGUIフレームで開く
;;   emacsclient -nw file  ... 端末内に新しいフレームを作って開く
;;   emacs --daemon        ... フレームを持たないEmacsをサーバーとして起動する
;;
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Emacs-Server.html
;;-------------------------

(leaf server
  :doc "Start the Emacs server for emacsclient"
  :tag "builtin"
  :require t
  :hook (emacs-startup-hook . he-server-start-unless-running)
  :preface
  (defun he-server-start-unless-running ()
    "Start the Emacs server unless another Emacs already serves it."
    (unless (server-running-p)
      (server-start))))

;;-------------------------
;; 警告音
;;-------------------------

;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Beeping.html
;; https://www.emacswiki.org/emacs/AlarmBell
(when (equal system-type 'windows-nt)
  ;; 何故かWindows 11でのビープ音は気になってしまったので鳴らないようにした
  (setq ring-bell-function 'ignore)

  ;; サウンドファイルを指定できるらしい
  ;; (setq ring-bell-function (lambda ()
  ;;                            (play-sound-file "/path/to/sound.wav")))
  )

;;-------------------------
;; バッファ
;;-------------------------

(defun my-copy-buffer-file-path ()
  "Copy the current buffer's absolute file path to the clipboard and kill ring."
  (interactive)
  (let ((file (buffer-file-name (or (buffer-base-buffer) (current-buffer)))))
    (unless file
      (user-error "このバッファはファイルに紐づいていません"))
    (let ((path (expand-file-name file)))
      (kill-new path)
      (gui-set-selection 'CLIPBOARD path)
      (message "コピーしました: %s" path)
      path)))

;; 選択範囲が有効な状態で文字を入力したら、その範囲を置き換える
(delete-selection-mode 1)

;; このバッファは消えると不便に思えたから消せないようにする
(with-current-buffer "*scratch*"
  (emacs-lock-mode 'kill))

;; このバッファは消えると不便に思えたから消せないようにする
(with-current-buffer "*Messages*"
  (emacs-lock-mode 'kill))

;;-------------------------
;; フォント
;;
;; M-: (font-xlfd-name (font-at (point)))
;; M-x describe-char
;;-------------------------

(when (member user-default-font-name (font-family-list))
  ;; フォント設定と関数:
  ;;   set-frame-font
  ;;   https://www.gnu.org/software/emacs/manual/html_node/elisp/Frame-Font.html
  ;;
  ;;   set-fontset-font
  ;;   https://www.gnu.org/software/emacs/manual/html_node/elisp/Fontsets.html#index-set_002dfontset_002dfont
  ;;
  ;;   set-face-attribute
  ;;   https://www.gnu.org/software/emacs/manual/html_node/elisp/Attribute-Functions.html#index-set_002dface_002dattribute
  ;;
  ;;   set-face-foreground
  ;;   https://www.gnu.org/software/emacs/manual/html_node/elisp/Attribute-Functions.html#index-set_002dface_002dforeground
  ;;
  ;; 注意:
  ;;   org-modeのテーブルの縦棒にset-face-attribute 'defaultで指定したフォントが当たらないことがある
  ;;   手元の環境ではload-themeをearly-init.elで実行したときにその事象に遭遇した
  ;;   暫定対応でorg-mode-hookでフェイスorg-tableに対してset-face-attributeで再度フォントを指定している

  ;; 第3引数tで既存のGUIフレームと、今後作成するフレームに適用する。
  ;; 省略すると現在のフレームだけに適用され、新規フレームは既定サイズになる。
  (set-frame-font (font-spec :family user-default-font-name :size user-default-font-size)
                  nil t)

  ;; set-face-attributeでdefaultに対してフォントを指定することが重要
  ;; ほかのことを調べたいので理由は追っていない
  ;; :heightでフォントサイズを変更できる
  ;; (set-face-attribute 'default nil :family user-default-font-name :height 240)

  ;; japanese-jisx0208はCharacter setsの１つ
  ;; M-x describe-launguage-environmentでjapaneseと入力するとCharacter setsを確認できる
  ;; font-specでsizeを指定しても反映されなかった
  ;; (set-fontset-font t 'japanese-jisx0208 (font-spec :family user-default-font-name))

  ;; 記号まわりで設定が必要になる...らしい
  ;; macOSでGUI付きEmacsを操作している際は特段困っていないためコメントアウトした
  ;; (setq use-default-font-for-symbols nil)
  )

;;-------------------------
;; スクロールバー
;;-------------------------

(when (fboundp 'scroll-bar-mode)
  (scroll-bar-mode -1))

;;-------------------------
;; ファイルタブ
;;-------------------------

(when (require 'tab-line nil t)
  (defvar-local hp-tab-pinned nil
    "Whether this file buffer is pinned in every window showing its tab.")
  (put 'hp-tab-pinned 'permanent-local t)

  (defun hp-tab-pinned-p (buffer)
    (buffer-local-value 'hp-tab-pinned buffer))

  (defun hp-tab-at-event (event)
    "Return the buffer of the file tab at EVENT."
    (pcase-let ((`(,text . ,index) (posn-string (event-start event))))
      (get-text-property index 'tab text)))

  (defun hp-toggle-tab-pin (&optional event)
    "Toggle the pin on the current file or the tab clicked with EVENT."
    (interactive (list (and (mouse-event-p last-input-event) last-input-event)))
    (let ((buffer (if event (hp-tab-at-event event) (window-buffer))))
      (unless (and (buffer-live-p buffer) (buffer-file-name buffer))
        (user-error "Select a file tab to pin"))
      (with-current-buffer buffer
        (setq hp-tab-pinned (not hp-tab-pinned)))
      ;; The label can change even when the tab order stays the same.
      (walk-windows (lambda (win) (set-window-parameter win 'tab-line-cache nil))
                    'no-minibuf t)
      (force-mode-line-update t)))

  (defun hp-tab-context-menu (event)
    "Show actions for the clicked tab without selecting it."
    (interactive "e")
    (let* ((buffer (hp-tab-at-event event))
           (pinned (hp-tab-pinned-p buffer))
           (menu (if pinned
                     '("タブ" ("タブ" ("ピン留めを解除" . toggle)))
                   '("タブ" ("タブ" ("ピン留め" . toggle) ("閉じる" . close))))))
      (pcase (x-popup-menu event menu)
        ('toggle (hp-toggle-tab-pin event))
        ('close (hp-close-file-tab buffer)))))

  (defun hp-file-tabs ()
    "List pinned files first, preserving the window's order in each group."
    (let ((files (seq-filter #'buffer-file-name
                             (if (fboundp 'tab-line-tabs-fixed-window-buffers)
                                 (tab-line-tabs-fixed-window-buffers)
                               (tab-line-tabs-window-buffers)))))
      (append (seq-filter #'hp-tab-pinned-p files)
              (seq-remove #'hp-tab-pinned-p files))))

  (defun hp-format-file-tab (buffer tabs)
    "Mark pinned tabs and hide their close buttons."
    (let ((tab-line-close-button-show (and (not (hp-tab-pinned-p buffer))
                                           tab-line-close-button-show)))
      (tab-line-tab-name-format-default buffer tabs)))

  (defun hp-close-file-tab (buffer)
    "Protect pinned files from tab close actions."
    (if (hp-tab-pinned-p buffer)
        (user-error "Unpin this tab first with C-c p")
      (kill-buffer buffer)))

  (setq tab-line-tabs-function #'hp-file-tabs
        tab-line-tab-name-function
        (lambda (buffer &optional _tabs)
          (concat (when (hp-tab-pinned-p buffer) "📌 ") (buffer-name buffer)))
        tab-line-tab-name-format-function #'hp-format-file-tab
        tab-line-new-button-show nil
        tab-line-close-tab-function #'hp-close-file-tab)
  (define-key tab-line-mode-map (kbd "C-c p") #'hp-toggle-tab-pin)
  (define-key tab-line-tab-map [tab-line down-mouse-1] #'tab-line-select-tab)
  (define-key tab-line-tab-map [tab-line down-mouse-3] #'hp-tab-context-menu)
  (define-key tab-line-tab-map [tab-line S-down-mouse-1] #'hp-toggle-tab-pin)
  (define-key tab-line-tab-map [tab-line S-mouse-1] #'ignore)
  (define-key tab-line-mode-map (kbd "C-<tab>") #'tab-line-switch-to-next-tab)
  (define-key tab-line-mode-map (kbd "C-S-<tab>") #'tab-line-switch-to-prev-tab)
  (add-hook 'find-file-hook #'tab-line-mode))

;;-------------------------
;; テーマ
;;-------------------------

(if (member user-default-custom-theme (custom-available-themes))
    (load-theme user-default-custom-theme t)
  ;; 細かく追えていないがEmacs v28.2 (Windows) において
  ;; modus-vivendi-deuteranopia を読もうとするとエラーになったので
  ;; 暫定対応として以下のコードを追加した
  (load-theme 'modus-vivendi t))

;;-------------------------
;; 文字コード
;;-------------------------

(set-default 'buffer-file-coding-system 'utf-8)

;;-------------------------
;; Startup Emacs
;;-------------------------

(leaf startup
;;   :preface
;;   (defun hiroakit/text-scale-up ()
;;     (interactive)
;;  (text-scale-increase 1))
;;   (defun hiroakit/text-scale-down ()
;;     (interactive)
;;  (text-scale-decrease 1))
;;   (defun hiroakit/text-scale-reset ()
;;     (interactive)
;;  (text-scale-set 0))
;;   :hook
;;   (emacs-startup-hook . (lambda ()
;;                        (message "Run emacs-startup-hook")
;;                        ;; Gen Shin Gothic Monospace
;;                        ;; Myrica M
;;                        ;; MotoyaLCedar
;;                        ;; HackGen Console
;;                        ;; Sarasa Mono J
;; ;;						  (hiroakit/typeface "Sarasa Mono J" 14)))
;;                        (hiroakit/typeface "MigMix 2M" 14)))
  :bind (("C-x p l" . package-list-packages)
         ("C-x w }" . maximize-window)
         ("C-x w {" . minimize-window)
         ("C-x t s" . text-scale-adjust)
         ("C-x t g s" . global-text-scale-adjust)
         ("C-x [" . cua-rectangle-mark-mode))
;;   (("C-<wheel-up>" . hiroakit/text-scale-up)
;;    ("C-<wheel-down>" . hiroakit/text-scale-down)
;;    ("<C-mouse-4>" . hiroakit/text-scale-up)
;;    ("<C-mouse-5>" . hiroakit/text-scale-down)
;;    ("M-0" . hiroakit/text-scale-reset)
;;    ("C-j" . goto-line)
;;    ("C-c t" . toggle-truncate-lines)
;;    ("C-c r" . rename-file))
  ;;:config
  ;;(setq eol-mnemonic-dos "(CRLF)")
  ;;(setq eol-mnemonic-mac "(CR)")
  ;;(setq eol-mnemonic-unix "(LF)"))  
  :custom `((inhibit-startup-screen . t)
            ;; (inhibit-startup-message . t)
            ;; (inhibit-startup-echo-area-message . t)
            ;; (initial-scratch-message . nil)
            (auto-save-list-file-prefix . ,(locate-user-emacs-file "backup/.saves-"))))

(leaf files
  :custom `((auto-save-file-name-transforms . '((".*" ,(locate-user-emacs-file "backup/") t)))
            (backup-directory-alist . '((".*" . ,(locate-user-emacs-file "backup"))
                                        (,tramp-file-name-regexp . nil)))))

;;-------------------------
;; Navigation
;;-------------------------

;; バッファ名の右クリックで一覧を開き、ボタンを離したときの切り替えを防ぐ。
(define-key mode-line-buffer-identification-keymap [mode-line down-mouse-3]
            #'mouse-buffer-menu)
(define-key mode-line-buffer-identification-keymap [mode-line mouse-3]
            #'ignore)

(leaf doom-modeline
  :ensure t
  :init
  (run-with-idle-timer 0.2 nil #'doom-modeline-mode 1)
  :custom `((doom-modeline-icon . nil)
            (doom-modeline-major-mode-icon . nil)
            (doom-modeline-major-mode-color-icon . nil)))

(leaf vertico
  :ensure t
  :custom (vertico-count . 10)
  :hook (after-init-hook . vertico-mode))

(leaf consult
  :ensure t
  :bind (("C-x C-x"   . consult-buffer)
         ("C-x 4 C-x" . consult-buffer-other-window)
         ("C-x r b"   . consult-bookmark)
         ("M-s f "    . consult-find)
         ;; ("C-x C-g" . consult-grep)
         ("C-x C-r"   . consult-recent-file))
  :config
  (consult-customize consult-buffer consult-recent-file
                     :preview-key "M-."))

(defun hp-open-in-split (command stay)
  "Read a direction and run COMMAND in a new window on that side.
If STAY is non-nil, reselect the original window after opening."
  (let* ((side (pcase (read-key "Split toward (← ↑ ↓ →): ")
                 ('left 'left)
                 ('right 'right)
                 ('up 'above)
                 ('down 'below)
                 (?\C-g (keyboard-quit))
                 (_ (user-error "Choose a direction with an arrow key"))))
         (origin (selected-window))
         (layout (current-window-configuration))
         (target (split-window origin nil side))
         (current-prefix-arg nil)
         completed)
    (unwind-protect
        (progn
          (select-window target)
          (call-interactively command)
          (when (and stay (window-live-p origin))
            (select-window origin))
          (setq completed t))
      (unless completed
        (set-window-configuration layout)))))

(defun hp-find-file-in-split (stay)
  "Open a file in the direction chosen with an arrow key.
With a prefix argument STAY, keep focus in the original window."
  (interactive "P")
  (hp-open-in-split #'find-file stay))

(defun hp-consult-buffer-in-split (stay)
  "Select a Consult candidate in the direction chosen with an arrow key.
With a prefix argument STAY, keep focus in the original window."
  (interactive "P")
  (hp-open-in-split #'consult-buffer stay))

(global-set-key (kbd "C-c f") #'hp-find-file-in-split)
(global-set-key (kbd "C-c b") #'hp-consult-buffer-in-split)

(defun hp-open-below (command stay)
  "Run COMMAND in a new window below the whole frame.
Restore the layout on cancellation or error.  With STAY, restore focus."
  (let ((layout (current-window-configuration))
        (origin (selected-window))
        (current-prefix-arg nil)
        completed)
    (unwind-protect
        (progn
          (select-window (split-root-window-below))
          (call-interactively command)
          (when (and stay (window-live-p origin))
            (select-window origin))
          (setq completed t))
      (unless completed
        (set-window-configuration layout)))))

(defun hp-consult-buffer-below (stay)
  "Select a buffer below the whole frame; cancel to restore the layout.
With a prefix argument STAY, keep focus in the original window."
  (interactive "P")
  (hp-open-below #'consult-buffer stay))

(defun hp-find-file-below (stay)
  "Open a file below the whole frame; cancel to restore the layout.
With a prefix argument STAY, keep focus in the original window."
  (interactive "P")
  (hp-open-below #'find-file stay))

(global-set-key (kbd "C-c B") #'hp-consult-buffer-below)
(global-set-key (kbd "C-c F") #'hp-find-file-below)

(leaf orderless
  :ensure t
  :custom `((completion-styles . '(orderless))))

(leaf recentf
  :hook (after-init-hook . recentf-mode))

;;-------------------------
;; ブックマーク
;; bookmark.el
;;-------------------------

(leaf bookmark
  :config (setq bookmark-save-flag 1))

;;-------------------------
;; UNDO/REDO
;;
;; https://www.emacswiki.org/emacs/UndoTree
;;-------------------------

(leaf undo-tree
  :ensure t
  :init (global-undo-tree-mode)
  :config (setq undo-tree-auto-save-history nil)
  :bind (("C-z" . undo)
         ("C-S-z" . redo)
         (:undo-tree-visualizer-mode-map
          :package undo-tree
          ("<escape>" . undo-tree-visualizer-quit)
          ("RET" . undo-tree-visualizer-quit))))

;;-------------------------
;; PROJECT
;;
;; project.el は Emacs 28 以降に同梱されているプロジェクト管理機能
;; プロジェクトのルートは .git などのVCディレクトリを遡って自動判定される
;;
;;   C-x p f   プロジェクト内のファイルを開く
;;   C-x p g   プロジェクト内をgrep
;;   C-x p p   別のプロジェクトに切り替える
;;   C-x p d   プロジェクトルートをdiredで開く
;;-------------------------

(leaf project
  :doc "Project management (built-in)"
  ;; project-vc-extra-root-markers は Emacs 29 で追加された
  :when (version<= "29.1" emacs-version)
  :custom `((project-vc-extra-root-markers . '(".project"
                                               "package.json"
                                               "Cargo.toml"
                                               "go.mod"
                                               "pyproject.toml"))))

;;-------------------------
;; PROJECT TREE
;;
;; treemacs はプロジェクトのフォルダ構成をサイドバーにツリー表示する
;;
;;   C-c t   ツリーの表示/非表示
;;   C-c 0   ツリーのウィンドウにカーソルを移す
;;   ?       ツリー上でキーバインド一覧を表示
;;-------------------------

(leaf treemacs
  :doc "Project tree sidebar"
  :ensure t
  :bind (("C-c t" . treemacs)
         ("C-c 0" . treemacs-select-window))
  :custom ((treemacs-width . 35)
           (treemacs-indentation . 2)
           ;; 画像アイコンを使わず文字でツリーを描く (doom-modelineの設定に合わせる)
           (treemacs-no-png-images . t)
           ;; ツリーが横に長いときに追従して見える位置までスクロールする
           (treemacs-recenter-after-file-follow . 'on-distance))
  :config
  ;; 開いているファイルに追従してツリーの選択位置を動かす
  (treemacs-follow-mode t)

  ;; ファイルの追加や削除を検知してツリーを自動更新する
  (treemacs-filewatch-mode t)

  ;; gitの変更状態をファイル名の色で表示する
  ;; 'simple はファイルのみ。ディレクトリの状態も見たい場合は 'deferred にするが python3 が必要
  (treemacs-git-mode 'simple))

;; 左からTreemacs、シンボル一覧、ソースの順に並べる。
;; 同じ側のサイドウィンドウは上下に並ぶため、imenuは通常ウィンドウとして
;; サイドウィンドウを除いた編集領域の左端に分割する。
(defun hp-display-imenu-list (buffer _alist)
  "Display BUFFER between Treemacs and the source windows."
  (or (get-buffer-window buffer)
      (let ((window (split-window (window-main-window) -30 'left)))
        (set-window-buffer window buffer)
        (set-window-dedicated-p window t)
        (set-window-parameter window 'no-delete-other-windows t)
        window)))

(defun hp-show-imenu-with-treemacs (&rest _args)
  "Show the symbol list once per frame when selecting source beside Treemacs."
  (when (and (not (frame-parameter nil 'hp-imenu-auto-shown))
             (derived-mode-p 'prog-mode)
             buffer-file-name
             (cl-some (lambda (window)
                        (with-current-buffer (window-buffer window)
                          (derived-mode-p 'treemacs-mode)))
                      (window-list)))
    ;; 一度表示した後は、qやC-c i、C-x 0で閉じた状態を維持する。
    (unless (get-buffer-window imenu-list-buffer-name)
      (if imenu-list-minor-mode
          (imenu-list-noselect)
        (imenu-list-minor-mode 1)))
    (set-frame-parameter nil 'hp-imenu-auto-shown t)))

(defun hp-refresh-visible-imenu (window-or-frame)
  "Refresh an open symbol list when WINDOW-OR-FRAME shows another source file."
  (let* ((window (if (windowp window-or-frame)
                     window-or-frame
                   (frame-selected-window window-or-frame)))
         (frame (window-frame window)))
    (when (and (get-buffer-window imenu-list-buffer-name frame)
               (cl-some (lambda (candidate)
                          (with-current-buffer (window-buffer candidate)
                            (derived-mode-p 'treemacs-mode)))
                        (window-list frame)))
      (with-selected-window window
        (when (and buffer-file-name
                   (derived-mode-p 'prog-mode)
                   (not (eq (current-buffer) imenu-list--displayed-buffer)))
          ;; 同じ位置の別バッファでも、アイドルタイマーを待たずに更新する。
          ;; シンボルがないファイルでは、前のファイルの一覧を残さない。
          (let ((imenu-list-persist-when-imenu-index-unavailable nil))
            (imenu-list-update t)))))))

(leaf imenu-list
  :ensure t
  :require t
  :bind (("C-c i" . imenu-list-smart-toggle))
  :custom ((imenu-list-size . 30)
           (imenu-list-position . 'left)
           (imenu-list-focus-after-activation . nil)
           (imenu-list-auto-update . t))
  :config
  (add-to-list 'display-buffer-alist
               `(,(concat "^" (regexp-quote imenu-list-buffer-name) "$")
                 hp-display-imenu-list))
  (add-hook 'window-buffer-change-functions #'hp-show-imenu-with-treemacs)
  (add-hook 'window-selection-change-functions #'hp-show-imenu-with-treemacs)
  (add-hook 'window-buffer-change-functions #'hp-refresh-visible-imenu)
  (add-hook 'window-selection-change-functions #'hp-refresh-visible-imenu))

(defvar my/delayed-priority-low-configurations '())
(defmacro with-delayed-execution (&rest body)
  (declare (indent 0))
  `(setq my/delayed-priority-low-configurations
         (append my/delayed-priority-low-configurations ',body)))

;;-----------------------------------------------------
;; GREP
;;
;; deadgrep.el経由でripgrepを使う
;; ripgrepは ~/.ignore を参照して除外ファイルを認識する
;; ~/.ignoreに.git/を記載しておくと検索結果が見やすい (.gitディレクトリの中も検索したい場合は外すこと)
;;------------------------------------------------------

(leaf deadgrep
  :ensure t
  :bind ("C-x C-g" . deadgrep)
  :init
  ;; Toolsメニューのgrepとrgrepもdeadgrepを起動する。
  ;; deadgrepの遅延ロード前にメニューを差し替えるため:initで設定する。
  ;; 項目の位置はそのままにし、実際に使う検索エンジンを名前にも示す。
  (define-key global-map [menu-bar tools grep]
              '(menu-item "Search Files (Deadgrep)..." deadgrep
                          :help "Search files recursively with ripgrep via deadgrep"))
  (define-key global-map [menu-bar tools rgrep]
              '(menu-item "Recursive Search (Deadgrep)..." deadgrep
                          :help "Search files recursively with ripgrep via deadgrep")))

;; deadgrepがripgrepに与える実行時引数を変える
(defun deadgrep--include-args (rg-args)
  ;; 隠しファイルも検索対象に含める
  (push "--hidden" rg-args)

  ;; シンボリックリンクは追跡する
  (push "--follow" rg-args))

(advice-add 'deadgrep--arguments :filter-return #'deadgrep--include-args)

;;-------------------------
;; Terminal
;;
;; 端末エミュレーションをCのlibvtermに任せるため、term/ansi-termより大幅に速い。
;; これらはエミュレーションをElispでやるので出力が多いと目に見えて遅くなる。
;; eshellやM-x shellと違い本物のTTYなので、TUIアプリもそのまま動く。
;;
;; モジュールのビルドにcmakeとlibvtermが要る。CMakeLists.txtの
;; USE_SYSTEM_LIBVTERMが既定ONなので、Homebrewのlibvtermを使う。これが無いと
;; 同梱版のビルドにフォールバックし、GNU libtool (glibtool) を要求して失敗する。
;; macOSの/usr/bin/libtoolは同名の別物なので代用できない。
;;
;;   brew install cmake libvterm
;;
;; Emacs本体が --with-modules 付きでビルドされている必要もある。
;;-------------------------

;; vterm-keymap-exceptionsに挙げたキーはvterm-mode-mapから外され、Emacs側の
;; コマンドが動く。ここに無いキーはvterm--self-insertとして端末へ送られる。
;; 既定値から"C-g"だけを抜き、端末側に渡すようにした。シェルやTUIアプリの
;; 中断にC-gを使いたいため。
;;
;; vterm-mode-mapはメジャーモードのキーマップなので、ミニバッファ入力中は
;; 適用されない。プロンプトをC-gで抜ける操作はこれまで通り効く。
;;
;; この変数は:setでキーマップを組み直すため、setqではなくcustomize経由で
;; 設定する必要がある。leafの:customはcustomize-set-variableを使う。
(leaf vterm
  :ensure t
  :custom ((vterm-always-compile-module . t)
           (vterm-max-scrollback . 10000)
           (vterm-keymap-exceptions . '("C-c" "C-x" "C-u" "C-h" "C-l"
                                        "M-x" "M-o" "C-y" "M-y"))))

;;-------------------------
;; ウィンドウの構成
;;
;; treemacsを左、ソースを中央、vtermをその下に置く。
;; vtermのウィンドウが他のバッファに奪われないようにする。
;;
;; display-buffer-alistは、どのバッファをどこに表示するかの規則。
;; vtermをサイドウィンドウとして登録すると、find-fileなどの通常の表示先
;; として選ばれなくなる。treemacsも同じ仕組みで左に出ている
;; (treemacs-display-in-side-window)。
;;
;; window-sides-verticalをtにすると左右のサイドウィンドウが全高を取り、
;; 上下は残りの幅だけを占める。nilのままだと上下が全幅を取るので、
;; vtermがtreemacsの下まで伸びてしまう。
;;
;; サイドウィンドウにしただけではC-x 1 (delete-other-windows) で消える。
;; 残すにはno-delete-other-windowsパラメータが要る。
;;
;; 意図的に消すときは、vtermのウィンドウでC-x 0 (delete-window)。
;; C-x w s (window-toggle-side-windows) でも消せるが、こちらはtreemacsも
;; 含めた全サイドウィンドウが対象になる。
;;
;; winner-modeはウィンドウ構成の変更を元に戻す (C-c left / C-c right)。
;; 誤ってレイアウトを潰したときの復帰用。
;;-------------------------

(setq window-sides-vertical t)

(add-to-list 'display-buffer-alist
             '("^\\*vterm\\*"
               (display-buffer-in-side-window)
               (side . bottom)
               (slot . 0)
               (window-height . 0.3)
               (dedicated . t)
               (preserve-size . (nil . t))
               (window-parameters . ((no-delete-other-windows . t)))))

(leaf winner
  :doc "Restore old window configurations"
  :tag "builtin"
  :require t
  :config (winner-mode 1))

;;-------------------------
;; Lisp
;;-------------------------

(leaf elisp-mode
  :bind (("C-x f" . leaf-find)
         (:emacs-lisp-mode-map
          ("C-c e b" . eval-buffer)
          ("C-c e r" . eval-region)))
  :custom `((indent-tabs-mode . nil)
            (tab-width . 4)))

;; (add-hook 'emacs-lisp-mode-hook
;;           (lambda ()
;;             (message "hoge1")

;;             ;; config
;;             (setq tab-width 2)
;;             (setq indent-tabs-mode nil)
;;             (setq show-trailing-whitespace t)
;;             (show-paren-mode t)
;;             (setq show-paren-style 'mixed)

;;             ;; keybind
;;             (define-key emacs-lisp-mode-map (kbd "C-c C-b") 'eval-buffer)
;;             (define-key emacs-lisp-mode-map (kbd "C-c C-d") 'eval-region)
;;             (define-key emacs-lisp-mode-map (kbd "C-x C-e") 'pp-eval-last-sexp)
;;             (define-key emacs-lisp-mode-map (kbd "C-c C-r") 'reindent-then-newline-and-indent)))

;;-------------------------
;; C++
;;-------------------------

(defun hp-c++-show-line-numbers ()
  "Display absolute line numbers in C++ buffers."
  (setq-local display-line-numbers-type t)
  (display-line-numbers-mode 1))

(add-hook 'c++-mode-hook #'hp-c++-show-line-numbers)
(add-hook 'c++-ts-mode-hook #'hp-c++-show-line-numbers)

(leaf c++-mode
  :mode ("\\.h\\'"
         "\\.cpp\\'")
  :hook (c++-mode-hook . (lambda ()
                           (setq indent-tabs-mode nil)
                           (setq show-trailing-whitespace t)
                           (electric-pair-mode 1)))
  :bind ((:c++-mode-map
          ("C-c C-o" . ff-find-other-file))))

(leaf csv-mode
  :ensure t
  :mode ("\\.csv\\'" . csv-mode)
  :hook (csv-mode-hook . csv-align-mode))

(leaf cmake-mode
  :ensure t
  :mode ("CMakeLists\\.txt\\'"
         "\\.cmake\\'"))

;;-------------------------
;; C# & .NET
;;-------------------------

(leaf csharp-mode
  :ensure t
  :mode ("\\.cs[x]?\\'" . csharp-mode)
  :init
  (electric-pair-mode 1))

;; (leaf flycheck
;;   :ensure t
;;   :init
;;   (global-flycheck-mode t))

;;------------------------------------
;; Swift
;;------------------------------------

;; (leaf swift-mode :ensure t)

;;-------------------------
;; Launguages Support
;;-------------------------

(leaf yasnippet
  :ensure t)

;; (leaf editorconfig
;;   :ensure t
;;   :init
;;   (editorconfig-mode t))

;;-------------------------
;; org series
;;-------------------------

(defvar neo-org-inbox-file "~/Library/Mobile Documents/com~apple~CloudDocs/neo-org/neo-main.org")
(leaf org
  :ensure t
  :mode ("\\.org\\'")
  :bind (("C-c a o" . he-org-open-default-notes)
         (:org-mode-map ("M-z x" . org-cut-special)
                        ("M-z c" . org-copy-special)
                        ("M-z v" . org-paste-special)
                        ("M-z o i" . org-id-get-create)
                        ("M-z h s" . org-insert-subheading)                        
                        ("C-c <up>" . org-backward-heading-same-level)
                        ("C-c <down>" . org-forward-heading-same-level)
                        ("C-x C-h" . consult-org-heading)                        
                        ("C-x n t" . org-toggle-narrow-to-subtree)))
  :hook ((org-mode-hook . auto-revert-mode)
         (org-mode-hook . (lambda ()
                           ;; org-tableの縦棒にset-face-attribute 'defaultで指定したフォントが当たらないことがある
                           (set-face-attribute 'org-table nil :family user-default-font-name)
                           
                           ;; 自動補完 (特にcompany-dabbrev-code) を使わずに文章を書く
                           (set (make-local-variable 'company-backends)
                                '((company-files
                                   company-capf
                                   company-yasnippet
                                   company-ispell
                                   company-abbrev)))

                           (visual-line-mode)
                           
                           ;; (flyspell-mode)
                           ))
         (after-save-hook . (lambda ()
                              (when (eq major-mode 'org-mode)
                                (when (file-exists-p (concat (file-name-sans-extension (buffer-file-name)) ".html"))
                                  ;; (message (format "%s" major-mode))
                                  (message "Reload %s" (concat (file-name-sans-extension (buffer-file-name)) ".html"))
                                  (org-open-file (org-html-export-to-html)))))))

  :config (add-to-list 'org-speed-commands '("j" call-interactively #'consult-org-heading))
  :custom ((org-directory . "~/Library/Mobile Documents/com~apple~CloudDocs/org")
           (org-default-notes-file . `,(concat (file-name-as-directory org-directory) (file-name-nondirectory "main.org")))
           (org-todo-keywords . '((sequence "TODO(t)" "|" "DONE(d!)")
                                  (sequence "WAITING(w@/!)" "|")
                                  (sequence "|" "CANCELED(c@/!)")))
           (org-log-done . 'time)
           (org-outline-path-complete-in-steps . nil)
           (org-refile-use-outline-path . 'file)
           (org-refile-targets . `,(let ((dir (file-name-as-directory (expand-file-name org-directory))))
                                     `((,(concat dir "main.org") :maxlevel . 2)
                                       (,(concat dir "private.org") :maxlevel . 2)
                                       (,(expand-file-name neo-org-inbox-file) :maxlevel . 2))))
           (org-use-speed-commands . 'hp-org-on-heading-star-p)
           (org-src-fontify-natively . t)
           (org-src-tab-acts-natively . t)
           (org-src-preserve-indentation . t)
           (org-edit-src-content-indentation . 0))

;;   (org-startup-folded . t)
;;   (org-startup-truncated . t)
;;   (org-return-follows-link . t)   
    
;;    (org-tag-alist . '(("@HOME" . ?h)
;;                       ("@OFFICE" . ?o)
;;                       ("@TSUTAYA")
;;                       ("@ITOYOKADO" . ?i)
;;                       ("@CLEANERS" . ?x)
;;                       ("@POSTOFFICE" .?y)
;;                       ("@BANK" . ?b)
;;                       ("@LUNCHTIME")
;;                       ("PHONE" . ?p)
;;                       ("MAIL" . ?m)
;;                       ("READING" . ?r)
;;                       ("WATCHING")
;;                       ("CONFERENCE" . ?c)
;;                       ("TALKING" . ?t)
;;                       ("Scheduling" . ?s)
;;                       ("Writting" . ?w)
;;                       ("Payment")))))
   :preface (defun he-org-open-default-notes ()
              "Open `org-default-notes-file'."  
              (interactive)
              (message (format "Open %s" org-default-notes-file))
              (find-file org-default-notes-file))

   (leaf org-preview-html
     :ensure t
     :config (setq org-preview-html-viewer 'xwidget)
             (setq org-preview-html-subtree-only t)))

(leaf org-id
  :doc "Additional files for ID link lookup"
  :tag "builtin"
  :after org-id
  :config
  ;; アジェンダ以外のIDリンク先も、索引の再検索対象に含める。
  (when (symbolp org-id-extra-files)
    (setq org-id-extra-files (symbol-value org-id-extra-files)))
  (dolist (file '("~/git/tips/programming.org"
                  "~/git/tips/emacs.org"
                  "~/Library/Mobile Documents/com~apple~CloudDocs/neo-org/desk.org"))
    (add-to-list 'org-id-extra-files (expand-file-name file))))

(leaf org-capture
  :bind (("C-x c" . org-capture))
  :custom ((org-capture-templates . `(("t" "Add Task" entry
                                       (file+headline org-default-notes-file "Inbox")
                                       "** TODO %?\n")
                                      ("n" "Add Task to NeoOrg" entry
                                       (file+headline ,neo-org-inbox-file "Inbox")
                                       "** TODO %?\n")
                                      ("d" "Add Daily Scrum Note" entry
                                       (file+olp org-default-notes-file "Projects" "Daily Scrum")
                                       "* TODO %u Daily Scrum\nSCHEDULED: %t\n\n%?")
                                      ("j" "Journal" entry
                                       (file+olp+datetree ,neo-org-inbox-file "Journal")
                                       "** %U %?\n%i\n")
                                      ("m" "Explore music" entry
                                       (file+olp+datetree ,neo-org-inbox-file "Journal")
                                       "* %U 新しいアーティストと出会う - %^{Artist} %(org-set-tags-command)\n%?")))))

(leaf org-agenda
  :bind
  (("C-c a a" . org-agenda))

  :custom
  (org-agenda-files . `,(append (mapcar (lambda (x)
                                          (concat (file-name-as-directory (expand-file-name org-directory)) x))
                                        '("main.org" "private.org"))
                                (list (expand-file-name neo-org-inbox-file))))
  (org-agenda-span . 'day)
  (org-agenda-format-date . "%Y/%m/%d (%a)")
  (org-agenda-start-on-weekday . 1)
;;  (org-agenda-custom-commands .
;;                              '(("c" "Get agenda & TODO list."
;;                                    ((agenda "" ((org-agenda-ndays 1)
;;                                              (org-agenda-entry-types '(:timestamp :sexp))))
;;                                  (todo "TODO" ((org-agenda-prefix-format " %i %-22:c")))
;;                                  (todo "WAITING" ((org-agenda-prefix-format " %i %-22:c"))))
;;                                    ("W" "Waiting for a response task list"
;;                                  ((todo "WAITING"))))))  
  )

;; org-contribにob-csharp.elがある
(leaf org-contrib
  :ensure t)

(leaf org-babel
  :after org
  :config
  (org-babel-do-load-languages
   'org-babel-load-languages
   '((emacs-lisp . t)
     (shell . t)
     (csharp . t)
     (ruby . t)     
     (python . t))))

;; (leaf ox
;;   :after org)

;;------------------------------------
;; Re:VIEW
;;------------------------------------

(leaf review-mode
  :ensure t)

;;------------------------------------
;; Company - Completion Framework
;; https://elpa.gnu.org/devel/doc/company.html
;;------------------------------------

(defvar hp-completion-idle-timer nil)

(defun hp-enable-completion ()
  "Enable completion and snippets on first input or idle time."
  (remove-hook 'pre-command-hook #'hp-enable-completion)
  (when hp-completion-idle-timer
    (cancel-timer hp-completion-idle-timer)
    (setq hp-completion-idle-timer nil))
  (yas-global-mode 1)
  (global-company-mode 1))

(add-hook 'window-setup-hook
          (lambda ()
            (add-hook 'pre-command-hook #'hp-enable-completion)
            (setq hp-completion-idle-timer
                  (run-with-idle-timer 0.1 nil #'hp-enable-completion))))

(leaf company
  :ensure t
  :bind (("<C-tab>" . company-complete)
         ("<M-tab>" . company-yasnippet)
         (:company-active-map
          :package company
          ("C-d"   . company-show-location)
          ("<tab>" . company-complete-selection)
          ("C-n"   . company-select-next)
          ("C-p"   . company-select-previous))
         (:company-search-map
          :package company
          ("C-n"   . company-select-next)
          ("C-p"   . company-select-previous)))
  :config
  (setq company-minimum-prefix-length 2)
  (setq company-idle-delay 0.2)
  ;; 長い候補を折り返さず、候補一覧のレイアウトを維持する
  (setq company-tooltip-maximum-width 80))

;;------------------------------------
;; LSP - Language Server Protocol
;;------------------------------------

;; (leaf lsp-mode
;;   :ensure t
;;   :commands lsp
;;   :hook
;;   (c++-mode-hook . lsp)
;; ;;  (csharp-mode-hook . lsp-deferred)
;; ;;  (swift-mode-hook . lsp)
;;   :config
;;   :custom
;;   ((lsp-print-io . t)
;;    (lsp-prefer-flymake . nil)
;;    (lsp-prefer-capf . t)
;;    (lsp-response-timeout . 5)
;;    (lsp-clients-clangd-executable . "/Applications/Xcode.app/Contents/Developer/Toolchains/XcodeDefault.xctoolchain/usr/bin/clangd")))
;; ;;    (lsp-clients-clangd-executable . "/usr/local/opt/llvm/bin/clangd")))

(leaf eglot
  :ensure t
  :hook (c++-mode-hook . eglot-ensure))

;;------------------------------------
;; dap-mode - デバッガー
;;------------------------------------

;; lldb-dap(Xcode)をDAPサーバーとして使うC++/Pythonデバッガー。
;; プロジェクト固有のデバッグ対象(プログラム・引数・環境変数)は各プロジェクトの
;; .dir-locals.elでdap-register-debug-templateを呼んで登録する
;; (例: proj/OpenUSD/.dir-locals.el)。ここではdap-mode自体の有効化と
;; lldb-dapバイナリの場所だけを設定する。
(leaf dap-mode
  :ensure t
  :init
  ;; プロジェクトの .dir-locals.el からも初回ロードできるようにする。
  (autoload 'dap-register-debug-template "dap-mode")
  :bind (("C-c d d" . dap-debug)
         ("C-c d b" . dap-breakpoint-toggle)
         ("C-c d q" . dap-disconnect)
         ("<f5>" . dap-continue)
         ("<f10>" . dap-next)
         ("<f11>" . dap-step-in)
         ("S-<f11>" . dap-step-out))
  :config
  (require 'dap-lldb)
  ;; dap-lldb.elの provider名は "lldb-vscode" のままだが、実体は
  ;; lldb-vscodeの後継である lldb-dap (Xcodeに同梱) を指す。
  (setq dap-lldb-debug-program
        (list "/Applications/Xcode.app/Contents/Developer/usr/bin/lldb-dap"))
  (dap-mode 1)
  (dap-ui-mode 1))

;;(leaf python-mode
;;  :ensure t
;;  :hook
;;  (python-mode . eglot-ensure))

;; (leaf lsp-ui
;;   :ensure t
;;   :commands lsp-ui-mode
;;   :hook
;;   ((lsp-mode . lsp-ui-mode))
;;   :bind
;;   (:lsp-ui-mode-map
;;    ("C-c C-r" . lsp-ui-peek-find-references)
;;    ("C-c C-j" . lsp-ui-peek-find-definitions)
;;    ("C-c i"   . lsp-ui-peek-find-implementation)
;;    ("C-c m"   . lsp-ui-imenu)
;;    ("C-c s"   . lsp-ui-sideline-mode)
;;    ("C-c d"   . ladicle/toggle-lsp-ui-doc))
;;   :custom
;;   ((lsp-ui-doc-enable . t)
;;    (lsp-ui-doc-header . t)
;;    (lsp-ui-doc-position . 'top) ;; top, bottom, or at-point
;;    (lsp-ui-doc-max-width . 150)
;;    (lsp-ui-doc-max-height . 30)
;;    (lsp-ui-doc-use-childframe . t)
;;    (lsp-ui-doc-use-webkit . t)
;;    (lsp-ui-sideline-enable . nil)
;;    (lsp-ui-sideline-ignore-duplicate . t)
;;    (lsp-ui-sideline-show-symbol . t)
;;    (lsp-ui-sideline-show-hover . t)
;;    (lsp-ui-sideline-show-diagnostics . nil)
;;    (lsp-ui-sideline-show-code-actions . nil)
;;    (lsp-ui-imenu-enable . t)
;;    (lsp-ui-imenu-kind-position . 'top) ;; top, bottom, or at-point
;;    (lsp-ui-imenu-window-width . 60)
;;    ;; (lsp-ui-imenu--custom-mode-line-format . )
;;    (lsp-ui-peek-enable . t)
;;    (lsp-ui-peek-peek-height . 20)
;;    (lsp-ui-peek-list-width . 50)
;;    (lsp-ui-peek-fontify . 'on-demand) ;; never, on-demand, or always
;;    ))

;; (leaf lsp-sourcekit
;;   :ensure t
;;   :after lsp-mode
;;   :config (setq lsp-sourcekit-executableble "/Applications/Xcode.app/Contents/Developer/Toolchains/XcodeDefault.xctoolchain/usr/bin/sourcekit-lsp"))

;;------------------------------------
;; Laungage translation
;;------------------------------------

;; (leaf google-translate
;;   :ensure t
;;   :custom
;;   (google-translate-default-source-language . "en")
;;   (google-translate-default-target-language . "ja"))

;;-------------------------
;; Other
;;-------------------------

;; (leaf makefile-mode)
;; (leaf shell-script-mode)

;; (leaf web-mode
;;   :ensure t
;;   :mode
;;   ("\\.html?\\'"
;;    "\\.jsx\\'"
;;    "\\.vue\\'")
;;   :custom
;;   `((web-mode-markup-indent-offset . 4)
;;     (web-mode-code-indent-offset . 4)
;;     (web-mode-css-indent-offset . 4)
;;     (js-indent-level . 2)
;;     (web-mode-enable-auto-pairing . t)
;;     (web-mode-enable-auto-expanding . t)
;;     (web-mode-enable-css-colorization . t)
;;     (indent-tabs-mode . t)
;;     (tab-width . 4)
;;     (web-mode-html-offset . 4)
;;     (web-mode-css-offset . 4)
;;     (web-mode-script-offset . 4)
;;     (web-mode-php-offset . 4)))

;; (leaf js-mode)

;; js-mode in Emacs 27 includes full support for syntax highlighting and indenting of JSX syntax.
;; See also: https://github.com/mooz/js2-mode
;; (leaf js2-mode
;;   :ensure t
;;   :custom
;;   (js2-basic-offset . 2)
;;   (js-switch-indent-offset . 2))

;; (leaf php-mode
;;   :ensure t)

;; (leaf json-mode
;;   :ensure t)

;; (leaf yaml-mode
;;   :ensure t
;;   :mode
;;   ("\\.yml$'"))

;; (leaf toml-mode
;;   :ensure t
;;   :mode
;;   ("\\.toml$'"))

;; (leaf glsl-mode
;;   :ensure t
;;   :config
;;   (add-to-list 'auto-mode-alist '("\\.shader$" . glsl-mode)))

;;------------------------------------
;; Javascript development environment
;;------------------------------------
;; (leaf npm
;;   :ensure t
;;   :init
;;   (require 'npm))

;; (leaf indium
;;   :doc "User Manual: https://indium.readthedocs.io/en/latest/index.html"
;;   :ensure t
;;   :config
;;   ;; (executable-find "indium")
;;   (add-to-list 'exec-path "/usr/local/bin/indium"))

;;------------------------------------
;; JUNK CODE
;;------------------------------------

(defun he-emacs-init-open ()
  "Open init.el file."
  (interactive)
  (message "Open init.el.")
  (find-file user-init-file))

(defmacro when-terminal-in-darwin (&rest body)
  "Running Emacs on terminal of macOS?"
  (when (and (equal system-type 'darwin) (equal window-system nil))
    `(progn ,@body)))

;; org-ctrl-c-tabと被ることがその後に判明
(global-set-key (kbd "C-c C-i") 'he-emacs-init-open)
;; (global-set-key (kbd "C-c SPC") 'whitespace-cleanup)

;; Emacsの起動時間を計測したい時に使う
;;(global-set-key (kbd "C-c C-t")
;;                #'(lambda ()
;;                    (interactive)
;;                    (message (emacs-init-time))))

(add-hook 'window-setup-hook #'adjust-pos-and-size-of-current-frame-to-center)

;; (defun he-emacs-init-reload ()
;;   "Reload init.el file."
;;   (interactive)
;;   (message "Try to reload init.el.")
;;   (load-file "~/.emacs.d/init.el"))

;; (defun he-emacs-init-compile ()
;;   "Byte compile init.el file."
;;   (interactive)
;;   (message "Try to byte-compile init.el.")
;;   (byte-compile-file "~/.emacs.d/init.el"))

;; (defun he-scratch-buffer ()
;;   "Switch *scratch* buffer."
;;   (interactive)
;;   (switch-to-buffer "*scratch*"))

;; (defun he-org-capture-open ()
;;   "Open capture.org file."
;;   (interactive)
;;   (find-file "~/Documents/org/capture.org"))

;; (defun he-org-publish ()
;;   "Run org-publish without skipping unmodified."
;;   (interactive)
;;   (org-publish "org-notes" t))

;; (setq default-frame-alist
;;     '(
;;       (width . 120)
;;       (height . 40)
;;       (top . 0)
;;       (left . 0)
;;       (font . "-*-MigMix 2M-normal-normal-normal-*-*-*-*-*-p-0-iso10646-1")))

;; (defun hiroakit/typeface (family size)
;;   "Set default typeface using `FAMILY' and `SIZE'."
;;   (when (member family (font-family-list))
;;     (message "hiroakit/typeface: %s founded." family)
;;  ;; (set-face-attribute 'default nil :family "MigMix 2M" :height 110)
;;  ;; フォントサイズを指定すると、text-scale-mode で大きさを変更できなくなる（文字サイズが固定になる）
;;  (set-fontset-font t 'japanese-jisx0208 (font-spec :family family :size nil))
;;  (set-fontset-font t 'japanese-jisx0212 (font-spec :family family :size nil))
;;  ;; (let* ((fontspec (font-spec :family family :size size))
;;  ;;     (fontconfig (format "%s-%d" family size))

;;  ;;     ;; Create fontset based on ASCII. Should use fontconfig. e.g. "fontfamily-fontsize"
;;  ;;     (fontset (create-fontset-from-ascii-font fontconfig nil family)))

;;  ;;   (set-fontset-font fontset 'unicode fontspec nil 'append)
;;  ;;   (set-frame-font fontset))
;;  ))

;; (defun hiroakit/osx-keychain-find-generic-password (service account)
;;   "Get password from OSX Keychain.
;; `SERVICE' is keychain item name.
;; `ACCOUNT' is user name."
;;   (let ((cmd (format "security find-generic-password -s %s -a %s -w" service account)))
;;  (shell-command-to-string cmd)))

;; (leaf paren
;;   :doc "Highlighting the corresponding brackets"
;;   :custom
;;   ((show-paren-style  . 'mixed))
;;   :hook
;;   (emacs-startup-hook . show-paren-mode))

;; (leaf expand-region
;;   :ensure t
;;   :bind
;;   (("C-S-f" . er/expand-region)
;;    ("C-S-d" . er/contract-region)))

;; (leaf multiple-cursors
;;   :doc "Conflict with helm M-x. See https://github.com/emacs-helm/helm/issues/960"
;;   :disabled t
;;   :bind
;;   (("C-S-c C-S-c" . mc/edit-lines)
;;    ("C-S->" . mc/mark-next-like-this)
;;    ("C-S-<" . mc/mark-previous-like-this)
;;    ("C-c C-<" . mc/mark-all-like-this)))

;;-------------------------
;; popwin
;;-------------------------

;; (with-delayed-execution
;;   (message "Install popwin...")
;;   (add-to-list 'load-path (locate-user-emacs-file "el-get/popwin"))
;;   (autoload-if-found '(popwin-mode) "popwin" nil t)
;;   (popwin-mode 1))

;;-------------------------
;; Dired
;;-------------------------

;; (with-eval-after-load 'dired
;;   ;; config
;;   (setq dired-auto-revert-buffer nil)
;;   (setq dired-dwim-target t)
;;   (setq dired-hide-details-hide-symlink-targets nil)
;;   (setq dired-listing-switches "-alh")
;;   (setq dired-recursive-copies 'always)
;;   (setq dired-use-ls-dired nil)

;;   ;; hook
;;   (add-hook 'dired-mode-hook #'(lambda () (display-line-numbers-mode -1))))

;; (provide 'init)
