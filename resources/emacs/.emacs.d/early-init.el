;; 初回描画まで GC を抑え、操作が続いてもタイマーで元の値に戻す。
(defvar hp-original-gc-cons-threshold gc-cons-threshold)
(setq gc-cons-threshold (* 32 1024 1024))

(defun hp-restore-gc-cons-threshold ()
  (setq gc-cons-threshold hp-original-gc-cons-threshold))

(add-hook 'window-setup-hook
          (lambda ()
            (run-at-time 0.1 nil #'hp-restore-gc-cons-threshold))
          100)

(push '(menu-bar-lines . 0) default-frame-alist)
(push '(tool-bar-lines . 0) default-frame-alist)

;; ---------------------------------------------
;; テーマ
;; init.elで設定すると画面が一瞬点滅するから嫌だ
;; ---------------------------------------------

;; modus-themes
;; https://protesilaos.com/emacs/modus-themes
;;
;; modus-vivendi ... dark
;;
;; (load-theme 'modus-vivendi t)
