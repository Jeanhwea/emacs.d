;;; -*- lexical-binding: t; -*-
(defalias 'list-repositories 'magit-list-repositories)
(global-set-key (kbd "C-x g") 'magit-status)
(setq magit-diff-refine-hunk nil)

(with-eval-after-load 'magit
  ;; 让 `git log' 的 %h 与 `magit-abbrev-length' 取同一个缩写长度。
  ;; `%h' 的长度来自 core.abbrev（默认 auto，按仓库规模算，
  ;; 且与 `rev-parse --short' 的最短唯一规则不同），而图区续行按
  ;; `magit-abbrev-length' 缩进；两者不等时续行比提交行少一格，
  ;; log 图里的竖线就会错位（详见 docs/issue/I01）。显式固定长度后两边一致。
  ;; 想改缩写长度就改这个数值（也决定 log 里 hash 的显示宽度）。
  (unless (member "core.abbrev=8" magit-git-global-arguments)
    (setq magit-git-global-arguments
      (append magit-git-global-arguments '("-c" "core.abbrev=8"))))

  (add-to-list 'magit-repository-directories '("~/work" . 2))
  (cond
    ((jh/mac?) (add-to-list 'magit-repository-directories '("~/code" . 3)))
    ((jh/linux?) (add-to-list 'magit-repository-directories '("~/code" . 3)))
    ((jh/windows?) (add-to-list 'magit-repository-directories '("d:/code" . 3))))

  (set-face-attribute 'magit-section-highlight nil
    :background 'unspecified :extend nil)
  (set-face-attribute 'magit-diff-context-highlight nil
    :background 'unspecified :extend nil)
  (set-face-attribute 'magit-diff-hunk-heading nil :extend nil)
  (set-face-attribute 'magit-diff-hunk-heading-highlight nil :extend nil)
  (set-face-attribute 'magit-diff-added nil
    :foreground "green3" :background 'unspecified :extend nil :weight 'normal)
  (set-face-attribute 'magit-diff-removed nil
    :foreground "red2" :background 'unspecified :extend nil :weight 'normal)
  (set-face-attribute 'magit-diff-added-highlight nil
    :foreground "green3" :background 'unspecified :extend nil :weight 'bold)
  (set-face-attribute 'magit-diff-removed-highlight nil
    :foreground "red2" :background 'unspecified :extend nil :weight 'bold))

;; -----------------------------------------------------------------------------
;; browse-at-remote
;; -----------------------------------------------------------------------------
(when (require 'browse-at-remote)
  ;; URL 类型
  (add-to-list 'browse-at-remote-remote-type-regexps '(:host "^gitee\\.com$" :type "gitlab"))
  (add-to-list 'browse-at-remote-remote-type-regexps '(:host "^gitana\\.jeanhwea\\.io$" :type "gitlab"))

  ;; 增强 github 远端调用
  (defun jh/browse-at-remote--format-region-url-as-github-advice (orig-fn &rest args)
    "Replace githubfast.com with github.com in URL."
    (let ((url (apply orig-fn args)))
      (jh/re-replace "^https://githubfast.com" "https://github.com" url)))
  (advice-add 'browse-at-remote--format-region-url-as-github
    :around #'jh/browse-at-remote--format-region-url-as-github-advice)

  (defun jh/browse-at-remote--format-region-url-as-gitlab-advice (orig-fn &rest args)
    "Fix gitlab URL schemes and paths."
    (let ((url (apply orig-fn args)))
      (setq url (jh/re-replace "^https://mtiisl.cn" "http://mtiisl.cn/gitlab" url))
      (setq url (jh/re-replace "^https://192.168.0.202" "http://192.168.0.202" url))
      (setq url (jh/re-replace "^https://192.168.0.110" "http://192.168.0.110/gitlab" url))
      (setq url (jh/re-replace "^https://gitana.jeanhwea.io" "http://gitana.jeanhwea.io" url))
      url))
  (advice-add 'browse-at-remote--format-region-url-as-gitlab
    :around #'jh/browse-at-remote--format-region-url-as-gitlab-advice)

  (defun jh/browse-at-remote--format-commit-url-as-gitlab-advice (orig-fn &rest args)
    "Fix gitlab commit URL schemes and paths."
    (let ((url (apply orig-fn args)))
      (setq url (jh/re-replace "^https://mtiisl.cn" "http://mtiisl.cn/gitlab" url))
      (setq url (jh/re-replace "^https://192.168.0.202" "http://192.168.0.202" url))
      (setq url (jh/re-replace "^https://192.168.0.110" "http://192.168.0.110/gitlab" url))
      (setq url (jh/re-replace "^https://gitana.jeanhwea.io" "http://gitana.jeanhwea.io" url))
      url))
  (advice-add 'browse-at-remote--format-commit-url-as-gitlab
    :around #'jh/browse-at-remote--format-commit-url-as-gitlab-advice))

;; -----------------------------------------------------------------------------
;; git-auto-commit
;; -----------------------------------------------------------------------------
(setq-default gac-automatically-push-p t)

;; -----------------------------------------------------------------------------
;; helpers
;; -----------------------------------------------------------------------------
(defun jh/git-root-p (dir)
  "Return ture if DIR is contains `.git'."
  (file-directory-p
    (directory-file-name
      (expand-file-name ".git" dir))))

(defun jh/git-root (dir)
  "Return the root directory of a git repository."
  (let ((dirs
          (cl-remove-if-not #'jh/git-root-p
            (jh/directory-sequence dir))))
    (unless (null dirs) (car dirs))))

(defun jh/git-relative-filename (file)
  "Return a git file name relative to git root directory."
  (let ((git-root (jh/git-root (jh/parent-dir file))))
    (jh/relative-path file git-root)))

(provide 'init-git)
