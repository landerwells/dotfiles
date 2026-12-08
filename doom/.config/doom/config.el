;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; TEMPORARY WORKAROUND (added 2026-12-06) -- REMOVE when fixed upstream.
;; Emacs.app's bundled libgccjit computes -mmacosx-version-min as
;; (Darwin major - 9), which is 18.0 on macOS 27 and is rejected by clang,
;; breaking all native-comp ("error invoking gcc driver", e.g. on C-c C-t).
;; Bump the version after a major macOS upgrade.
;; To check if it's still needed: comment this out, then run
;;   emacs --batch --eval '(native-compile (make-temp-file "t" nil ".el" ";; -*- lexical-binding: t -*-\n(defun f () 1)"))'
;; If it succeeds without this, delete this block.
;; Upstream: https://github.com/jimeh/emacs-builds/issues/71
(when (eq system-type 'darwin)
  (setenv "MACOSX_DEPLOYMENT_TARGET" "27.0"))

;;; General Settings
(setq doom-theme 'doom-gruvbox
      display-line-numbers-type 'relative
      scroll-margin 0)

;; Indentation
(setq-default tab-width 4
              evil-shift-width 4
              indent-tabs-mode nil)

(after! evil
  (map! :n "C-z" #'suspend-frame))
;;; Keybindings

;; Scrolling with recentering
(map! :n "C-d" (cmd! (evil-scroll-down nil) (recenter))
      :n "C-u" (cmd! (evil-scroll-up nil) (recenter)))

;; Window navigation
(map! :n "C-h" #'evil-window-left
      :n "C-j" #'evil-window-down
      :n "C-k" #'evil-window-up
      :n "C-l" #'evil-window-right)

;;; Org Mode & Org-Roam

;; Set directories before org loads
(setq org-directory "~/notes"
      org-roam-directory (file-truename "~/notes")
      org-cite-global-bibliography '("~/notes/reference/reference.bib")
      org-startup-with-inline-images t
      org-agenda-files (directory-files (expand-file-name "agenda" org-roam-directory) t "\\.org$"))

;; Set your bibliography file(s)
(setq citar-bibliography '("~/notes/reference/reference.bib"))

;; Set your PDF library and notes paths
(setq citar-library-paths '("~/Books")
      citar-notes-paths '("~/notes"))

;; Org-cite: use CSL (citeproc) with IEEE style for all export backends,
;; including ox-hugo. See https://ox-hugo.scripter.co/doc/org-cite-citations/
(after! oc
  (setq org-cite-csl-styles-dir (expand-file-name "csl" doom-user-dir)
        org-cite-export-processors '((t csl "ieee.csl"))))

(defun lw/org-no-fill-in-src-block ()
  "Prevent auto-fill inside Org src blocks."
  (let ((element (org-element-at-point)))
    (and (eq (org-element-type element) 'src-block) t)))

(after! org
  ;; Enable org modules
  (add-to-list 'org-modules 'org-habit t)
  (add-to-list 'org-modules 'org-protocol t)

  ;; Capture templates
  (setq org-capture-templates
        '(("i" "Inbox" entry (file "agenda/todo.org")
           "* TODO %?\n/Entered on/ %U")
          ("c" "org-protocol-capture" entry (file "agenda/todo.org")
           "* TODO [[%:link][%:description]]\n\n%i" :immediate-finish t)
          ("w" "Weight" table-line (file+headline "agenda/health.org" "Weight Log")
           "| %<%Y-%m-%d> | %^{Weight (kgs)} |" :immediate-finish t)))

  ;; Org mode hooks for auto-fill
  (add-hook 'org-mode-hook
            (lambda ()
              (visual-line-mode 1)
              (setq fill-column 80)
              (auto-fill-mode 1)
              (add-hook 'fill-nobreak-predicate #'lw/org-no-fill-in-src-block nil t))))

(set-file-template! "~/notes/.+\\.org$" :ignore t)

(after! org-roam
  (require 'org-roam-protocol)
  ;; Capture templates
  (setq org-roam-capture-templates
        '(("m" "cards" plain "%?"
           :if-new (file+head "cards/${title}.org"
                              "#+title: ${title}\n#+date: %<%B %d, %Y %I:%M %p>\n#+filetags: :draft:\n")
           :immediate-finish t
           :unnarrowed t)
          ("r" "reference" plain "%?"
           :if-new (file+head "reference/${title}.org"
                              "#+title: ${title}\n#+date: %<%B %d, %Y %I:%M %p>\n")
           :immediate-finish t
           :unnarrowed t)))

  ;; Web clipping via org-roam-protocol
  (setq org-roam-capture-ref-templates
        '(("w" "web clip" plain
           "%?"
           :if-new (file+head "reference/${slug}.org"
                              "#+title: ${title}\n#+roam_key: ${ref}\n#+date: %<%B %d, %Y %I:%M %p>\n#+filetags: :web:\n")
           :unnarrowed t))))

;;; Package Configuration

(after! doom-modeline
  (defvar-local lw/buffer-word-count nil
    "Cached word count for modeline display.")

  (defun lw/update-word-count (&rest _)
    "Update cached word count for the current buffer."
    (setq lw/buffer-word-count (count-words (point-min) (point-max))))

  (run-with-idle-timer 2 t #'lw/update-word-count)
  (add-hook 'after-save-hook #'lw/update-word-count)
  (add-hook 'find-file-hook #'lw/update-word-count)

  (doom-modeline-def-segment buffer-word-count
    "Display the word count of the current buffer."
    (when (and (doom-modeline--active) lw/buffer-word-count)
      (concat
       (doom-modeline-spc)
       (propertize (format "%dW" lw/buffer-word-count)
                   'face 'doom-modeline-info)
       (doom-modeline-spc))))

  (doom-modeline-def-modeline 'main
    '(eldoc bar workspace-name window-number modals matches follow buffer-info remote-host buffer-position word-count parrot selection-info)
    '(compilation objed-state misc-info persp-name battery grip irc mu4e gnus github debug repl lsp minor-modes input-method indent-info buffer-encoding buffer-word-count major-mode process vcs check time)))

(after! which-key
  (setq which-key-idle-delay 0
        which-key-idle-secondary-delay 0))

(after! projectile
  (setq projectile-project-search-path '(("~" . 1) ("~/Developer" . 1)))

  (add-hook 'projectile-after-switch-project-hook #'projectile-invalidate-cache)

  (defun lw/projectile-root-search-path-child (dir)
    "Return DIR as project root if it is a direct child of a search path."
    (cl-some (lambda (search)
               (let* ((base (if (consp search) (car search) search))
                      (expanded (file-truename (expand-file-name base))))
                 (when (equal (file-truename (expand-file-name ".." dir))
                              expanded)
                   dir)))
             projectile-project-search-path))

  (add-to-list 'projectile-project-root-functions
               #'lw/projectile-root-search-path-child t))

;; I think this is truly the route I want to go down. Push straight to
;; the server. All revisions will happen
;;
;; -- site: Any of the structured files that I would typically have in my website
;; -- cards: Anything that comes from my main zettelkasten notes
;; -- images? I think that should definitely work out
;;
;; What kind of automation do I want with this?
;;
;; I think there should be some sort of staging area? That would make the most sense.
;; I don't just want to accidentally push a bunch of stuff. All I need to do is update
;; htdocs/ when we get some new information
;;
;; Global HTML export options
(setq org-export-with-section-numbers nil
      org-export-with-toc nil
      org-export-with-author nil
      org-export-with-date nil
      org-export-with-timestamps nil
      org-html-postamble nil
      org-export-with-title nil)

(setq org-html-head-include-default-style nil
      org-html-head-include-scripts nil
      org-html-head "<link rel=\"icon\" type=\"image/x-icon\" href=\"/assets/icon.png\">
                     <link rel=\"stylesheet\" href=\"/main.css\">")

;; There needs to be some gate of which files need to get exported.

(setq org-publish-project-alist
      `(("website"
         :base-directory "~/notes"
         :base-extension "org"
         :publishing-directory ,(expand-file-name "~/notes/html")
         :publishing-function org-html-publish-to-html
         :headline-levels 3
         :html-preamble lw/html-preamble
         :recursive t)))


(defun lw/html-preamble (_plist)
  (with-temp-buffer
    (insert-file-contents "~/.config/doom/header.html")
    (buffer-string)))

(setq org-export-with-broken-links t)

(with-eval-after-load 'ox
  (defun lw/strip-id (link-string backend info)
    (replace-regexp-in-string ".html#ID-[-a-f0-9]+\"" "\"" link-string))

  (add-to-list 'org-export-filter-link-functions #'lw/strip-id))

;; There are a few more things I need to figure out with my website and
;; config as a whole. Publish date on pages, and update date.
;;
;; I would also like to get some more styling done.

(setq confirm-kill-emacs nil)

(defun my/org-roam-broken-links ()
  "List id: links whose target node doesn't exist."
  (interactive)
  (let* ((links (org-roam-db-query
                 [:select [source dest pos] :from links
                  :where (= type "id")]))
         (known (make-hash-table :test 'equal)))
    (dolist (row (org-roam-db-query [:select id :from nodes]))
      (puthash (car row) t known))
    (let ((broken (seq-remove (lambda (l) (gethash (nth 1 l) known)) links)))
      (with-current-buffer (get-buffer-create "*broken-roam-links*")
        (erase-buffer)
        (dolist (l broken)
          (let* ((src (org-roam-node-from-id (nth 0 l))))
            (insert (format "%s (pos %d) -> %s\n"
                            (if src (org-roam-node-file src) (nth 0 l))
                            (nth 2 l) (nth 1 l)))))
        (pop-to-buffer (current-buffer))))))
