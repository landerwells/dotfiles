;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;;; Terminal
;; Under tmux, Emacs turns on xterm's modifyOtherKeys and tmux then sends
;; Shift+Space as an extended-key escape sequence. term/xterm.el only decodes
;; those for a few keys (C-return, S-tab, M-SPC, ...) and S-SPC isn't one of
;; them, so the leftovers ("u" or "2~") got typed into the buffer. Decode both
;; tmux formats (extended-keys-format csi-u / xterm) as S-SPC on every tty.
(defun my/tty-decode-shift-space ()
  (define-key input-decode-map "\e[32;2u" [?\S-\s])
  (define-key input-decode-map "\e[27;2;32~" [?\S-\s]))
(add-hook 'tty-setup-hook #'my/tty-decode-shift-space)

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

;; Window navigation, vim-tmux-navigator style: C-h/j/k/l moves between Emacs
;; windows, and at the frame's edge hands off to Rex (see
;; ~/.config/rex/navigator.lua), which forwards these keys to Emacs panes.
(defvar my/rex-program
  (or (executable-find "rex")
      "/Applications/Rex.app/Contents/Helpers/Rex Server.rex/Contents/MacOS/rex")
  "The rex CLI. It is only a shell alias, so fall back to the app bundle.")

(defun my/navigate (dir)
  "Select the window in DIR, or move Rex focus that way at the frame's edge."
  (let ((win (window-in-direction dir)))
    (cond
     (win (select-window win))
     ((and (not (display-graphic-p))
           (getenv "REX_BLOCK" (selected-frame))
           (file-executable-p my/rex-program))
      (let ((process-environment (or (frame-parameter nil 'environment)
                                     process-environment)))
        (call-process my/rex-program nil 0 nil "focus"
                      (pcase dir ('left "left") ('right "right")
                             ('above "up") ('below "down"))))))))

(map! :nm "C-h" (cmd! (my/navigate 'left))
      :nm "C-j" (cmd! (my/navigate 'below))
      :nm "C-k" (cmd! (my/navigate 'above))
      :nm "C-l" (cmd! (my/navigate 'right)))

;; Oil-style navigation: `-' opens the parent directory in dired with point
;; on the current file (in dired, evil-collection binds `-' to go up again).
;; Press `i' in dired to edit the listing (wdired); :w or ZZ commits, ZQ aborts.
(map! :n "-" #'dired-jump)

;;; Org Mode & Org-Roam

;; Set directories before org loads
(setq org-directory "~/notes"
      org-roam-directory (file-truename "~/notes")
      org-cite-global-bibliography '("~/notes/reference/reference.bib")
      org-startup-with-inline-images t
      org-agenda-files (directory-files (expand-file-name "agenda" org-roam-directory) t "\\.org$")
      org-roam-dailies-directory "daily/")

(defun lw/agenda-files-with-dailies (&rest _)
  "Set `org-agenda-files' to the agenda dir plus daily notes with open TODOs."
  (let* ((agenda (directory-files (expand-file-name "agenda" org-roam-directory) t "\\.org$"))
         (daily-dir (expand-file-name org-roam-dailies-directory org-roam-directory))
         (dailies (and (file-directory-p daily-dir)
                       (split-string
                        (with-output-to-string
                          (with-current-buffer standard-output
                            (call-process "grep" nil t nil "-rlE" "--include=*.org"
                                          "^\\*+ (TODO|NEXT|WAIT|STARTED) " daily-dir)))
                        "\n" t))))
    (setq org-agenda-files (append agenda dailies))))

(advice-add 'org-agenda :before #'lw/agenda-files-with-dailies)
(advice-add 'org-todo-list :before #'lw/agenda-files-with-dailies)

(defun lw/daily-schedule-todos ()
  "In a daily note (YYYY-MM-DD.org), schedule unscheduled open TODOs on that day."
  (when (and buffer-file-name
             (derived-mode-p 'org-mode)
             (string-match "/daily/\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)\\.org\\'"
                           buffer-file-name))
    (let ((date (match-string 1 buffer-file-name)))
      (save-excursion
        (org-with-wide-buffer
         (org-map-entries
          (lambda ()
            (when (and (member (org-get-todo-state) '("TODO" "NEXT" "WAIT" "STARTED"))
                       (not (org-get-scheduled-time (point))))
              (org-schedule nil date)))
          nil nil))))))

(add-hook 'org-mode-hook
          (lambda () (add-hook 'before-save-hook #'lw/daily-schedule-todos nil t)))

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
           "* TODO [[%:link][%:description]]\n\n%i" :immediate-finish t)))

  ;; Org mode hooks for auto-fill
  (add-hook 'org-mode-hook
            (lambda ()
              (visual-line-mode 1)
              (setq fill-column 80)
              (auto-fill-mode 1)
              (add-hook 'fill-nobreak-predicate #'lw/org-no-fill-in-src-block nil t))))

(set-file-template! "~/notes/.+\\.org$" :ignore t)

;; Dropping an image on terminal Emacs (Rex) pastes its path. In org buffers,
;; copy the image into ~/notes/images/ and insert a link to it instead.
(defun lw/org-paste-image-a (orig event)
  (let ((file (car (split-string-shell-command (nth 1 event)))))
    (if (not (and file
                  (derived-mode-p 'org-mode)
                  (string-match-p "\\.\\(png\\|jpe?g\\|gif\\|webp\\|svg\\)\\'" file)
                  (file-exists-p file)))
        (funcall orig event)
      (let ((dest (expand-file-name (file-name-nondirectory file) "~/notes/images/")))
        (copy-file file dest 1)
        (insert (format "[[file:%s]]" (file-relative-name dest)))))))

(advice-add 'xterm-paste :around #'lw/org-paste-image-a)

(after! org-roam
  (require 'org-roam-protocol)
  (setq org-roam-dailies-capture-templates
        '(("d" "default" entry "* %?"
           :target (file+head "%<%Y-%m-%d>.org"
                              "#+title: %<%Y-%m-%d>\n"))))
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
                     <link rel=\"stylesheet\" href=\"/main.css\">
                     <link rel=\"alternate\" type=\"application/atom+xml\" title=\"Lander's Feed\" href=\"/atom.xml\">")

;; Only notes with the file tag :publish: are exported; see
;; `lw/publish-tagged-note'.  Untagging a note does not remove its old
;; .html from ~/notes/html: delete that by hand.
;;
;; Every publish rebuilds every tagged page, so changes to header.html,
;; `org-html-head' or the export filters are always picked up without a
;; forced publish.  Set this back to t if publishing gets slow.
(setq org-publish-use-timestamps-flag nil)

(defun lw/publish-tag-p (file)
  "Non-nil if FILE has the file-level tag \"publish\" in the org-roam DB."
  (org-roam-db-query
   [:select 1 :from tags :inner-join nodes :on (= tags:node-id nodes:id)
    :where (and (= nodes:file $s1) (= nodes:level 0) (= tags:tag "publish"))]
   (expand-file-name file)))

(defun lw/publish-tagged-note (plist file pub-dir)
  "Export FILE to HTML only when it is tagged :publish:."
  (when (lw/publish-tag-p file)
    (org-html-publish-to-html plist file pub-dir)))

(setq org-publish-project-alist
      `(("website"
         :base-directory "~/notes"
         :base-extension "org"
         ;; Never public, whatever their tags say.
         :exclude "\\`\\(?:daily\\|agenda\\|reference\\|html\\)/"
         :publishing-directory ,(expand-file-name "~/notes/html")
         :publishing-function lw/publish-tagged-note
         :headline-levels 3
         :html-preamble lw/html-preamble
         :recursive t)
        ("website-images"
         :base-directory "~/notes/images"
         :base-extension "png\\|jpe?g\\|gif\\|webp\\|svg"
         :publishing-directory ,(expand-file-name "~/notes/html/images")
         :publishing-function org-publish-attachment
         :recursive t)
        ("website-all" :components ("website" "website-images"))))


(defun lw/html-preamble (_plist)
  (with-temp-buffer
    (insert-file-contents "~/.config/doom/header.html")
    (buffer-string)))

(setq org-export-with-broken-links t)

(with-eval-after-load 'ox
  (defun lw/strip-id (link-string backend info)
    (replace-regexp-in-string ".html#ID-[-a-f0-9]+\"" "\"" link-string))

  (add-to-list 'org-export-filter-link-functions #'lw/strip-id)

  ;; Rewrite local image links (images/x.png, ../images/x.png, file:...)
  ;; to root-absolute /images/x.png so they resolve from any note depth.
  ;; Spaces are URL-encoded in the resulting path.
  (defun lw/fix-image-path (link-string _backend _info)
    (replace-regexp-in-string
     "\\(src\\|href\\)=\"\\(?:file://\\)?\\(?:\\.\\./\\|\\./\\)*/?\\(?:[^\"]*/\\)?images/\\([^\"]+\\.\\(?:png\\|jpe?g\\|gif\\|webp\\|svg\\)\\)\""
     (lambda (m)
       (let ((attr (match-string 1 m))
             (file (match-string 2 m)))
         (format "%s=\"/images/%s\"" attr (url-hexify-string (url-unhex-string file) url-path-allowed-chars))))
     link-string t))

  (add-to-list 'org-export-filter-link-functions #'lw/fix-image-path))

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

;; Rust debugging via dape + lldb-dap (ships with Xcode; not on PATH).
(after! dape
  (let ((lldb-dap (or (executable-find "lldb-dap")
                      (string-trim (shell-command-to-string "xcrun -f lldb-dap 2>/dev/null")))))
    (add-to-list 'dape-configs
                 `(lldb-rust
                   modes (rust-mode rustic-mode rust-ts-mode)
                   command ,lldb-dap
                   command-cwd dape-command-cwd
                   :type "lldb-dap"
                   :request "launch"
                   :cwd "."
                   :program (lambda ()
                              (file-relative-name
                               (read-file-name "Binary: " "target/debug/" nil t)
                               default-directory))
                   :args []
                   :stopOnEntry nil
                   ;; rust-lldb's pretty printers for Vec/String/Option etc.
                   :initCommands
                   (lambda ()
                     (let ((etc (expand-file-name
                                 "lib/rustlib/etc/"
                                 (string-trim (shell-command-to-string "rustc --print sysroot")))))
                       (vector (format "command script import \"%slldb_lookup.py\"" etc))))))))

;;; Nix
;; nixd as the language server (nil isn't installed), alejandra as formatter.
(after! lsp-mode
  (add-to-list 'lsp-disabled-clients 'nix-nil)
  (add-to-list 'lsp-disabled-clients 'rnix-lsp)
  (setq lsp-nix-nixd-formatting-command ["alejandra"]))

(after! apheleia
  (setf (alist-get 'alejandra apheleia-formatters) '("alejandra" "--quiet" "-"))
  (setf (alist-get 'nix-mode apheleia-mode-alist) 'alejandra)
  (setf (alist-get 'nix-ts-mode apheleia-mode-alist) 'alejandra))
