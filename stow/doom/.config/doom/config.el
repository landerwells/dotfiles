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
      scroll-margin 0
      confirm-kill-emacs nil)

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
      org-agenda-files '("~/notes/agenda/")
      org-roam-dailies-directory "daily/")

(defun lw/agenda-files-with-dailies (&rest _)
  "Set `org-agenda-files' to the agenda dir plus daily notes with open TODOs."
  (let* ((daily-dir (expand-file-name org-roam-dailies-directory org-roam-directory))
         (dailies (and (file-directory-p daily-dir)
                       (split-string
                        (with-output-to-string
                          (with-current-buffer standard-output
                            (call-process "grep" nil t nil "-rlE" "--include=*.org"
                                          "^\\*+ (TODO|NEXT|WAIT|STARTED) " daily-dir)))
                        "\n" t))))
    (setq org-agenda-files (cons "~/notes/agenda/" dailies))))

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

;; Bibliography, PDF library and notes paths
(setq citar-bibliography '("~/notes/reference/reference.bib")
      citar-library-paths '("~/Books")
      citar-notes-paths '("~/notes"))

;; Org-cite: use CSL (citeproc) with IEEE style for all export backends,
;; including ox-hugo. See https://ox-hugo.scripter.co/doc/org-cite-citations/
(after! oc
  (setq org-cite-csl-styles-dir (expand-file-name "csl" doom-user-dir)
        org-cite-export-processors '((t csl "ieee.csl"))))

;; A note that cites something gets its bibliography printed automatically
;; on HTML export; without it the [1], [2] markers point at nothing.  If the
;; note has a top-level "References" heading the list goes at the end of
;; that section, otherwise a new "* References" heading is appended.  A note
;; with its own #+print_bibliography: is left alone.  This runs on the
;; export copy of the buffer, so the .org file is never changed.
(defun lw/org-auto-bibliography (backend)
  (when (org-export-derived-backend-p backend 'html)
    (let* ((tree (org-element-parse-buffer))
           (refs (org-element-map tree 'headline
                   (lambda (h)
                     (and (= (org-element-property :level h) 1)
                          (string-equal-ignore-case
                           (org-element-property :raw-value h) "References")
                          h))
                   nil t)))
      (when (and (org-element-map tree 'citation #'identity nil t)
                 (not (org-element-map tree 'keyword
                        (lambda (k)
                          (string= (org-element-property :key k)
                                   "PRINT_BIBLIOGRAPHY"))
                        nil t)))
        (if refs
            (progn (goto-char (org-element-property :begin refs))
                   (outline-next-heading)
                   (insert "\n#+print_bibliography:\n"))
          (goto-char (point-max))
          (insert "\n* References\n#+print_bibliography:\n"))))))

(add-hook 'org-export-before-parsing-functions #'lw/org-auto-bibliography)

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
        '(("m" "main" plain "%?"
           :if-new (file+head "main/${title}.org"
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

;; Live word count in org and markdown buffers
(setq doom-modeline-enable-word-count t)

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

;;; Website
;; `org-publish' "landerwells.com" exports ~/notes to ~/notes/html: bin/site-preview
;; shows the result locally, `make' in ~/notes uploads it. main/ holds the
;; zettelkasten notes (published as /notes/) and blog/ the longer articles.
;; Hand-made files (main.css, robots.txt, assets/, extra pages) live in html/
;; itself; publishing only overwrites exported pages, atom.xml and images/.
;;
;; TODO: show publish and update dates on pages.

(setq org-export-with-section-numbers nil
      org-export-with-toc nil
      org-export-with-author nil
      org-export-with-date nil
      org-export-with-timestamps nil
      org-export-with-title nil
      org-export-with-broken-links t
      org-html-postamble nil)

;; HTML5 output, so #+begin_details and #+begin_summary export as real
;; <details>/<summary> elements; main.css draws their [+]/[-] markers.
(setq org-html-doctype "html5"
      org-html-html5-fancy t)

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

(defvar lw/site-url "https://landerwells.com/")
(defvar lw/site-root (expand-file-name "~/notes/"))
(defvar lw/site-html-dir (expand-file-name "html/" lw/site-root))

(defun lw/publish-tag-p (file)
  "Non-nil if FILE has the file-level tag \"publish\" in the org-roam DB."
  (org-roam-db-query
   [:select 1 :from tags :inner-join nodes :on (= tags:node-id nodes:id)
    :where (and (= nodes:file $s1) (= nodes:level 0) (= tags:tag "publish"))]
   (expand-file-name file)))

(defun lw/site-path (file)
  "Path of FILE on the site, without extension: ~/notes/main/x.org -> notes/x."
  (replace-regexp-in-string
   "\\`main/" "notes/"
   (file-name-sans-extension (file-relative-name file lw/site-root))))

(defun lw/publish-tagged-note (plist file _pub-dir)
  "Export FILE to its `lw/site-path' only when it is tagged :publish:."
  (when (lw/publish-tag-p file)
    (org-html-publish-to-html
     plist file
     (file-name-directory
      (expand-file-name (lw/site-path file) lw/site-html-dir)))))

(setq org-publish-project-alist
      `(("landerwells.com"
         :base-directory ,lw/site-root
         :base-extension "org"
         ;; Never public, whatever their tags say.
         :exclude "\\`\\(?:daily\\|agenda\\|reference\\|html\\)/"
         :publishing-directory ,lw/site-html-dir
         :publishing-function lw/publish-tagged-note
         :headline-levels 3
         :html-preamble lw/html-preamble
         :completion-function (lw/publish-images lw/publish-atom-feed)
         :recursive t)))

;; Only images that an exported page uses are public.  html/images is
;; rebuilt from scratch each time, so hand-placed
;; images belong in html/assets.
(defun lw/publish-images (&optional _plist)
  "Fill html/images with just the ~/notes/images files the site's pages use."
  (let ((out (expand-file-name "images/" lw/site-html-dir))
        images)
    (dolist (page (directory-files-recursively lw/site-html-dir "\\.html\\'"))
      (with-temp-buffer
        (insert-file-contents page)
        (while (re-search-forward "\\(?:src\\|href\\)=\"/images/\\([^\"]+\\)\"" nil t)
          (cl-pushnew (decode-coding-string
                       (url-unhex-string (string-replace "&amp;" "&" (match-string 1)))
                       'utf-8)
                      images :test #'equal))))
    (when (file-directory-p out)
      (delete-directory out t))
    (dolist (image images)
      (let ((src (expand-file-name (concat "images/" image) lw/site-root))
            (dest (expand-file-name image out)))
        (if (not (file-exists-p src))
            (message "images: %s is used but missing" src)
          (make-directory (file-name-directory dest) t)
          (copy-file src dest t t))))))

(defun lw/html-preamble (_plist)
  (with-temp-buffer
    (insert-file-contents "~/.config/doom/header.html")
    (buffer-string)))

;; Atom feed: after the pages publish, every note whose #+filetags has
;; both :publish: and :rss: becomes an entry in html/atom.xml, newest
;; first.  An entry needs #+date; #+description becomes its summary and
;; the exported page body becomes its content.  The file is rewritten
;; from scratch each time, so don't edit html/atom.xml by hand.
(defun lw/note-keywords (file)
  "Alist of (keyword . value) for the #+KEYWORD lines at the top of FILE."
  (with-temp-buffer
    (insert-file-contents file nil 0 4096)
    (let ((case-fold-search t) kws)
      (while (re-search-forward "^#\\+\\([a-z_]+\\):[ \t]*\\(.*?\\)[ \t]*$" nil t)
        (push (cons (downcase (match-string 1)) (match-string 2)) kws))
      (nreverse kws))))

(defun lw/parse-note-date (s)
  "Parse a #+date like \"December 24, 2026 06:15 PM\" as local time."
  (when (and s (string-match-p "[0-9]\\{4\\}" s))
    (let* ((p (parse-time-string s))
           (hour (or (nth 2 p) 0)))
      ;; parse-time-string ignores AM/PM.
      (cond ((and (string-match-p "PM" s) (< hour 12)) (setq hour (+ hour 12)))
            ((and (string-match-p "AM" s) (= hour 12)) (setq hour 0)))
      (encode-time (list (or (nth 0 p) 0) (or (nth 1 p) 0) hour
                         (nth 3 p) (nth 4 p) (nth 5 p) nil -1 nil)))))

(defun lw/note-url (file)
  "Public URL of FILE: ~/notes/main/x.org -> https://.../notes/x."
  (concat lw/site-url
          (replace-regexp-in-string "\\(?:\\`\\|/\\)index\\'" "" (lw/site-path file))))

(defun lw/published-body (file)
  "Inner HTML of the content div of FILE's exported page, or nil."
  (let ((html (expand-file-name (concat (lw/site-path file) ".html")
                                lw/site-html-dir)))
    (when (file-exists-p html)
      (with-temp-buffer
        (insert-file-contents html)
        (when (re-search-forward "<div id=\"content\"[^>]*>" nil t)
          (let ((beg (point)))
            (when (and (search-forward "</body>" nil t)
                       (search-backward "</div>" beg t))
              (string-trim (buffer-substring-no-properties beg (point))))))))))

(defun lw/atom-time (time)
  (format-time-string "%Y-%m-%dT%H:%M:%S%:z" time))

(defun lw/publish-atom-feed (&optional _plist)
  "Write atom.xml from every note tagged both :publish: and :rss:."
  (require 'xml)
  (let (entries)
    (dolist (file (org-publish-get-base-files
                   (assoc "landerwells.com" org-publish-project-alist)))
      (let* ((kw (lw/note-keywords file))
             (tags (split-string (or (cdr (assoc "filetags" kw)) "") "[: \t]+" t))
             (time (lw/parse-note-date (cdr (assoc "date" kw)))))
        (when (and (member "publish" tags) (member "rss" tags))
          (if (not time)
              (message "atom: skipping %s, it has no #+date" file)
            (push (list :title (or (cdr (assoc "title" kw))
                                   (file-name-base file))
                        :url (lw/note-url file)
                        :time time
                        :summary (cdr (assoc "description" kw))
                        :content (lw/published-body file))
                  entries)))))
    (setq entries (sort entries (lambda (a b)
                                  (time-less-p (plist-get b :time)
                                               (plist-get a :time)))))
    (with-temp-file (expand-file-name "atom.xml" lw/site-html-dir)
      (insert "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
              "<feed xmlns=\"http://www.w3.org/2005/Atom\">\n"
              "  <title>Lander's Feed</title>\n"
              (format "  <link href=\"%satom.xml\" rel=\"self\"/>\n" lw/site-url)
              (format "  <link href=\"%s\"/>\n" lw/site-url)
              (format "  <id>%s</id>\n" lw/site-url)
              ;; Newest entry's date, so republishing alone doesn't
              ;; make feed readers think something changed.
              (format "  <updated>%s</updated>\n"
                      (lw/atom-time (if entries (plist-get (car entries) :time)
                                      0)))
              "  <author><name>Lander Wells</name></author>\n")
      (dolist (e entries)
        (let ((stamp (lw/atom-time (plist-get e :time))))
          (insert "  <entry>\n"
                  (format "    <title>%s</title>\n" (xml-escape-string (plist-get e :title)))
                  (format "    <link href=\"%s\"/>\n" (plist-get e :url))
                  (format "    <id>%s</id>\n" (plist-get e :url))
                  (format "    <published>%s</published>\n" stamp)
                  (format "    <updated>%s</updated>\n" stamp))
          (when-let* ((s (plist-get e :summary)))
            (insert (format "    <summary>%s</summary>\n" (xml-escape-string s))))
          ;; xml:base lets feed readers resolve the page's relative and
          ;; root-relative (/images/...) links.
          (when-let* ((c (plist-get e :content)))
            (insert (format "    <content type=\"html\" xml:base=\"%s\">%s</content>\n"
                            (plist-get e :url) (xml-escape-string c))))
          (insert "  </entry>\n")))
      (insert "</feed>\n"))))

(with-eval-after-load 'ox
  (defun lw/strip-id (link-string backend info)
    (replace-regexp-in-string ".html#ID-[-a-f0-9]+\"" "\"" link-string))

  (add-to-list 'org-export-filter-link-functions #'lw/strip-id)

  ;; A folder's index page is the folder: link to blog/, not blog/index,
  ;; so search engines see one URL per page (nginx redirects the rest).
  ;; Appended, so it runs after `lw/strip-id' has made the link "index".
  (defun lw/strip-index (link-string _backend _info)
    (replace-regexp-in-string
     "href=\"\\([^\":]*/\\)?index\\(?:\\.html\\)?\""
     (lambda (m) (format "href=\"%s\"" (or (match-string 1 m) "./")))
     link-string t t))

  (add-to-list 'org-export-filter-link-functions #'lw/strip-index t)

  ;; ~/notes/main/ is published as /notes/, so links into it from other
  ;; folders (main/x, ../main/x) must say notes/ instead.
  (defun lw/fix-main-path (link-string _backend _info)
    (replace-regexp-in-string "href=\"\\(\\(?:\\.\\./\\)*\\)main/"
                              "href=\"\\1notes/" link-string))

  (add-to-list 'org-export-filter-link-functions #'lw/fix-main-path)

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

;;; Man pages

;; zsh's man opens pages here, each in a new emacsclient frame.
(defun lw/man-frame (topic)
  "Show the man page for TOPIC alone in this frame, which q then closes."
  (let ((Man-notify-method 'meek)
        (Man-prefer-synchronous-call t))
    (switch-to-buffer (man topic) nil t))
  (delete-other-windows)
  (goto-char (point-min))
  (set-frame-parameter nil 'lw/man t))

(defun lw/man-quit ()
  "Close a `lw/man-frame' frame, or quit the window as usual."
  (interactive)
  (if (frame-parameter nil 'lw/man)
      (save-buffers-kill-terminal)
    (quit-window)))

(map! :after man :map Man-mode-map :n "q" #'lw/man-quit)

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
