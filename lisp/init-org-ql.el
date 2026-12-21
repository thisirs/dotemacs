;;; init-org-ql.el --- -*- lexical-binding: t; -*-

;; https://github.com/alphapapa/org-ql
(use-package org-ql                     ; Org Query Language, search command, and agenda-like view
  :preface
  (autoload-after org-ql-projects org-ql)
  :config
  (defvar org-ql-projects-sources
    `((inbox ,(expand-file-name "Org/someday.org" personal-directory))
      (fixed ,projects-directory)
      (projects ,projects-directory :git t)
      (projects ,(expand-file-name "enseignements/repositories" personal-directory)
                :git t :depth 2)
      (project ,(expand-file-name "conf-files" personal-directory))
      (project "~/.emacs.d")
      (project ,(expand-file-name "anki" personal-directory)
               :files ("todo.org" "queue.org"))
      (projects ,(expand-file-name "recherche/projects" personal-directory)
                :keep t :research t :prefix t)
      (projects ,(expand-file-name "recherche/PoC" personal-directory)
                :keep t :research t :prefix t)
      (ignore "/obsolete/"))
    "Every source of todos shown by `org-ql-projects'.
Each entry is (KIND ARG . PLIST), KIND being one of:

  (inbox FILE)      A loose todo file, shown in the \"Inbox\" group.
  (fixed DIR)       DIR's own todo.org, for housekeeping tasks of a
                    directory that is not a project.  Unlike for a
                    project, todo.org files below DIR are not added.  Shown in its own
                    group after Inbox, in the order of this list.
  (project DIR)     A single project rooted at DIR.
  (projects DIR)    Every directory below DIR with a todo.org is a
                    project.  The search stops at the first such
                    directory, so a project's subdirectories are never
                    projects themselves.
  (ignore REGEXP)   Drop the projects whose root matches REGEXP.

Projects, from `project' or `projects' entries, are shown after the
fixed groups, most recently active first.  Their PLIST can hold:

  :files LIST   Org files of the project, relative to its root and
                possibly wildcards.  Defaults to (\"todo.org\").  Either
                way, the todo.org files of its subdirectories are
                added, see `org-ql-projects--nested-todos', except
                those matching an `ignore' entry.
  :keep t       Show the project even with no open todo.
  :research t   Include it in the research view, see `org-ql-projects'.

for `project' and `fixed' entries only:

  :name STRING  Group header, instead of the directory's name.

and for `projects' entries only:

  :git t        Only count directories that are Git repositories.
                Such a repository is a project as soon as it has a
                todo.org, at its root or in a subdirectory.
  :depth N      How many levels below DIR to look, 1 by default.
  :prefix t     Name projects \"DIR-NAME/SUB\" instead of \"SUB\".

A project whose todo.org is tagged `closed' (via #+FILETAGS:) is not
listed, which is how a finished project with :keep goes away.")

  (defun org-ql-projects--closed-p (root)
    "Non-nil if ROOT's todo.org is tagged `closed' via #+FILETAGS:."
    (let ((file (expand-file-name "todo.org" root)))
      (and (file-readable-p file)
           (with-temp-buffer
             (insert-file-contents file)
             (let ((case-fold-search t))
               (re-search-forward "^#\\+FILETAGS:.*:closed:" nil t))))))

  (defvar org-ql-projects-nested-depth 2
    "How many levels below a project's root to look for todo.org files.
See `org-ql-projects--nested-todos'.")

  (defun org-ql-projects--nested-todos (root)
    "The todo.org files in the subdirectories of project ROOT.
For projects split into parts, such as a course into chapters, each
with its own todo list.  The search goes at most
`org-ql-projects-nested-depth' levels down, and skips hidden
directories and Git repositories, which are projects of their own."
    (let (files)
      (named-let walk ((dir root) (depth org-ql-projects-nested-depth))
        (when (> depth 0)
          (dolist (sub (directory-files dir t "\\`[^.]"))
            (when (and (file-directory-p sub)
                       (not (file-exists-p (expand-file-name ".git" sub))))
              (let ((todo (expand-file-name "todo.org" sub)))
                (when (file-exists-p todo)
                  (push todo files)))
              (walk sub (1- depth))))))
      (nreverse files)))

  (defun org-ql-projects--scan (dir depth git)
    "Project roots below DIR, at most DEPTH levels down.
A directory is a project when it has a todo.org.  With GIT non-nil,
it must also be a Git repository, and a todo.org in a subdirectory
is enough (see `org-ql-projects--nested-todos').  The search does
not descend into a project, nor into any Git repository."
    (when (file-directory-p dir)
      (mapcan (lambda (sub)
                (let ((sub (file-name-as-directory sub)))
                  (cond ((if git
                             (and (file-exists-p (expand-file-name ".git" sub))
                                  (or (file-exists-p (expand-file-name "todo.org" sub))
                                      (org-ql-projects--nested-todos sub)))
                           (file-exists-p (expand-file-name "todo.org" sub)))
                         (list sub))
                        ((and (> depth 1)
                              (not (file-exists-p (expand-file-name ".git" sub))))
                         (org-ql-projects--scan sub (1- depth) git)))))
              (seq-filter #'file-directory-p (directory-files dir t "\\`[^.]")))))

  (defun org-ql-projects--make (root name plist &optional nested)
    "Project record for ROOT, displayed as NAME, with options PLIST.
It is a plist with :root, :name, :files (existing absolute paths,
see `org-ql-projects-sources', then with NESTED non-nil the nested
todo.org files), :keep and :research."
    (list :root root
          :name name
          :files (delete-dups
                  (append
                   (mapcan (lambda (file)
                             (file-expand-wildcards (expand-file-name file root)))
                           (or (plist-get plist :files) '("todo.org")))
                   (and nested (org-ql-projects--nested-todos root))))
          :keep (plist-get plist :keep)
          :research (plist-get plist :research)))

  (defun org-ql-projects--projects (kinds)
    "Project records from the `org-ql-projects-sources' entries of KINDS.
KINDS is a list of entry kinds, such as (project projects).  Projects
with no existing file, ignored, or closed are left out."
    (let ((ignore (mapcar #'cadr (seq-filter (lambda (entry) (eq (car entry) 'ignore))
                                             org-ql-projects-sources)))
          projects)
      (pcase-dolist (`(,kind ,arg . ,plist) org-ql-projects-sources)
        (when (memq kind kinds)
          (let ((dir (file-name-as-directory (expand-file-name arg))))
            (pcase kind
              ((or 'project 'fixed)
               (push (org-ql-projects--make
                      dir (or (plist-get plist :name)
                              (file-name-nondirectory (directory-file-name dir)))
                      plist (eq kind 'project))
                     projects))
              ('projects
               (let ((base (if (plist-get plist :prefix)
                               (file-name-directory (directory-file-name dir))
                             dir)))
                 (dolist (root (org-ql-projects--scan dir (or (plist-get plist :depth) 1)
                                                      (plist-get plist :git)))
                   (push (org-ql-projects--make
                          root (directory-file-name (substring root (length base)))
                          plist t)
                         projects))))))))
      (dolist (project projects)
        (plist-put project :files
                   (seq-remove (lambda (file)
                                 (seq-some (lambda (re) (string-match-p re file)) ignore))
                               (plist-get project :files))))
      (seq-filter (lambda (project)
                    (let ((root (plist-get project :root)))
                      (and (plist-get project :files)
                           (not (seq-some (lambda (re) (string-match-p re root)) ignore))
                           (not (org-ql-projects--closed-p root)))))
                  (seq-uniq (nreverse projects)
                            (lambda (a b) (equal (plist-get a :root) (plist-get b :root)))))))


  (defun org-ql-projects--activity (root)
    "Last-activity time of project ROOT, in seconds since the epoch.
The date of the last Git commit, falling back to todo.org's mtime
for projects that are not repositories, and to ROOT's own mtime
when there is no todo.org either."
    (or (let ((default-directory root))
          (ignore-errors
            (string-to-number (car (process-lines "git" "log" "-1" "--format=%ct")))))
        (float-time (file-attribute-modification-time
                     (file-attributes
                      (let ((todo (expand-file-name "todo.org" root)))
                        (if (file-exists-p todo) todo root)))))))


  (defun org-ql-projects--git-status (root)
    "Git status of project ROOT, as a string to append to its name.
Empty for a clean repository, and for a project that is not one at
all.  Otherwise the counts `git status --porcelain' reports, in that
order: staged files after a plus sign, modified but unstaged ones
after an asterisk, untracked ones after a question mark, then how far
the branch is ahead of and behind its upstream, after ↑ and ↓."
    (let ((default-directory root)
          (staged 0) (unstaged 0) (untracked 0)
          branch lines parts)
      (setq lines (ignore-errors
                    (process-lines "git" "--no-optional-locks" "status"
                                   "--porcelain" "--branch")))
      (setq branch (car lines))
      (dolist (line (cdr lines))
        (if (string-prefix-p "??" line)
            (setq untracked (1+ untracked))
          (unless (eq (aref line 0) ?\s)
            (setq staged (1+ staged)))
          (unless (eq (aref line 1) ?\s)
            (setq unstaged (1+ unstaged)))))
      (when (> staged 0) (push (format "+%d" staged) parts))
      (when (> unstaged 0) (push (format "*%d" unstaged) parts))
      (when (> untracked 0) (push (format "?%d" untracked) parts))
      ;; The --branch line reads like "## master...origin/master
      ;; [ahead 1, behind 2]"; either half of the bracket can be missing,
      ;; as can the bracket and the upstream themselves.
      (when (and branch (string-match "ahead \\([0-9]+\\)" branch))
        (push (concat "↑" (match-string 1 branch)) parts))
      (when (and branch (string-match "behind \\([0-9]+\\)" branch))
        (push (concat "↓" (match-string 1 branch)) parts))
      (if parts
          (concat "  " (string-join (nreverse parts) " "))
        "")))

  (defun org-ql-projects--subdir-label (file root)
    "\"[SUBDIR] \" if FILE is in a subdirectory of project ROOT, else \"\".
Always \"\" for `personal-directory', the root of the Inbox group,
whose files are not the parts of a project."
    (let ((dir (directory-file-name
                (file-relative-name (file-name-directory file) root))))
      (if (or (equal dir ".")
              (file-equal-p root personal-directory))
          ""
        (format "[%s] " dir))))

  (defun org-ql-projects--label-item (item root)
    "ITEM, prefixed with its subdirectory of project ROOT if it has one.
So that the todos of a project's parts, such as a course's chapters,
say which part they come from.  The prefix gets the properties of
the text it is inserted before, so that commands acting on the item
still work on it.  The whole item also gets ROOT as the text property
`org-ql-projects-item-root', for `org-ql-projects--redraw-line'."
    (let* ((marker (or (get-text-property 0 'org-marker item)
                       (get-text-property 0 'org-hd-marker item)))
           (file (and marker (buffer-file-name (marker-buffer marker))))
           (label (if file (org-ql-projects--subdir-label file root) ""))
           (item (if (equal label "")
                     (copy-sequence item)
                   ;; After the indentation, so that labelled items stay
                   ;; aligned with the others.
                   (let ((indent (progn (string-match "\\` *" item) (match-end 0))))
                     (concat (substring item 0 indent)
                             (apply #'propertize label (text-properties-at indent item))
                             (substring item indent))))))
      (put-text-property 0 (length item) 'org-ql-projects-item-root root item)
      item))

  (defvar org-ql-projects--redraw-root nil
    "Project root of the line `org-ql-projects--redraw-line' redraws.")

  (defun org-ql-projects--redraw-prefix ()
    "Prefix of an item redrawn by `org-ql-projects--redraw-line'.
Called by `org-agenda-format-item' in the item's org buffer."
    (concat "  " (if (and org-ql-projects--redraw-root buffer-file-name)
                     (org-ql-projects--subdir-label buffer-file-name
                                                    org-ql-projects--redraw-root)
                   "")))

  (defun org-ql-projects--redraw-line (fn &rest args)
    "Keep an org-ql item's indentation and label when it is redrawn.
Around `org-agenda-change-all-lines', which redraws an item after a
change, such as of its todo state, with `org-agenda-format-item'.
The prefix it uses is the line's `format' property, which org-ql
items do not have, or else whatever agenda was last compiled: the
item then loses the two spaces org-ql-view indents it with, and the
label of `org-ql-projects--label-item'.  In an org-ql view, this
supplies a prefix that puts both back."
    (if (not (local-variable-p 'org-ql-view-query))
        (apply fn args)
      (let ((org-ql-projects--redraw-root (org-get-at-bol 'org-ql-projects-item-root))
            (org-prefix-format-compiled
             (let ((org-agenda-prefix-format
                    '((search . "%(org-ql-projects--redraw-prefix)")))
                   (org-prefix-format-compiled nil))
               (org-compile-prefix-format 'search)
               org-prefix-format-compiled)))
        (apply fn args))))

  (advice-add 'org-agenda-change-all-lines :around #'org-ql-projects--redraw-line)

  (defun org-ql-projects--group-spec (project)
    "Super-group spec matching the org files of PROJECT, a project record.
See `org-ql-projects--make'.  The group matches the files' full
paths rather than the root prefix, so a project nested inside
another cannot swallow its items.

The group name carries the root as the text property
`org-ql-projects-root'.  `org-super-agenda--make-agenda-header'
copies the name's properties onto the header line, which is what
`org-ql-projects-dired' reads.  Since the super-group specs are
saved buffer-locally, this survives refreshing the view.

With :keep, the group is shown even with no todo: the name also
carries the project's files as `org-ql-projects-keep', which tells
`org-ql-projects--add-placeholders' to feed the group a placeholder
item, and the group matches that item too.

Items from a subdirectory's todo.org are labelled with it, see
`org-ql-projects--label-item'."
    (let ((root (plist-get project :root))
          (files (plist-get project :files))
          (keep (plist-get project :keep)))
      (append
       (list :name (propertize (concat (plist-get project :name)
                                       (org-ql-projects--git-status root))
                               'org-ql-projects-root root
                               'org-ql-projects-keep (and keep files)
                               'mouse-face 'highlight
                               'follow-link t
                               'help-echo (format "mouse-1: Dired %s" root))
             :file-path (mapcar #'regexp-quote files)
             ;; A form, which `org-super-agenda' wraps in a lambda of `it'.
             :transformer `(org-ql-projects--label-item it ,root))
       (when keep
         ;; A quoted lambda, not a closure: `org-super-agenda' names
         ;; :pred groups by pattern-matching on `(lambda . ,_)'.
         (list :pred `(lambda (item)
                        (equal (get-text-property 0 'org-ql-projects-placeholder item)
                               ,root)))))))

  (defun org-ql-projects--inbox-group-spec (files)
    "Super-group spec of the Inbox, matching FILES.
Like a project's (see `org-ql-projects--group-spec'), with
`personal-directory' as root, so that the group has the [claude],
[do marked] and [do all] buttons."
    (let ((root (expand-file-name personal-directory)))
      (list :name (propertize "Inbox" 'org-ql-projects-root root
                              'mouse-face 'highlight 'follow-link t
                              'help-echo (format "mouse-1: Dired %s" root))
            :file-path (mapcar #'regexp-quote files)
            :transformer `(org-ql-projects--label-item it ,root))))

  (defun org-ql-projects--placeholder (root)
    "Agenda line standing in for the missing todos of project ROOT.
It carries the header's keymap, so RET or a click on it opens Dired
on ROOT like on the header itself."
    (propertize "  (no open todo)"
                'face 'shadow
                'org-ql-projects-placeholder root
                'org-ql-projects-root root
                'keymap org-super-agenda-header-map
                'mouse-face 'highlight))

  (defun org-ql-projects--add-placeholders (fn all-items)
    "Call FN on ALL-ITEMS plus placeholders for the empty kept groups.
Around advice for `org-super-agenda--group-items', which drops
empty groups.  A group is kept when its name carries
`org-ql-projects-keep' (see `org-ql-projects--group-spec'); it gets
a placeholder only if no item comes from its project's files.
Doing it here rather than in `org-ql-projects' is what makes it
survive refreshing the view."
    (let ((files (delete-dups
                  (delq nil (mapcar (lambda (item)
                                      (when-let* ((marker (or (get-text-property 0 'org-marker item)
                                                              (get-text-property 0 'org-hd-marker item)))
                                                  (buffer (marker-buffer marker)))
                                        (buffer-file-name buffer)))
                                    all-items))))
          placeholders)
      (dolist (group (and (listp org-super-agenda-groups) org-super-agenda-groups))
        (let* ((name (plist-get group :name))
               (keep (and (stringp name)
                          (get-text-property 0 'org-ql-projects-keep name)))
               (root (and keep (get-text-property 0 'org-ql-projects-root name))))
          (when (and root
                     (not (seq-intersection keep (mapcar #'expand-file-name files))))
            (push (org-ql-projects--placeholder root) placeholders))))
      (funcall fn (append all-items (nreverse placeholders)))))

  (advice-add 'org-super-agenda--group-items :around #'org-ql-projects--add-placeholders)

  (defun org-ql-projects--groups (projects)
    "Super-group specs for PROJECTS, most recently active first."
    (mapcar #'cdr
            (sort (mapcar (lambda (project)
                            (cons (org-ql-projects--activity (plist-get project :root))
                                  (org-ql-projects--group-spec project)))
                          projects)
                  (lambda (a b) (> (car a) (car b))))))

  (defun org-ql-projects-dired ()
    "Open Dired on the project of the group header at point."
    (interactive)
    (let ((root (org-get-at-bol 'org-ql-projects-root)))
      (unless root
        (user-error "No project attached to this line"))
      (dired root)))

  (defun org-ql-projects-dired-mouse (event)
    "Open Dired on the project of the group header clicked in EVENT.
Off a project header, fall back to `org-agenda-goto-mouse'.  That
makes this safe to bind in `org-ql-view-map' too, which is what
catches clicks to the right of a header: the header string is
only as wide as its name, so the rest of the line is not covered
by `org-super-agenda-header-map'."
    (interactive "e")
    (mouse-set-point event)
    (if (org-get-at-bol 'org-ql-projects-root)
        (org-ql-projects-dired)
      (org-agenda-goto-mouse event)))

  (defun org-ql-projects-display ()
    "Display the thing at point in another window, without selecting it.
On a project group header, that is Dired on the project; elsewhere,
the entry at point, as `org-agenda-show-and-scroll-up' does."
    (interactive)
    (if-let* ((root (org-get-at-bol 'org-ql-projects-root)))
        (display-buffer (dired-noselect root))
      (call-interactively #'org-agenda-show-and-scroll-up)))

  (defun org-ql-projects--header-line-p ()
    "Non-nil if the line at point is a group header."
    (get-text-property (line-beginning-position) 'org-super-agenda-header))

  (defun org-ql-projects-next-header (&optional n)
    "Move to the Nth next group header (previous, if N is negative)."
    (interactive "p")
    (let ((step (if (< (or n 1) 0) -1 1)))
      (dotimes (_ (abs (or n 1)))
        (let ((pos (save-excursion
                     (forward-line step)
                     (while (and (not (org-ql-projects--header-line-p))
                                 (zerop (forward-line step))))
                     (and (org-ql-projects--header-line-p) (point)))))
          (unless pos
            (user-error "No %s header" (if (> step 0) "next" "previous")))
          (goto-char pos)))))

  (defun org-ql-projects-previous-header (&optional n)
    "Move to the Nth previous group header."
    (interactive "p")
    (org-ql-projects-next-header (- (or n 1))))

  ;; Claude sessions, in tmux through claude-p.  Its pane lookup and
  ;; launcher are internal, but they are exactly what is needed here.
  (declare-function claude-p--tmux-claude-pane-at "claude-p")
  (declare-function claude-p--tmux-show-window "claude-p")
  (declare-function claude-p--tmux-claude "claude-p")
  (defvar claude-p-scratch-claude-directory)
  (defvar claude-p-scratch-claude-model)
  (defvar claude-p-tmux-executable)
  (defvar claude-p-executable)
  (declare-function claude-p--claude-has-history-p "claude-p")
  (declare-function claude-p--raise-terminal "claude-p")

  (defun org-ql-projects--item-file ()
    "File of the agenda item at point, or nil."
    (when-let* ((marker (or (org-get-at-bol 'org-marker)
                            (org-get-at-bol 'org-hd-marker)))
                (buffer (marker-buffer marker)))
      (buffer-file-name buffer)))

  (defun org-ql-projects--root-at-point ()
    "Project root of the header or item at point.
For an item, the root its project group gave it, see
`org-ql-projects--label-item'; in a group with no project, such as
\"Inbox\", the enclosing Git repository of its file, or else the
file's directory."
    (or (org-get-at-bol 'org-ql-projects-root)
        (org-get-at-bol 'org-ql-projects-item-root)
        (when-let* ((file (org-ql-projects--item-file)))
          (expand-file-name
           (or (locate-dominating-file file ".git")
               (file-name-directory file))))
        (user-error "No project or item on this line")))

  (defun org-ql-projects--claude (root)
    "Go to the Claude session of project ROOT, or start one.
A tmux pane running `claude' in ROOT is brought up; otherwise a new
tmux window starts it there."
    (require 'claude-p)
    (if-let* ((window (claude-p--tmux-claude-pane-at root)))
        (progn (claude-p--tmux-show-window window)
               (claude-p--raise-terminal))
      (claude-p--tmux-claude root)))

  (defun org-ql-projects-claude ()
    "Go to the Claude session of the project of the item at point.
See `org-ql-projects--claude' and `org-ql-projects--root-at-point'.
On a header, the [claude] button does the same."
    (interactive)
    (org-ql-projects--claude (org-ql-projects--root-at-point)))

  (defun org-ql-projects--selected-items ()
    "The items to send to Claude, as (MARKER . ROOT) in view order.
The bulk-marked items (`m' and friends) if any, else those of the
lines in the region, else the item at point.  ROOT is the item's
project root, see `org-ql-projects--root-at-point'."
    (let ((marked (and org-agenda-bulk-marked-entries t))
          (start (if (use-region-p) (region-beginning) (line-beginning-position)))
          (end (if (use-region-p) (region-end) (line-end-position)))
          items)
      (save-excursion
        (goto-char (if marked (point-min) start))
        (while (and (not (eobp)) (or marked (< (point) end)))
          (when-let* ((marker (org-get-at-bol 'org-hd-marker)))
            (when (or (not marked) (org-agenda-bulk-marked-p))
              (push (cons marker (org-ql-projects--root-at-point)) items)))
          (forward-line 1)))
      (or (nreverse items)
          (user-error "No item marked, in the region or at point"))))

  (defconst org-ql-projects--do-instruction
    "Do these todo items of my org files, in order.  Read each entry \
\(heading and body) first.  Mark each one done when it is: DONE, with a \
CLOSED timestamp and a body line saying what was done.  If one cannot be \
done, say why and leave it as it is."
    "What Claude is asked by default about the items sent to it.")

  (defun org-ql-projects--claude-pane-at (dir)
    "Id of a tmux pane running `claude' in DIR, or nil.
Like `claude-p--tmux-claude-pane-at', but the pane rather than its
window: a prompt pasted into a window goes to its active pane, which
need not be the Claude one when the window is split."
    (let ((dir (directory-file-name (file-truename dir))))
      (with-temp-buffer
        (when (zerop (call-process
                      claude-p-tmux-executable nil t nil "list-panes" "-a" "-F"
                      "#{pane_id}\t#{pane_current_command}\t#{pane_current_path}"))
          (seq-some (lambda (line)
                      (pcase (split-string line "\t")
                        (`(,pane "claude" ,path)
                         (and (equal (directory-file-name path) dir) pane))))
                    (split-string (buffer-string) "\n" t))))))

  (defun org-ql-projects--paste-to-claude (pane prompt)
    "Paste PROMPT into the Claude session of tmux PANE, submit it, show it.
It goes as a bracketed paste, so that its newlines do not submit it
piecemeal.  A session busy with a turn queues it for after that turn."
    (let ((file (make-temp-file "org-ql-claude-" nil ".txt")))
      (unwind-protect
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region prompt nil file nil 'silent)
            (call-process claude-p-tmux-executable nil nil nil
                          "load-buffer" "-b" "org-ql-claude" file)
            (call-process claude-p-tmux-executable nil nil nil
                          "paste-buffer" "-p" "-d" "-b" "org-ql-claude"
                          "-t" pane)
            ;; Let Claude take the paste in before the Enter that submits it
            (sleep-for 0.2)
            (call-process claude-p-tmux-executable nil nil nil
                          "send-keys" "-t" pane "Enter"))
        (delete-file file))
      (claude-p--tmux-show-window pane)
      (claude-p--raise-terminal)))

  (defun org-ql-projects--scratch-claude (prompt)
    "Give PROMPT to the long-lived scratch Claude session (\"n S\").
If a tmux pane runs `claude' in `claude-p-scratch-claude-directory',
PROMPT is pasted into it and submitted, and its window brought up;
otherwise a new tmux window starts that session with PROMPT, as
`claude-p-scratch-claude' would, continuing the directory's last
conversation if it has one."
    (require 'claude-p)
    (unless (claude-p--tmux-server-running-p)
      (user-error "claude-p: no tmux server running"))
    (let* ((dir (file-name-as-directory
                 (expand-file-name claude-p-scratch-claude-directory)))
           (pane (and (file-directory-p dir)
                      (org-ql-projects--claude-pane-at dir))))
      (if pane
          (org-ql-projects--paste-to-claude pane prompt)
        (claude-p--check-executable claude-p-executable)
        (unless (file-directory-p (expand-file-name ".git" dir))
          (make-directory dir t)
          (call-process "git" nil nil nil "init" "-q" dir))
        (apply #'start-process "claude-p-tmux" nil claude-p-tmux-executable
               "new-window" "-n" "scratch" "-c" dir claude-p-executable
               "--model" claude-p-scratch-claude-model
               (append (and (claude-p--claude-has-history-p dir) '("--continue"))
                       (list prompt)))
        (claude-p--raise-terminal))))

  (defun org-ql-projects--send-items (items &optional instruction)
    "Send ITEMS, a list of (MARKER . ROOT), to a Claude session.
They go as \"FILE:LINE heading\" references, for Claude to read from
the files, after INSTRUCTION or `org-ql-projects--do-instruction'.

The session starts in the items' project root if they share one, in
`personal-directory' otherwise.  For the latter, the Inbox's root, the
prompt goes to the long-lived scratch session instead, see
`org-ql-projects--scratch-claude'.  Otherwise a tmux pane already
running `claude' in that root gets the prompt, pasted and submitted
(queued after its current turn if it is busy), and a new tmux window
starts one only if there is none.  The items' org buffers are saved
first, so that Claude reads what the view shows.  The items sent are
unmarked, the other marks are left alone."
    (require 'claude-p)
    (let* ((roots (delete-dups (mapcar #'cdr items)))
           (dir (if (cdr roots) personal-directory (car roots)))
           (markers (mapcar #'car items))
           (refs (mapcar
                  (lambda (marker)
                    (org-with-point-at marker
                      (when (buffer-modified-p) (save-buffer))
                      (format "- %s:%d %s" (buffer-file-name) (line-number-at-pos)
                              (substring-no-properties (org-get-heading t t t t)))))
                  markers)))
      (let ((prompt (concat (or instruction org-ql-projects--do-instruction)
                            "\n\nThe items (file:line heading):\n"
                            (string-join refs "\n"))))
        (if (file-equal-p dir personal-directory)
            ;; The Inbox's items belong to no project: the long-lived
            ;; scratch session ("n S"), rather than the whole tree.
            (org-ql-projects--scratch-claude prompt)
          (if-let* (((claude-p--tmux-server-running-p))
                    (pane (org-ql-projects--claude-pane-at dir)))
              (org-ql-projects--paste-to-claude pane prompt)
            (claude-p--tmux-claude dir prompt))))
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (when (and (org-agenda-bulk-marked-p)
                     (member (org-get-at-bol 'org-hd-marker) markers))
            (save-excursion (org-agenda-bulk-unmark)))
          (forward-line 1)))
      (message "Sent %d item%s to Claude in %s" (length items)
               (if (cdr items) "s" "") (abbreviate-file-name dir))))

  (defun org-ql-projects-claude-send (&optional instruction)
    "Send the selected items to a Claude session of their project, to do them.
The items are the bulk-marked ones, or those in the region, or the
one at point (see `org-ql-projects--selected-items').  With a prefix
argument, INSTRUCTION is read and sent instead, to discuss or sort
the items rather than do them.  See `org-ql-projects--send-items'."
    (interactive
     (list (and current-prefix-arg
                (read-string "Instruction for Claude: " nil
                             'org-ql-projects-claude-send-history))))
    (org-ql-projects--send-items (org-ql-projects--selected-items) instruction)
    (deactivate-mark))

  (defun org-ql-projects--group-items (root &optional marked)
    "The items of project ROOT's group in this view, as (MARKER . ROOT).
With MARKED non-nil, only the bulk-marked ones."
    (let (items)
      (save-excursion
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((marker (org-get-at-bol 'org-hd-marker)))
            (when (and (equal (org-get-at-bol 'org-ql-projects-item-root) root)
                       (or (not marked) (org-agenda-bulk-marked-p)))
              (push (cons marker root) items)))
          (forward-line 1)))
      (nreverse items)))

  (defun org-ql-projects--do-group (root marked)
    "Have a Claude session do the items of project ROOT's group.
All of them, or with MARKED non-nil the bulk-marked ones."
    (org-ql-projects--send-items
     (or (org-ql-projects--group-items root marked)
         (user-error (if marked "No marked item in this project"
                       "No item in this project")))))

  (defun org-ql-projects--button (label help action)
    "A button LABEL, calling ACTION with no argument, HELP as tooltip."
    (propertize (buttonize label (lambda (_) (funcall action)) nil help)
                'face 'button))

  (defun org-ql-projects-next-button (&optional n)
    "Move to the Nth next button, wrapping around the view.
In a view with no button, such as another super-agenda view sharing
`org-super-agenda-header-map', do `org-agenda-goto', which TAB is
there."
    (interactive "p")
    (if (save-excursion (goto-char (point-min)) (next-button (point) t))
        (forward-button (or n 1) t)
      (call-interactively #'org-agenda-goto)))

  (defun org-ql-projects-previous-button (&optional n)
    "Move to the Nth previous button, wrapping around the view."
    (interactive "p")
    (org-ql-projects-next-button (- (or n 1))))

  (defun org-ql-projects--header-buttons (fn name)
    "Add Claude buttons to the header FN makes of group NAME.
Around `org-super-agenda--make-agenda-header', which gives the whole
header the properties of NAME's first character, so the buttons
cannot be part of NAME: they are appended, with their own keymap,
and aligned on the right of the window.  A project header gets
[claude] (see `org-ql-projects--claude').  The buttons acting
on a project's items are below them, see
`org-ql-projects--add-footers'."
    (let* ((header (funcall fn name))
           (root (and (stringp name) (get-text-property 0 'org-ql-projects-root name)))
           (buttons
            (and root
                 (org-ql-projects--button
                  "[claude]" (format "Claude session in %s" root)
                  (lambda () (org-ql-projects--claude root))))))
      (if (not buttons)
          header
        (concat header
                (propertize " " 'display
                            `(space :align-to (- right ,(1+ (string-width buttons)))))
                buttons))))

  (defun org-ql-projects--footer (root)
    "Line of buttons acting on the items of project ROOT's group.
See `org-ql-projects--do-group'.  The whole line carries ROOT as
`org-ql-projects-footer', see `org-ql-projects--mark-to-footer'."
    (propertize
     (concat "  "
             (org-ql-projects--button
              "[do marked]" "Have a Claude session do this project's marked items"
              (lambda () (org-ql-projects--do-group root t)))
             " "
             (org-ql-projects--button
              "[do all]" "Have a Claude session do all this project's items"
              (lambda () (org-ql-projects--do-group root nil))))
     'org-ql-projects-footer root))

  (defun org-ql-projects--mark-to-footer (fn &optional arg)
    "Stop at the group's footer after marking its last item.
Around `org-agenda-bulk-mark', which moves on to the next item, in
the next group after a group's last one: point goes instead to the
group's [do marked] button, to act on the items just marked.  Only
for a single item marked, ARG nil or 1 and no active region."
    (let ((root (and (memq arg '(nil 1))
                     (not (use-region-p))
                     (org-get-at-bol 'org-ql-projects-item-root))))
      (funcall fn arg)
      (when (and root
                 (not (equal (org-get-at-bol 'org-ql-projects-item-root) root)))
        (when-let* ((footer (save-excursion
                              (when-let* ((match (text-property-search-backward
                                                  'org-ql-projects-footer root t)))
                                (prop-match-beginning match)))))
          (goto-char footer)
          (when-let* ((button (next-button (line-beginning-position) t)))
            (goto-char button))))))

  (advice-add 'org-agenda-bulk-mark :around #'org-ql-projects--mark-to-footer)

  (defun org-ql-projects--add-footers (fn &rest args)
    "Add a footer of buttons after the items of each project group.
Around `org-super-agenda--group-items', which returns the view as a
flat list: each group's header, then its items.  A project header
carries its root, see `org-ql-projects--group-spec'; a group with only
a placeholder gets no footer.  The footer comes after the items, where
selecting them ends.  It has no `org-hd-marker', so agenda commands
pass it by, as they do headers."
    (let (out root has-items)
      (cl-flet ((flush ()
                  (when (and root has-items)
                    (push (org-ql-projects--footer root) out))))
        (dolist (line (apply fn args))
          (if (and (stringp line)
                   (text-property-not-all 0 (length line) 'org-super-agenda-header nil line))
              (progn
                (flush)
                (setq root (let ((pos (text-property-not-all
                                       0 (length line) 'org-ql-projects-root nil line)))
                             (and pos (get-text-property pos 'org-ql-projects-root line)))
                      has-items nil))
            (when (and (stringp line)
                       (not (get-text-property 0 'org-ql-projects-placeholder line)))
              (setq has-items t)))
          (push line out))
        (flush))
      (nreverse out)))

  (advice-add 'org-super-agenda--group-items :around #'org-ql-projects--add-footers)

  (advice-add 'org-super-agenda--make-agenda-header :around #'org-ql-projects--header-buttons)

  (defvar auto-insert)

  (defun org-ql-projects (&optional research)
    "Show the todos of every source in `org-ql-projects-sources'.
Groups run Inbox, then the fixed groups in the order given, then the
projects, most recently active first.  Files tagged `noagenda' (via
#+FILETAGS:) are skipped.

With RESEARCH (interactively, a prefix argument), only show todos
tagged `research' or from projects with :research.  The other
projects drop out."
    (interactive "P")
    (let* ((inbox (seq-filter #'file-exists-p
                              (mapcar (lambda (entry) (expand-file-name (cadr entry)))
                                      (seq-filter (lambda (entry) (eq (car entry) 'inbox))
                                                  org-ql-projects-sources))))
           (fixed (org-ql-projects--projects '(fixed)))
           (projects (org-ql-projects--projects '(project projects)))
           (research-files (mapcan (lambda (project)
                                     (and (plist-get project :research)
                                          (copy-sequence (plist-get project :files))))
                                   projects))
           ;; org-ql visits every file, and an empty todo.org would
           ;; otherwise prompt for an auto-insert template.
           (auto-insert nil))
      (org-ql-search (delete-dups (append inbox
                                          (mapcan (lambda (project)
                                                    (copy-sequence (plist-get project :files)))
                                                  (append fixed projects))))
        (if research
            `(and (todo) (not (tags "noagenda"))
                  (or (tags "research")
                      ,@(when research-files
                          `((path ,@(mapcar #'regexp-quote research-files))))))
          '(and (todo) (not (tags "noagenda"))))
        :title (and research "Research projects")
        :super-groups (append (list (org-ql-projects--inbox-group-spec inbox))
                              (mapcar #'org-ql-projects--group-spec fixed)
                              (org-ql-projects--groups projects)))))

  ;; `org-ql-views' lives in org-ql-view, which loading org-ql alone
  ;; does not pull in.  It also pulls in org-super-agenda.
  (require 'org-ql-view)

  ;; `org-super-agenda-header-map' is a text-property keymap, so these
  ;; only take effect with point on a group header.  Headers with no
  ;; project attached ("Inbox", the `:auto-category' groups of
  ;; `org-roam-todo-list') just signal a `user-error'.
  (define-key org-super-agenda-header-map (kbd "RET") #'org-ql-projects-dired)
  (define-key org-super-agenda-header-map [mouse-2] #'org-ql-projects-dired-mouse)
  (define-key org-super-agenda-header-map (kbd "C-o") #'org-ql-projects-display)
  ;; And on the bare part of a header line, past the header string.
  (define-key org-ql-view-map [mouse-2] #'org-ql-projects-dired-mouse)
  ;; Like C-o in Dired or a compilation buffer: show, don't select.
  (define-key org-ql-view-map (kbd "C-o") #'org-ql-projects-display)
  ;; Claude, for an item; on a header, it has buttons instead (see
  ;; `org-ql-projects--header-buttons').
  (define-key org-ql-view-map (kbd "C-c C-j") #'org-ql-projects-claude)
  ;; From project to project; n and p still go line by line.  In the
  ;; header map too, a copy of the agenda map, which is what applies
  ;; with point on a header.
  (dolist (map (list org-ql-view-map org-super-agenda-header-map))
    (define-key map (kbd "C-n") #'org-ql-projects-next-header)
    (define-key map (kbd "C-p") #'org-ql-projects-previous-header))
  ;; From button to button, from point on; on a button, TAB already
  ;; does it (`button-map').  Instead of `org-agenda-goto' on items.
  ;; <tab> too: the agenda binds it, which in a graphical frame would
  ;; win over TAB.
  (dolist (map (list org-ql-view-map org-super-agenda-header-map))
    (define-key map (kbd "TAB") #'org-ql-projects-next-button)
    (define-key map (kbd "<tab>") #'org-ql-projects-next-button)
    (define-key map (kbd "<backtab>") #'org-ql-projects-previous-button))
  ;; Marked items, or the region's, with C-u an instruction of one's own.
  (define-key org-ql-view-map (kbd "C-c RET") #'org-ql-projects-claude-send)

  ;; A function view is `call-interactively'd by `org-ql-view', so
  ;; register the command itself rather than duplicating its file list
  ;; into a :buffers-files plist.
  (setf (alist-get "Projects: All todos" org-ql-views nil nil #'string=)
        #'org-ql-projects))

(provide 'init-org-ql)
