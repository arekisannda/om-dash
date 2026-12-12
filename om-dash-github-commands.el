;;; om-dash-github-commands.el --- om-dash: github backend of forge commands -*- lexical-binding: t -*-

;; Copyright (C) 2024 Victor Gaydov and contributors

;;; License:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Github backend of forge commands (see om-dash-forge-commands.el):
;; implements every `om-dash-forge--ACTION' generic function for items
;; on rows of `om-dash-github' tables: set fields (state, title,
;; status, labels, assignees, reviewers, milestone, parent), create
;; from a new row, edit body, remove from project or delete; create,
;; edit and delete milestones.

;;; Code:

(require 'om-dash-core)
(require 'om-dash-table)
(require 'om-dash-forge)
(require 'om-dash-forge-commands)
(require 'om-dash-edit)
(require 'om-dash-github)
(require 'cl-lib)
(require 'json)
(require 'let-alist)
(require 'org)
(require 'seq)
(require 's)

(om-dash--forge-register-backend "om-dash-github" 'github)

;;; Helpers

(defun om-dash--gh-call (&rest args)
  "Run gh with ARGS (no shell), return stdout or signal `user-error'.
Stderr is kept separately (so that stdout can be parsed), and is
included in the error message if gh fails."
  (om-dash--log (s-join " " (cons "gh" (seq-map #'om-dash--shell-quote args))))
  (let ((stderr-file (make-temp-file "om-dash-stderr-")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process "gh" nil (list t stderr-file) nil args)))
            (unless (eq status 0)
              (user-error "Om-dash: gh failed: %s"
                          (s-trim (concat (with-temp-buffer
                                            (insert-file-contents stderr-file)
                                            (buffer-string))
                                          " "
                                          (buffer-string)))))
            (buffer-string)))
      (delete-file stderr-file))))

(defun om-dash--github-project-item (url number owner status-field)
  "Find project item for URL in v2 project NUMBER owned by OWNER.
Returns alist with keys `item-id', `project-id', `field-id', and
`options' (list of (NAME . OPTION-ID)) for single-select STATUS-FIELD.
If STATUS-FIELD is nil, the field is not looked up, and `field-id' and
`options' are nil."
  (let* ((project-fields
          (s-concat
           "project { id number title "
           "owner { ... on User { login } ... on Organization { login } } "
           (if status-field
               (format (s-concat "field(name: \"%s\") { ... on ProjectV2SingleSelectField "
                                 "{ id options { id name } } } ")
                       (om-dash--gh-quote-arg status-field))
             "")
           "}"))
         ;; draft issues have no url of their own; om-dash puts item node id
         ;; into url fragment, e.g. “...?pane=issue&itemId=1#om-dash-item=PVTI_x“
         (item-id (when (string-match "#om-dash-item=\\([^&#]+\\)" url)
                    (match-string 1 url)))
         (json (json-parse-string
                (if item-id
                    (om-dash--gh-call
                     "api" "graphql"
                     "-f" (s-concat "query="
                                    (format (s-concat "query($id: ID!) { node(id: $id) { "
                                                      "... on ProjectV2Item { id %s } } }")
                                            project-fields))
                     "-f" (s-concat "id=" item-id))
                  (om-dash--gh-call
                   "api" "graphql"
                   "-f" (s-concat "query="
                                  (let ((item-fields
                                         (format "projectItems(first: 50) { nodes { id %s } }"
                                                 project-fields)))
                                    (format (s-concat "query($url: URI!) { resource(url: $url) { "
                                                      "... on Issue { %s } "
                                                      "... on PullRequest { %s } } }")
                                            item-fields item-fields)))
                   "-f" (s-concat "url=" url)))
                :object-type 'alist :array-type 'list :null-object nil))
         (nodes (if item-id
                    (delq nil (list (let-alist json .data.node)))
                  (let-alist json .data.resource.projectItems.nodes)))
         (item (or (seq-find
                    (lambda (node)
                      (let-alist node
                        (and (equal .project.number number)
                             (or (not owner)
                                 (string= owner "@me")
                                 (equal .project.owner.login owner)))))
                    nodes)
                   (user-error "Om-dash: %s is not in project %s" url number)))
         (field (when status-field
                  (or (let-alist item .project.field)
                      (user-error "Om-dash: project has no single-select field %S"
                                  status-field)))))
    (list (cons 'item-id (alist-get 'id item))
          (cons 'project-id (let-alist item .project.id))
          (cons 'field-id (alist-get 'id field))
          (cons 'options (seq-map (lambda (opt)
                                    (cons (alist-get 'name opt)
                                          (alist-get 'id opt)))
                                  (alist-get 'options field))))))

(defcustom om-dash-github-confirm-changes t
  "If non-nil, ask for confirmation before creating or changing items."
  :package-version '(om-dash . "0.7")
  :group 'om-dash
  :type 'boolean)

(defun om-dash--github-confirm (action url)
  "Ask confirmation for ACTION on URL, if enabled."
  (or (not om-dash-github-confirm-changes)
      (y-or-n-p (format "%s %s? " action url))
      (user-error "Om-dash: cancelled")))

(defun om-dash--github-url (context)
  "Return link of the item in forge CONTEXT, or signal error."
  (or (plist-get context :url)
      (user-error "Om-dash: no link on this line")))

(defun om-dash--github-row-target (url)
  "Return plist describing the item with URL (link on a table row).
Keys: `:kind' (`issue', `pr' or `draft'), `:url', `:repo' (nil for
drafts), and `:item-id' (project item node id, drafts only)."
  (cond
   ((string-match "#om-dash-item=\\([^&#]+\\)" url)
    (list :kind 'draft :url url :item-id (match-string 1 url)))
   ((string-match "github\\.com/\\([^/]+/[^/]+\\)/\\(pull\\|issues\\)/[0-9]+" url)
    (list :kind (if (equal (match-string 2 url) "pull") 'pr 'issue)
          :url url
          :repo (match-string 1 url)))
   (t
    (user-error "Om-dash: not a github issue, pull request or draft: %s" url))))

(defun om-dash--github-row-context (context)
  "Return block params and row values for creating an item from current row.
CONTEXT is forge context of the row."
  (when (plist-get context :url)
    (user-error "Om-dash: row already refers to an item; add a new row"))
  (list (plist-get context :params)
        (om-dash--table-row-values)))

(defun om-dash--github-gh-kind (target)
  "Return gh subcommand (“issue“ or “pr“) for TARGET."
  (pcase (plist-get target :kind)
    (`issue "issue")
    (`pr "pr")
    (_ (user-error "Om-dash: not supported for draft issues"))))

(defun om-dash--github-draft-info (item-id)
  "Return alist with `id', `title', `body', `assignees' of draft ITEM-ID."
  (let* ((json (json-parse-string
                (om-dash--gh-call
                 "api" "graphql"
                 "-f" (s-concat "query=query($id: ID!) { node(id: $id) { "
                                "... on ProjectV2Item { content { "
                                "... on DraftIssue { id title body "
                                "assignees(first: 20) { nodes { login } } } } } } }")
                 "-f" (s-concat "id=" item-id))
                :object-type 'alist :array-type 'list :null-object nil))
         (draft (or (let-alist json .data.node.content)
                    (user-error "Om-dash: can't find draft issue of item %s" item-id))))
    (list (cons 'id (alist-get 'id draft))
          (cons 'title (alist-get 'title draft))
          (cons 'body (or (alist-get 'body draft) ""))
          (cons 'assignees (seq-map (lambda (user) (alist-get 'login user))
                                    (let-alist draft .assignees.nodes))))))

(defun om-dash--github-set-draft-body (draft-id body)
  "Set BODY of draft issue DRAFT-ID (node id of DraftIssue)."
  (om-dash--gh-call
   "api" "graphql"
   "-f" (s-concat "query=mutation($id: ID!, $body: String!) { "
                  "updateProjectV2DraftIssue(input: {draftIssueId: $id, body: $body}) "
                  "{ draftIssue { id } } }")
   "-f" (s-concat "id=" draft-id)
   "-f" (s-concat "body=" body)))

(defun om-dash--github-viewer-login ()
  "Return login of the current github user."
  (s-trim (om-dash--gh-call "api" "user" "--jq" ".login")))

(defun om-dash--github-block-project (params)
  "Return (OWNER . NUMBER) of v2 project from block PARAMS, or nil."
  (let ((number (plist-get params :project))
        (owner (or (plist-get params :owner)
                   (when-let* ((repo (plist-get params :repo)))
                     (car (s-split "/" repo))))))
    (when (and number owner
               (not (eq (plist-get params :project-type) 'classic)))
      (cons owner number))))

(defun om-dash--github-status-field (params)
  "Return name of project status field for block PARAMS."
  (or (plist-get params :project-status-field)
      om-dash-github-project-status-field))

(defun om-dash--github-set-item-status (url number owner status-field status)
  "Set STATUS-FIELD of project item for URL in project NUMBER to STATUS.
URL may be an item reference like “#om-dash-item=PVTI_...“."
  (let* ((item (om-dash--github-project-item url number owner status-field))
         (option-id (or (cdr (assoc status (alist-get 'options item)))
                        (user-error "Om-dash: unknown %s option %S"
                                    status-field status))))
    (om-dash--gh-call "project" "item-edit"
                      "--id" (alist-get 'item-id item)
                      "--project-id" (alist-get 'project-id item)
                      "--field-id" (alist-get 'field-id item)
                      "--single-select-option-id" option-id)))

(defun om-dash--github-choose-repo (params values)
  "Choose repository for a new issue.
Uses “repo“ column of the row VALUES, then `:repo' block parameter,
otherwise asks with completion over repositories found in the table."
  (or (om-dash--row-field values "repo")
      (plist-get params :repo)
      (let ((repo (completing-read "Repository (owner/name): "
                                   (om-dash--table-column-values "repo"))))
        (unless (string-match-p "\\`[^/ ]+/[^/ ]+\\'" repo)
          (user-error "Om-dash: bad repository %S" repo))
        repo)))

(defun om-dash--github-user-ids (logins)
  "Return node ids of github users with LOGINS (“@me“ is the current user)."
  (when logins
    (let* ((indexes (number-sequence 0 (1- (length logins))))
           (query (format "query { %s }"
                          (mapconcat
                           (lambda (index)
                             (let ((login (nth index logins)))
                               (if (equal login "@me")
                                   (format "u%d: viewer { id }" index)
                                 (format "u%d: user(login: %s) { id }"
                                         index (om-dash--jq-str login)))))
                           indexes " ")))
           (data (alist-get 'data
                            (json-parse-string
                             (om-dash--gh-call "api" "graphql"
                                               "-f" (s-concat "query=" query))
                             :object-type 'alist :null-object nil))))
      (seq-map (lambda (index)
                 (or (alist-get 'id (alist-get (intern (format "u%d" index)) data))
                     (user-error "Om-dash: unknown github user %S"
                                 (nth index logins))))
               indexes))))

(defun om-dash--github-set-draft-assignees (draft-id logins)
  "Set assignees of draft issue DRAFT-ID (node id of DraftIssue) to LOGINS.
`gh project item-create' and `gh project item-edit' can't set assignees
of drafts, so this uses `updateProjectV2DraftIssue' GraphQL mutation."
  (let ((ids (om-dash--github-user-ids logins)))
    (om-dash--gh-call
     "api" "graphql"
     "-f" (s-concat
           "query="
           (format (s-concat "mutation { updateProjectV2DraftIssue(input: "
                             "{draftIssueId: %s, assigneeIds: [%s]}) "
                             "{ draftIssue { id } } }")
                   (om-dash--jq-str draft-id)
                   (mapconcat #'om-dash--jq-str ids ", "))))))

(defun om-dash--github-issue-ref (ref repo)
  "Return issue REF in the form gh accepts: number or URL.
REF is “#N“, “N“, “owner/repo#N“ or URL; issues of REPO become a
number, issues of other repositories a URL."
  (let ((ref (s-trim ref)))
    (cond
     ((string-match "\\`#?\\([0-9]+\\)\\'" ref)
      (match-string 1 ref))
     ((or (string-match "\\`\\([^/# ]+/[^/# ]+\\)#\\([0-9]+\\)\\'" ref)
          (string-match "\\`https://github\\.com/\\([^/]+/[^/]+\\)/issues/\\([0-9]+\\)\\'" ref))
      (if (equal (match-string 1 ref) repo)
          (match-string 2 ref)
        (format "https://github.com/%s/issues/%s" (match-string 1 ref) (match-string 2 ref))))
     (t
      (user-error "Om-dash: bad issue reference %S (use #N, owner/repo#N or URL)" ref)))))

(defun om-dash--github-issue-display (ref repo)
  "Return issue REF as shown in tables: “#N“ for REPO, else “owner/repo#N“.
See `om-dash--github-issue-ref' for REF forms."
  (let ((gh-ref (om-dash--github-issue-ref ref repo)))
    (if (string-match "github\\.com/\\([^/]+/[^/]+\\)/issues/\\([0-9]+\\)" gh-ref)
        (format "%s#%s" (match-string 1 gh-ref) (match-string 2 gh-ref))
      (format "#%s" gh-ref))))

(defun om-dash--github-issue-refs-arg (cell repo)
  "Return comma-separated gh issue refs for table CELL like “#9,#11“, or nil.
REPO is the repository of the row."
  (when-let* ((refs (om-dash--split-list cell ", ")))
    (s-join "," (seq-map (lambda (ref) (om-dash--github-issue-ref ref repo)) refs))))

(defun om-dash--github-create-issue-from-row (context no-confirm)
  "Create github issue from the table row at point.
CONTEXT is forge context of the row.  If NO-CONFIRM is non-nil, don't
ask for confirmation.  See `om-dash-forge--create-item'."
  (pcase-let* ((`(,params ,values) (om-dash--github-row-context context))
               (title (or (om-dash--row-field values "title")
                          (user-error "Om-dash: row has no title")))
               (repo (om-dash--github-choose-repo params values))
               (labels (om-dash--split-list (om-dash--row-field values "tags") ":,"))
               (assignees (om-dash--split-list
                           (om-dash--row-field values "assignee") ", "))
               (milestone (om-dash--row-field values "milestone"))
               (parent (om-dash--row-field values "parent"))
               (blocked-by (om-dash--github-issue-refs-arg
                            (om-dash--row-field values "blocked-by") repo))
               (blocking (om-dash--github-issue-refs-arg
                          (om-dash--row-field values "blocking") repo))
               (status (om-dash--row-field values "status"))
               (project (om-dash--github-block-project params)))
    (unless no-confirm
      (om-dash--github-confirm (format "Create issue %S in" title) repo))
    (save-excursion
      (let* ((output (apply #'om-dash--gh-call
                            "issue" "create" "-R" repo
                            "--title" title "--body" ""
                            (append
                             (mapcan (lambda (label) (list "--label" label))
                                     labels)
                             (mapcan (lambda (user) (list "--assignee" user))
                                     assignees)
                             (when milestone (list "--milestone" milestone))
                             ;; gh takes a number (same repository) or URL
                             (when parent (list "--parent" (s-chop-prefix "#" parent)))
                             (when blocked-by (list "--blocked-by" blocked-by))
                             (when blocking (list "--blocking" blocking)))))
             (url (or (seq-find (lambda (line)
                                  (string-match-p "\\`https://" line))
                                (reverse (s-lines (s-trim output))))
                      (user-error "Om-dash: can't find issue url in gh output: %s"
                                  output))))
        (when project
          (let ((item-id (s-trim (om-dash--gh-call
                                  "project" "item-add"
                                  (format "%s" (cdr project))
                                  "--owner" (car project)
                                  "--url" url
                                  "--format" "json" "--jq" ".id"))))
            (when status
              (om-dash--github-set-item-status
               (concat "#om-dash-item=" item-id)
               (cdr project) (car project)
               (om-dash--github-status-field params) status))))
        ;; github needs some time until new item appears in listings,
        ;; so instead of refreshing the block (which would drop the
        ;; row), fill the row in place; next refresh loads full data
        (beginning-of-line)
        (om-dash--table-update-row
         (list (cons "state" "OPEN")
               (cons "no." (org-link-make-string
                            url (if (string-match "/issues/\\([0-9]+\\)" url)
                                    (format "#%s" (match-string 1 url))
                                  "#")))
               (cons "title" (org-link-make-string url title))
               (cons "repo" repo)))
        (message "Om-dash: created %s (refresh block later to load it from github)"
                 url)))))

(defun om-dash--github-create-draft-from-row (context no-confirm)
  "Create draft issue in v2 project from the table row at point.
CONTEXT is forge context of the row.  If NO-CONFIRM is non-nil, don't
ask for confirmation.  See `om-dash-forge--create-draft'."
  (pcase-let* ((`(,params ,values) (om-dash--github-row-context context))
               (title (or (om-dash--row-field values "title")
                          (user-error "Om-dash: row has no title")))
               (assignees (om-dash--split-list
                           (om-dash--row-field values "assignee") ", "))
               (status (om-dash--row-field values "status"))
               (project (or (om-dash--github-block-project params)
                            (user-error "Om-dash: draft issues need a v2 project (:project)"))))
    (unless no-confirm
      (om-dash--github-confirm
       (format "Create draft %S in" title)
       (format "project %s/%s" (car project) (cdr project))))
    (save-excursion
      (let ((item-id (s-trim (om-dash--gh-call
                              "project" "item-create"
                              (format "%s" (cdr project))
                              "--owner" (car project)
                              "--title" title
                              "--body" ""
                              "--format" "json" "--jq" ".id"))))
        (when status
          (om-dash--github-set-item-status
           (concat "#om-dash-item=" item-id)
           (cdr project) (car project)
           (om-dash--github-status-field params) status))
        ;; fill the row in place (see `om-dash--github-create-issue-from-row');
        ;; link has the same form as links generated for drafts
        (let* ((json (json-parse-string
                      (om-dash--gh-call
                       "api" "graphql"
                       "-f" (s-concat "query=query($id: ID!) { node(id: $id) { "
                                      "... on ProjectV2Item { databaseId "
                                      "project { url } "
                                      "content { ... on DraftIssue { id } } } } }")
                       "-f" (s-concat "id=" item-id))
                      :object-type 'alist :null-object nil))
               (url (format "%s?pane=issue&itemId=%s#om-dash-item=%s"
                            (let-alist json .data.node.project.url)
                            (let-alist json .data.node.databaseId)
                            item-id)))
          (when assignees
            (om-dash--github-set-draft-assignees
             (or (let-alist json .data.node.content.id)
                 (user-error "Om-dash: can't find draft issue of item %s" item-id))
             assignees))
          (beginning-of-line)
          (om-dash--table-update-row
           (list (cons "state" "DRAFT")
                 (cons "title" (org-link-make-string url title)))))
        (message "Om-dash: created draft %S (refresh block later to load it from github)"
                 title)))))

(defun om-dash--github-delete-row (marker)
  "Delete table row at MARKER (the block is not refreshed)."
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (goto-char marker)
      (beginning-of-line)
      (when (org-at-table-p)
        (delete-region (point) (min (point-max) (1+ (line-end-position))))))))

;;; Forge commands: github methods

(cl-defmethod om-dash-forge--set-field ((_backend (eql github)) context column)
  "Set field of the issue, pull request or draft in CONTEXT shown in COLUMN.

Columns that can be changed:

  state      Open or closed, see `om-dash--github-set-state'.
  title      Title, see `om-dash--github-set-title'.
  status     V2 project status, see `om-dash--github-set-status'.
  tags       Labels, see `om-dash--github-set-labels'.
  assignee   Assignees, see `om-dash--github-set-assignees'.
  reviewer   Requested reviewers of pull requests, see
             `om-dash--github-set-reviewers'.
  milestone  Milestone, see `om-dash--github-set-milestone'.
  parent     Parent issue, see `om-dash--github-set-parent'.
  blocked-by Open issues blocking this one, see
             `om-dash--github-set-blocked-by'.

Other columns can't be changed (an error): “blocking“ (set
“blocked-by“ of the blocked issue instead), “no.“, “author“,
“sub-issues“ (computed from sub-issues), timestamps, “repo“ (moving
an issue to another repository changes its number), and “project“
\(adding and removing items isn't a field change; see
`om-dash-forge-delete-item')."
  (pcase column
    ("state" (om-dash--github-set-state context))
    ("title" (om-dash--github-set-title context))
    ("status" (om-dash--github-set-status context))
    ("tags" (om-dash--github-set-labels context))
    ("assignee" (om-dash--github-set-assignees context))
    ("reviewer" (om-dash--github-set-reviewers context))
    ("milestone" (om-dash--github-set-milestone context))
    ("parent" (om-dash--github-set-parent context))
    ("blocked-by" (om-dash--github-set-blocked-by context))
    ("blocking" (user-error "Om-dash: column \"blocking\" can't be changed; set \"blocked-by\" of the blocked issue instead"))
    (_ (user-error "Om-dash: column %S can't be changed" column))))

(defun om-dash--github-set-blocked-by (context)
  "Edit open issues blocking the issue in CONTEXT (“blocked by“).

The issues are read in the minibuffer, starting with the current open
ones (queried from github), with completion over issue numbers in the
table; separate them with commas.  Use “#N“ for issues of the same
repository, “owner/repo#N“ or URL for others.  Relations are added and
removed accordingly; closed blocking issues are left as they are.
Then “blocked-by“ cell of the row is updated, if the table has it (the
block is not refreshed).  Pull requests and draft issues have no
dependencies."
  (let ((target (om-dash--github-row-target (om-dash--github-url context))))
    (if (not (eq (plist-get target :kind) 'issue))
        (om-dash--forge-unsupported 'github "dependencies of pull requests and draft issues"
                                    "only issues can be blocked")
      (let* ((url (plist-get target :url))
             (repo (plist-get target :repo))
             (current (seq-map
                       (lambda (ref) (om-dash--github-issue-display ref repo))
                       (seq-remove #'s-blank-p
                                   (s-lines (s-trim
                                             (om-dash--gh-call
                                              "issue" "view" url "--json" "blockedBy"
                                              "--jq" (s-concat
                                                      ".blockedBy.nodes[] "
                                                      "| select(.state == \"OPEN\") "
                                                      "| \"\\(.repository.nameWithOwner)#\\(.number)\"")))))))
             (desired (seq-map (lambda (ref) (om-dash--github-issue-display ref repo))
                               (om-dash--forge-read-list
                                "Blocked by: "
                                ;; an issue can't block itself
                                (remove (when (string-match "/issues/\\([0-9]+\\)" url)
                                          (format "#%s" (match-string 1 url)))
                                        (om-dash--table-column-values "no."))
                                current)))
             (args (om-dash--forge-diff-args
                    (seq-map (lambda (ref) (om-dash--github-issue-ref ref repo)) current)
                    (seq-map (lambda (ref) (om-dash--github-issue-ref ref repo)) desired)
                    "--add-blocked-by" "--remove-blocked-by")))
        (if (not args)
            (message "Om-dash: blocked-by unchanged")
          (apply #'om-dash--gh-call "issue" "edit" url args)
          (om-dash--forge-update-row-cells
           (plist-get context :marker)
           (list (cons "blocked-by" (s-join "," desired))))
          (message "Om-dash: %s is blocked by: %s" url
                   (if desired (s-join ", " desired) "none")))))))

(defun om-dash--github-set-status (context)
  "Set v2 project status of the issue, pull request or draft in CONTEXT.

The project is taken from `:project' and `:owner' (or owner part of
`:repo') parameters of the enclosing block, given inline or in
“OM_DASH_GITHUB“ / “OM_DASH“ properties of enclosing headings; if
there is no `:project', you are prompted for the number.  Classic
projects are not supported.

The field to change is `:project-status-field' block parameter, or
`om-dash-github-project-status-field' (default “Status“).  It must be
a single-select field.  The new option is read with completion from
the field's options.

After the change, the enclosing block is regenerated.

Requires “project“ token scope:

  gh auth refresh -s project"
  (let ((url (om-dash--github-url context))
        (params (plist-get context :params)))
    (if (eq (plist-get params :project-type) 'classic)
        (om-dash--forge-unsupported 'github "setting status in classic projects")
      (let* ((number (or (plist-get params :project)
                         (read-number "Project number: ")))
             (owner (or (plist-get params :owner)
                        (when-let* ((repo (plist-get params :repo)))
                          (car (s-split "/" repo)))))
             (status-field (om-dash--github-status-field params))
             (item (om-dash--github-project-item url number owner status-field))
             (options (alist-get 'options item))
             (status (completing-read (format "%s: " status-field)
                                      (seq-map #'car options) nil t))
             (option-id (or (cdr (assoc status options))
                            (user-error "Om-dash: unknown %s option %S"
                                        status-field status))))
        (om-dash--gh-call "project" "item-edit"
                          "--id" (alist-get 'item-id item)
                          "--project-id" (alist-get 'project-id item)
                          "--field-id" (alist-get 'field-id item)
                          "--single-select-option-id" option-id)
        (message "Om-dash: %s set to %s" status-field status)
        ;; note: `org-dblock-update' finds the block by searching for
        ;;       "#+BEGIN:", so it works from inside the table, even when
        ;;       the block contains org headings
        (save-excursion
          (org-dblock-update))))))

(defun om-dash--github-set-state (context)
  "Close or reopen the issue or pull request in CONTEXT.

The new state is read with completion:

  OPEN                 Reopen.
  CLOSED               Close (pull requests).
  CLOSED: completed    Close issue as completed.
  CLOSED: not planned  Close issue as not planned.
  CLOSED: duplicate    Close issue as duplicate (of an issue that is
                       asked for).

The current state is queried from github.  Merged pull requests can't
be changed, and draft issues have no state.  The change is confirmed
if `om-dash-github-confirm-changes' is non-nil.  Then “state“ cell of
the row is updated (the block is not refreshed)."
  (let ((target (om-dash--github-row-target (om-dash--github-url context))))
    (if (eq (plist-get target :kind) 'draft)
        (om-dash--forge-unsupported 'github "state of draft issues"
                                    "convert to issue first with `om-dash-forge-convert-draft'")
      (let* ((kind (om-dash--github-gh-kind target))
             (url (plist-get target :url))
             (current (s-trim (om-dash--gh-call kind "view" url
                                                "--json" "state" "--jq" ".state")))
             (_ (when (equal current "MERGED")
                  (user-error "Om-dash: %s is merged, its state can't be changed" url)))
             (choice (completing-read
                      (format "State (now %s): " current)
                      (if (string= kind "issue")
                          '("OPEN" "CLOSED: completed" "CLOSED: not planned"
                            "CLOSED: duplicate")
                        '("OPEN" "CLOSED"))
                      nil t))
             (state (if (string= choice "OPEN") "OPEN" "CLOSED"))
             (reason (when (string-prefix-p "CLOSED: " choice)
                       (string-remove-prefix "CLOSED: " choice))))
        (if (equal state current)
            (message "Om-dash: state unchanged")
          (let ((duplicate-of (when (equal reason "duplicate")
                                (read-string "Duplicate of (number or URL): "))))
            (om-dash--github-confirm (if (equal state "OPEN") "Reopen" "Close") url)
            (apply #'om-dash--gh-call kind (if (equal state "OPEN") "reopen" "close") url
                   (cond ((s-present-p duplicate-of)
                          (list "--duplicate-of" duplicate-of))
                         (reason
                          (list "--reason" reason))))
            (om-dash--forge-update-row-cells
             (plist-get context :marker) (list (cons "state" state)))
            (message "Om-dash: %s is %s" url state)))))))

(defun om-dash--github-update-title-cell (marker url old-title new-title)
  "Replace OLD-TITLE with NEW-TITLE in “title“ cell of the row at MARKER.
The link to URL and sub-issue prefix of the cell (see
`om-dash-github-sub-issue-prefix') are kept."
  (with-current-buffer (marker-buffer marker)
    (save-excursion
      (goto-char marker)
      (let* ((index (seq-position (om-dash--table-header) "title"))
             (raw (when index
                    (nth index (om-dash--table-raw-cells
                                (buffer-substring-no-properties
                                 (line-beginning-position) (line-end-position))))))
             (linked (and raw (string-match org-link-bracket-re raw)))
             (text (if linked (or (match-string 2 raw) "") (or raw "")))
             (prefix (if (string-suffix-p old-title text)
                         (string-remove-suffix old-title text)
                       ""))
             (new-text (concat prefix new-title)))
        (when index
          (om-dash--forge-update-row-cells
           ;; not `org-link-make-string', which trims the description
           ;; (and so the indentation of sub-issue titles)
           marker (list (cons "title" (if linked
                                          (format "[[%s][%s]]" url new-text)
                                        new-text)))))))))

(defun om-dash--github-set-title (context)
  "Edit title of the issue, pull request or draft in CONTEXT.
The current title is queried from github and edited in the minibuffer.
Then “title“ cell of the row is updated (the block is not refreshed)."
  (let* ((target (om-dash--github-row-target (om-dash--github-url context)))
         (url (plist-get target :url)))
    (if (eq (plist-get target :kind) 'draft)
        (let* ((draft (om-dash--github-draft-info (plist-get target :item-id)))
               (current (alist-get 'title draft))
               (title (read-string "Title: " current)))
          (if (equal title current)
              (message "Om-dash: title unchanged")
            (om-dash--gh-call
             "api" "graphql"
             "-f" (s-concat "query=mutation($id: ID!, $title: String!) { "
                            "updateProjectV2DraftIssue(input: {draftIssueId: $id, title: $title}) "
                            "{ draftIssue { id } } }")
             "-f" (s-concat "id=" (alist-get 'id draft))
             "-f" (s-concat "title=" title))
            (om-dash--github-update-title-cell (plist-get context :marker) url current title)
            (message "Om-dash: title of draft set to %S" title)))
      (let* ((kind (om-dash--github-gh-kind target))
             (current (s-chop-suffix "\n" (om-dash--gh-call kind "view" url
                                                             "--json" "title" "--jq" ".title")))
             (title (read-string "Title: " current)))
        (if (equal title current)
            (message "Om-dash: title unchanged")
          (om-dash--gh-call kind "edit" url "--title" title)
          (om-dash--github-update-title-cell (plist-get context :marker) url current title)
          (message "Om-dash: title of %s set to %S" url title))))))

(defun om-dash--github-read-due-date (&optional initial)
  "Read milestone due date (“YYYY-MM-DD“), starting with INITIAL.
Returns the date, or empty string for none."
  (let ((due (s-trim (read-string "Due date (YYYY-MM-DD, empty for none): " initial))))
    (unless (or (s-blank-p due)
                (string-match-p "\\`[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\'" due))
      (user-error "Om-dash: bad due date %S (use YYYY-MM-DD)" due))
    due))

(defun om-dash--github-create-milestone (repo title)
  "Create milestone TITLE in REPO and return its url.
Asks for optional due date (“YYYY-MM-DD“) and description.  gh has no
milestone command, so this uses the REST API."
  (let* ((due (om-dash--github-read-due-date))
         (description (s-trim (read-string "Description (empty for none): "))))
    (s-trim (apply #'om-dash--gh-call
                   "api" (format "repos/%s/milestones" repo)
                   "-f" (s-concat "title=" title)
                   (append
                    (unless (s-blank-p due)
                      (list "-f" (format "due_on=%sT00:00:00Z" due)))
                    (unless (s-blank-p description)
                      (list "-f" (s-concat "description=" description)))
                    (list "--jq" ".html_url"))))))

(defun om-dash--github-milestone-repo (context repo)
  "Return repository for a milestone command in forge CONTEXT.
Uses REPO if non-nil (e.g. “-r“ in `om-dash-milestone'), then “repo“
cell of the row at point (if point is on an item row), then `:repo'
block parameter, otherwise asks with completion over repositories
found in the table."
  (let* ((params (plist-get context :params))
         ;; row cells only on an item row (not header, cookies, ruler)
         (values (ignore-errors (om-dash--table-row-values)))
         (repo (or (and (s-present-p repo) (s-trim repo))
                   (om-dash--row-field values "repo")
                   (plist-get params :repo)
                   (completing-read
                    "Repository (owner/name): "
                    (when (org-at-table-p)
                      (om-dash--table-column-values "repo"))))))
    (unless (string-match-p "\\`[^/ ]+/[^/ ]+\\'" repo)
      (user-error "Om-dash: bad repository %S" repo))
    repo))

(defun om-dash--github-milestones (repo)
  "Return open and closed milestones of REPO as list of alists.
Keys are fields of the REST API, e.g. `number', `title', `state'
\(“open“ or “closed“), `due_on' and `description' (nil if unset)."
  (apply #'append
         (json-parse-string
          (om-dash--gh-call "api" "--paginate" "--slurp"
                            (format "repos/%s/milestones?state=all&per_page=100" repo))
          :object-type 'alist :array-type 'list :null-object nil)))

(defun om-dash--github-choose-milestone (repo prompt)
  "Choose a milestone of REPO with PROMPT and return its alist.
Completion is over open and closed milestones, see
`om-dash--github-milestones'.  The default is “milestone“ cell of the
row at point, if it names a milestone of REPO."
  (let* ((milestones (or (om-dash--github-milestones repo)
                         (user-error "Om-dash: no milestones in %s" repo)))
         (titles (seq-map (lambda (milestone) (alist-get 'title milestone)) milestones))
         (cell (om-dash--row-field (ignore-errors (om-dash--table-row-values))
                                   "milestone"))
         (default (when (member cell titles) cell))
         (title (completing-read (format-prompt "%s (%s)" default prompt repo)
                                 titles nil t nil nil default)))
    (or (seq-find (lambda (milestone) (equal (alist-get 'title milestone) title))
                  milestones)
        (user-error "Om-dash: no milestone chosen"))))

(defun om-dash--github-set-milestone (context)
  "Set milestone of the issue or pull request in CONTEXT.
The milestone is read with completion over open milestones of the
repository; empty input removes the milestone.  A name that doesn't
exist can be created (always asked, see `om-dash--github-create-milestone')
and then set.  Then “milestone“ cell of the row is updated (the block
is not refreshed).  Draft issues have no milestones."
  (let ((target (om-dash--github-row-target (om-dash--github-url context))))
    (if (eq (plist-get target :kind) 'draft)
        (om-dash--forge-unsupported 'github "milestones of draft issues")
      (let* ((kind (om-dash--github-gh-kind target))
             (url (plist-get target :url))
             (current (s-trim (om-dash--gh-call kind "view" url "--json" "milestone"
                                                "--jq" ".milestone.title // \"\"")))
             (available (seq-remove #'s-blank-p
                                    (s-lines (om-dash--gh-call
                                              "api" "--paginate"
                                              (format "repos/%s/milestones"
                                                      (plist-get target :repo))
                                              "--jq" ".[].title"))))
             (milestone (s-trim (completing-read
                                 (format "Milestone (now %s, empty to remove): "
                                         (if (s-present-p current) current "none"))
                                 available))))
        (cond
         ((equal milestone current)
          (message "Om-dash: milestone unchanged"))
         (t
          ;; unknown name: create it first (always asked, so that a typo
          ;; doesn't create a milestone)
          (when (and (s-present-p milestone) (not (member milestone available)))
            (unless (y-or-n-p (format "Milestone %S doesn't exist in %s; create it? "
                                      milestone (plist-get target :repo)))
              (user-error "Om-dash: cancelled"))
            (om-dash--github-create-milestone (plist-get target :repo) milestone))
          (if (s-blank-p milestone)
              (om-dash--gh-call kind "edit" url "--remove-milestone")
            (om-dash--gh-call kind "edit" url "--milestone" milestone))
          (om-dash--forge-update-row-cells
           (plist-get context :marker) (list (cons "milestone" milestone)))
          (message "Om-dash: milestone of %s: %s" url
                   (if (s-present-p milestone) milestone "none"))))))))

(defun om-dash--github-set-reviewers (context)
  "Edit requested reviewers of the pull request in CONTEXT.

Reviewers are read in the minibuffer, starting with the currently
requested ones, with completion over assignable users of the
repository; separate them with commas.  Review requests are added and
removed accordingly.  Then “reviewer“ cell of the row is updated (the
block is not refreshed).  Issues and draft issues have no reviewers."
  (let ((target (om-dash--github-row-target (om-dash--github-url context))))
    (if (not (eq (plist-get target :kind) 'pr))
        (om-dash--forge-unsupported 'github "reviewers of issues"
                                    "only pull requests have reviewers")
      (let* ((url (plist-get target :url))
             (current (seq-remove #'s-blank-p
                                  (s-lines (s-trim
                                            (om-dash--gh-call "pr" "view" url
                                                              "--json" "reviewRequests"
                                                              "--jq" ".reviewRequests[].login")))))
             (available (seq-remove #'s-blank-p
                                    (s-lines (om-dash--gh-call
                                              "api" "--paginate"
                                              (format "repos/%s/assignees"
                                                      (plist-get target :repo))
                                              "--jq" ".[].login"))))
             (desired (seq-uniq
                       (seq-map (lambda (login) (s-chop-prefix "@" login))
                                (om-dash--forge-read-list "Reviewers: " available current))))
             (args (om-dash--forge-diff-args current desired
                                              "--add-reviewer" "--remove-reviewer")))
        (if (not args)
            (message "Om-dash: reviewers unchanged")
          (apply #'om-dash--gh-call "pr" "edit" url args)
          (om-dash--forge-update-row-cells
           (plist-get context :marker)
           (list (cons "reviewer"
                       (s-join "," (seq-map (lambda (login) (format "@%s" login))
                                            desired)))))
          (message "Om-dash: reviewers of %s: %s" url
                   (if desired (s-join ", " desired) "none")))))))

(defun om-dash--github-set-parent (context)
  "Set parent issue of the issue in CONTEXT.
The parent is read in the minibuffer as issue number (same repository)
or URL, starting with the current one (queried from github); empty
input removes the parent.  Then “parent“ cell of the row is updated,
if the table has it (the block is not refreshed, so nesting of titles
changes only after refresh).  Pull requests and draft issues have no
parents."
  (let ((target (om-dash--github-row-target (om-dash--github-url context))))
    (if (not (eq (plist-get target :kind) 'issue))
        (om-dash--forge-unsupported 'github "parents of pull requests and draft issues"
                                    "only issues have parents")
      (let* ((url (plist-get target :url))
             (current-url (s-trim (om-dash--gh-call "issue" "view" url
                                                    "--json" "parent"
                                                    "--jq" ".parent.url // \"\"")))
             ;; same repository: “#N“, otherwise URL
             (current (if (string-match (format "\\`https://github\\.com/%s/issues/\\([0-9]+\\)\\'"
                                                (regexp-quote (plist-get target :repo)))
                                        current-url)
                          (format "#%s" (match-string 1 current-url))
                        current-url))
             (parent (s-trim (read-string "Parent issue (number or URL, empty to remove): "
                                          current))))
        (if (equal parent current)
            (message "Om-dash: parent unchanged")
          (if (s-blank-p parent)
              (om-dash--gh-call "issue" "edit" url "--remove-parent")
            (om-dash--gh-call "issue" "edit" url "--parent" (s-chop-prefix "#" parent)))
          (let* ((parent-url (cond ((s-blank-p parent) nil)
                                   ((string-match-p "\\`https://" parent) parent)
                                   (t (format "https://github.com/%s/issues/%s"
                                              (plist-get target :repo)
                                              (s-chop-prefix "#" parent)))))
                 (parent-number (when (and parent-url
                                           (string-match "/issues/\\([0-9]+\\)" parent-url))
                                  (format "#%s" (match-string 1 parent-url)))))
            (om-dash--forge-update-row-cells
             (plist-get context :marker)
             (list (cons "parent" (if parent-url
                                      (org-link-make-string parent-url parent-number)
                                    ""))))
            (message "Om-dash: parent of %s: %s" url (or parent-number "none"))))))))

(cl-defmethod om-dash-forge--create-item ((_backend (eql github)) context no-confirm)
  "Create github issue from the new row in CONTEXT.
If NO-CONFIRM is non-nil, don't ask for confirmation (see `om-dash-github-confirm-changes').
For a draft issue, see `om-dash-forge--create-draft'.

Cells are matched by table header:

  title      Issue title.
             Required.
  repo       Repository “owner/name“.
  assignee   Assignees, e.g. “@alice,@bob“.
  tags       Labels, e.g. “:bug:ui:“ or “bug,ui“.
  milestone  Milestone title.
  parent     Parent issue, e.g. “#12“ (same repository) or URL.
  blocked-by Issues blocking the new one, e.g. “#9,owner/repo#11“.
  blocking   Issues blocked by the new one, e.g. “#14“.
  status     Project status (only if block has a v2 project).

Other cells are ignored.  If there is no “repo“ cell, `:repo' block
parameter is used, or you're asked to choose a repository (with
completion over repositories found in the table).

If the block has a v2 project (`:project' with `:owner' or `:repo'),
the new issue is added to the project, and its status is set from the
“status“ cell.

The issue is created with empty body; use `om-dash-forge-edit-body'
to write it.

Github needs some time until a new issue appears in listings, so the
block is not refreshed; instead, the row is filled in with state,
number and title linking to the new issue.  Refresh the block later
to load full data from github."
  (om-dash--github-create-issue-from-row context no-confirm))

(cl-defmethod om-dash-forge--create-draft ((_backend (eql github)) context no-confirm)
  "Create draft issue in v2 project from the new row in CONTEXT.
If NO-CONFIRM is non-nil, don't ask for confirmation (see `om-dash-github-confirm-changes').
For a github issue, see `om-dash-forge--create-item'.

The block must have a v2 project (`:project' with `:owner' or
`:repo').  Cells are matched by table header:

  title      Draft title.
             Required.
  assignee   Assignees, e.g. “@me,@alice“.
  status     Project status.

Other cells are ignored (drafts have no repository or labels).

The draft is created with empty body; use `om-dash-forge-edit-body'
to write it.

The block is not refreshed (github needs some time until a new item
appears in listings); instead, the row is filled in with state and
title linking to the new draft.  Refresh the block later."
  (om-dash--github-create-draft-from-row context no-confirm))

(cl-defmethod om-dash-forge--set-parent ((_backend (eql github)) context)
  "Set parent issue of the issue in CONTEXT.
Works whether or not the table has “parent“ column; see
`om-dash--github-set-parent'."
  (om-dash--github-set-parent context))

(cl-defmethod om-dash-forge--create-milestone ((_backend (eql github)) context
                                              no-confirm repo)
  "Create a milestone in a github repository.

The repository is REPO if non-nil, else taken from “repo“ cell of the
row at point (if point is on an item row), then `:repo' block
parameter, otherwise you're asked to choose one (with completion over
repositories found in the table).  You're asked for the title
\(required), due date (“YYYY-MM-DD“, empty for none) and description
\(empty for none).  The creation is confirmed if
`om-dash-github-confirm-changes' is non-nil and NO-CONFIRM is nil.

gh has no milestone command, so this uses the REST API
\(“gh api repos/OWNER/REPO/milestones“).  The table is not changed:
milestones appear in it once items use them."
  (let* ((repo (om-dash--github-milestone-repo context repo))
         (title (s-trim (read-string (format "Milestone title (%s): " repo))))
         (_ (when (s-blank-p title)
              (user-error "Om-dash: milestone needs a title"))))
    (unless no-confirm
      (om-dash--github-confirm (format "Create milestone %S in" title) repo))
    (message "Om-dash: created milestone %S in %s: %s"
             title repo (om-dash--github-create-milestone repo title))))

(cl-defmethod om-dash-forge--edit-milestone ((_backend (eql github)) context
                                            no-confirm repo)
  "Edit a milestone in a github repository.

The repository is REPO, else chosen as by
`om-dash-forge--create-milestone'.  The milestone is chosen with
completion over open and closed milestones; the default is “milestone“ cell of the row at point.  Then you're
asked for the title, due date (“YYYY-MM-DD“, empty removes it),
description (empty removes it) and state (“open“ or “closed“), each
starting with the current value.  Only changed values are sent; the
change is confirmed if `om-dash-github-confirm-changes' is non-nil and
NO-CONFIRM is nil.

Uses the REST API (“gh api -X PATCH repos/OWNER/REPO/milestones/N“).
The table is not changed: after a rename, refresh the block to see the
new title in “milestone“ cells."
  (let ((repo (om-dash--github-milestone-repo context repo)))
    (let-alist (om-dash--github-choose-milestone repo "Edit milestone")
      (let* ((old-due (if .due_on (substring .due_on 0 10) ""))
             (old-description (s-trim (or .description "")))
             (title (s-trim (read-string "Title: " .title)))
             (_ (when (s-blank-p title)
                  (user-error "Om-dash: milestone needs a title")))
             (due (om-dash--github-read-due-date old-due))
             (description (s-trim (read-string "Description (empty for none): "
                                               old-description)))
             (state (completing-read (format-prompt "State" .state)
                                     '("open" "closed") nil t nil nil .state))
             (fields (append
                      (unless (equal title .title)
                        (list "-f" (s-concat "title=" title)))
                      (unless (equal due old-due)
                        (if (s-blank-p due)
                            ;; -F sends JSON null, which removes the due date
                            (list "-F" "due_on=null")
                          (list "-f" (format "due_on=%sT00:00:00Z" due))))
                      (unless (equal description old-description)
                        (list "-f" (s-concat "description=" description)))
                      (unless (equal state .state)
                        (list "-f" (s-concat "state=" state))))))
        (if (null fields)
            (message "Om-dash: milestone %S unchanged" .title)
          (unless no-confirm
            (om-dash--github-confirm (format "Edit milestone %S in" .title) repo))
          (apply #'om-dash--gh-call
                 "api" "-X" "PATCH" (format "repos/%s/milestones/%s" repo .number)
                 (append fields (list "--jq" ".html_url")))
          (message "Om-dash: updated milestone %S in %s" title repo))))))

(cl-defmethod om-dash-forge--delete-milestone ((_backend (eql github)) context
                                              repo)
  "Delete a milestone in a github repository permanently.

The repository is REPO, else chosen as by
`om-dash-forge--create-milestone', and the milestone as by
`om-dash-forge--edit-milestone'.  Deletion is always confirmed
\(“yes“), regardless of `om-dash-github-confirm-changes'; items of the
milestone stay, without a milestone.

Uses the REST API (“gh api -X DELETE repos/OWNER/REPO/milestones/N“).
The table is not changed: refresh the block to clear “milestone“
cells."
  (let ((repo (om-dash--github-milestone-repo context repo)))
    (let-alist (om-dash--github-choose-milestone repo "Delete milestone")
      (unless (yes-or-no-p (format "Permanently delete milestone %S from %s? "
                                   .title repo))
        (user-error "Om-dash: cancelled"))
      (om-dash--gh-call "api" "-X" "DELETE"
                        (format "repos/%s/milestones/%s" repo .number))
      (message "Om-dash: deleted milestone %S from %s" .title repo))))

(cl-defmethod om-dash-forge--convert-draft ((_backend (eql github)) context)
  "Convert the draft issue in CONTEXT to a github issue.

The repository is taken from “repo“ cell of the row, then `:repo' block
parameter, otherwise you're asked to choose one (with completion over
repositories found in the table).  The conversion is confirmed if
`om-dash-github-confirm-changes' is non-nil.

The project item stays the same, so status, title, body and assignees
are kept.  Then the row is updated in place: state, number, title link
and repository (the block is not refreshed)."
  (let ((target (om-dash--github-row-target (om-dash--github-url context))))
    (unless (eq (plist-get target :kind) 'draft)
      (user-error "Om-dash: %s is not a draft issue" (plist-get target :url)))
    (let* ((params (plist-get context :params))
           (values (om-dash--table-row-values))
           (title (s-trim (or (om-dash--row-field values "title") "")))
           (repo (om-dash--github-choose-repo params values))
           (_ (om-dash--github-confirm (format "Convert draft %S to issue in" title) repo))
           (repo-id (s-trim (om-dash--gh-call "api" (format "repos/%s" repo)
                                              "--jq" ".node_id")))
           (json (json-parse-string
                  (om-dash--gh-call
                   "api" "graphql"
                   "-f" (s-concat "query=mutation($item: ID!, $repo: ID!) { "
                                  "convertProjectV2DraftIssueItemToIssue("
                                  "input: {itemId: $item, repositoryId: $repo}) { "
                                  "item { content { ... on Issue { number url title } } } } }")
                   "-f" (s-concat "item=" (plist-get target :item-id))
                   "-f" (s-concat "repo=" repo-id))
                  :object-type 'alist :null-object nil))
           (issue (or (let-alist json .data.convertProjectV2DraftIssueItemToIssue.item.content)
                      (user-error "Om-dash: can't find converted issue in gh output")))
           (marker (plist-get context :marker)))
      (let-alist issue
        (om-dash--forge-update-row-cells
         marker (list (cons "state" "OPEN")
                      (cons "no." (org-link-make-string .url (format "#%s" .number)))
                      (cons "repo" repo)))
        (om-dash--github-update-title-cell marker .url .title .title)
        (message "Om-dash: converted draft to %s" .url)))))

(cl-defmethod om-dash-forge--edit-body ((_backend (eql github)) context)
  "Edit body of the issue, pull request or draft in CONTEXT.

The current body is loaded into a buffer: \\<om-dash-edit-mode-map>\\[om-dash-edit-submit] saves it to github,
\\[om-dash-edit-cancel] cancels."
  (let* ((target (om-dash--github-row-target (om-dash--github-url context)))
         (url (plist-get target :url)))
    (if (eq (plist-get target :kind) 'draft)
        (let* ((draft (om-dash--github-draft-info (plist-get target :item-id))))
          (om-dash--edit-text
           url (alist-get 'title draft)
           (format "Body of draft %S" (alist-get 'title draft))
           (alist-get 'body draft)
           (lambda (body)
             (om-dash--github-set-draft-body (alist-get 'id draft) body)
             (message "Om-dash: updated body of draft %S" (alist-get 'title draft)))))
      (let* ((kind (om-dash--github-gh-kind target))
             (item (json-parse-string
                    (om-dash--gh-call kind "view" url "--json" "title,body")
                    :object-type 'alist :null-object nil)))
        (om-dash--edit-text
         url (format "%s %s" (plist-get target :repo) (alist-get 'title item))
         (format "Body of %s" url)
         (or (alist-get 'body item) "")
         (lambda (body)
           (let ((file (make-temp-file "om-dash-body-")))
             (unwind-protect
                 (progn
                   (with-temp-file file
                     (insert body))
                   (om-dash--gh-call kind "edit" url "--body-file" file))
               (delete-file file)))
           (message "Om-dash: updated body of %s" url)))))))

(defun om-dash--github-set-labels (context)
  "Edit labels of the issue or pull request in CONTEXT.

Labels are read in the minibuffer, starting with the current ones,
with completion over labels of the repository; separate them with
commas.  Labels are added and removed accordingly, and “tags“ cell
of the row is updated (the block is not refreshed).  Draft issues
have no labels."
  (let ((target (om-dash--github-row-target (om-dash--github-url context))))
    (if (eq (plist-get target :kind) 'draft)
        (om-dash--forge-unsupported 'github "editing labels of draft issues")
      (let* ((kind (om-dash--github-gh-kind target))
             (url (plist-get target :url))
             (marker (plist-get context :marker))
             (current (s-lines (s-trim (om-dash--gh-call kind "view" url "--json" "labels"
                                                         "--jq" ".labels[].name"))))
             (current (seq-remove #'s-blank-p current))
             (available (seq-remove #'s-blank-p
                                    (s-lines (om-dash--gh-call "label" "list"
                                                               "-R" (plist-get target :repo)
                                                               "--limit" "500"
                                                               "--json" "name"
                                                               "--jq" ".[].name"))))
             (desired (om-dash--forge-read-list "Labels: " available current))
             (args (om-dash--forge-diff-args current desired
                                              "--add-label" "--remove-label")))
        (if (not args)
            (message "Om-dash: labels unchanged")
          (apply #'om-dash--gh-call kind "edit" url args)
          (om-dash--forge-update-row-cells
           marker (list (cons "tags" (om-dash--format-tags desired))))
          (message "Om-dash: labels of %s: %s" url
                   (if desired (s-join ", " desired) "none")))))))

(defun om-dash--github-set-assignees (context)
  "Edit assignees of the issue, pull request or draft in CONTEXT.

Assignees are read in the minibuffer, starting with the current ones,
with completion over assignable users of the repository (and “@me“);
separate them with commas.  For issues and pull requests, assignees
are added and removed accordingly; for drafts, the whole list is set.
Then “assignee“ cell of the row is updated (the block is not refreshed)."
  (let* ((target (om-dash--github-row-target (om-dash--github-url context)))
         (url (plist-get target :url))
         (marker (plist-get context :marker))
         (me (om-dash--github-viewer-login))
         (resolve (lambda (logins)
                    (seq-uniq (seq-map (lambda (login)
                                         (if (equal login "@me") me
                                           (s-chop-prefix "@" login)))
                                       logins))))
         desired)
    (if (eq (plist-get target :kind) 'draft)
        (let* ((draft (om-dash--github-draft-info (plist-get target :item-id)))
               (current (alist-get 'assignees draft)))
          (setq desired (funcall resolve
                                 (om-dash--forge-read-list
                                  "Assignees: " (cons "@me" current) current)))
          (if (equal (sort (copy-sequence desired) #'string<)
                     (sort (copy-sequence current) #'string<))
              (setq desired 'unchanged)
            (om-dash--github-set-draft-assignees (alist-get 'id draft) desired)))
      (let* ((kind (om-dash--github-gh-kind target))
             (current (seq-remove #'s-blank-p
                                  (s-lines (s-trim
                                            (om-dash--gh-call kind "view" url
                                                              "--json" "assignees"
                                                              "--jq" ".assignees[].login")))))
             (available (seq-remove #'s-blank-p
                                    (s-lines (om-dash--gh-call
                                              "api" "--paginate"
                                              (format "repos/%s/assignees"
                                                      (plist-get target :repo))
                                              "--jq" ".[].login")))))
        (setq desired (funcall resolve
                               (om-dash--forge-read-list
                                "Assignees: " (cons "@me" available) current)))
        (if-let* ((args (om-dash--forge-diff-args current desired
                                                  "--add-assignee" "--remove-assignee")))
            (apply #'om-dash--gh-call kind "edit" url args)
          (setq desired 'unchanged))))
    (if (eq desired 'unchanged)
        (message "Om-dash: assignees unchanged")
      (om-dash--forge-update-row-cells
       marker (list (cons "assignee"
                          (s-join "," (seq-map (lambda (login) (format "@%s" login))
                                               desired)))))
      (message "Om-dash: assignees of %s: %s" url
               (if desired (s-join ", " desired) "none")))))

(cl-defmethod om-dash-forge--delete-item ((_backend (eql github)) context permanent)
  "Remove the item in CONTEXT from the project, or delete it.

Without PERMANENT, the issue, pull request or draft is removed from the
block's v2 project (`:project' with `:owner' or `:repo').  The issue
or pull request itself is kept.  A draft issue exists only in the
project, so removing it deletes it permanently; this is always
confirmed by typing “yes“.

With PERMANENT, the issue is deleted permanently (“gh issue delete“).  This
needs admin permission on the repository.  It is always confirmed by
typing the issue number, even if `om-dash-github-confirm-changes' is
nil.  Pull requests can't be deleted.  For drafts, PERMANENT makes no
difference.

Github needs some time until listings reflect the change, so the block
is not refreshed.  In project mode (no `:repo'), the row is deleted
from the table.  In repo mode, the item is still listed, so the row
is kept; refresh the block later to update it.

Requires “project“ token scope for removing from project:

  gh auth refresh -s project"
  (let* ((target (om-dash--github-row-target (om-dash--github-url context)))
         (kind (plist-get target :kind))
         (url (plist-get target :url))
         (marker (plist-get context :marker)))
    (cond
     ;; permanent deletion of issue
     ((and permanent (eq kind 'issue))
      (let ((number (when (string-match "/issues/\\([0-9]+\\)" url)
                      (match-string 1 url))))
        (unless (equal (s-trim (read-string
                                (format "Permanently delete %s?  Type issue number to confirm: "
                                        url)))
                       number)
          (user-error "Om-dash: cancelled"))
        (om-dash--gh-call "issue" "delete" url "--yes")
        (om-dash--github-delete-row marker)
        (message "Om-dash: deleted %s" url)))
     ((and permanent (eq kind 'pr))
      (om-dash--forge-unsupported 'github "deleting pull requests"
                                  "close it instead"))
     ;; removal from project (permanent deletion for drafts)
     (t
      (let* ((params (plist-get context :params))
             (project (or (om-dash--github-block-project params)
                          (user-error
                           (if (eq kind 'issue)
                               "Om-dash: block has no v2 project (:project); with -p, the issue is deleted permanently"
                             "Om-dash: block has no v2 project (:project)"))))
             (project-mode (not (plist-get params :repo)))
             (item (om-dash--github-project-item url (cdr project) (car project) nil))
             (project-name (format "project %s/%s" (car project) (cdr project))))
        (if (eq kind 'draft)
            (let ((title (alist-get 'title (om-dash--github-draft-info
                                            (plist-get target :item-id)))))
              (unless (yes-or-no-p (format "Permanently delete draft %S from %s? "
                                           title project-name))
                (user-error "Om-dash: cancelled")))
          (om-dash--github-confirm (format "Remove from %s:" project-name) url))
        (om-dash--gh-call "project" "item-delete"
                          (format "%s" (cdr project))
                          "--owner" (car project)
                          "--id" (alist-get 'item-id item))
        (if project-mode
            (progn
              (om-dash--github-delete-row marker)
              (message "Om-dash: %s from %s"
                       (if (eq kind 'draft) "deleted draft" (format "removed %s" url))
                       project-name))
          (message "Om-dash: removed %s from %s (refresh block later to update it)"
                   url project-name)))))))

(provide 'om-dash-github-commands)
;;; om-dash-github-commands.el ends here
