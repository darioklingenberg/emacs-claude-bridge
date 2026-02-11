;;; ecb-org-delegate.el --- Org task delegation to Linear and Claude Code  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dario Klingenberg

;; Author: Dario Klingenberg <dario@ellamind.com>
;; Keywords: tools, convenience, ai, org

;;; Commentary:

;; Delegate org-mode TODO headings to Claude Code via Linear:
;;
;; - `ecb-org-delegate-capture' creates an org heading, a Linear issue,
;;   and sends the task to Claude Code.
;; - `ecb-org-delegate-at-point' delegates an existing org heading.
;; - `ecb-org-delegate-update' syncs Linear issue status back to org.
;; - Optional idle timer auto-syncs org<->Linear states.
;;
;; Soft dependencies: org, claude-code-ide, Linear MCP tools.
;; All are checked at runtime and degrade gracefully if unavailable.

;;; Code:

(require 'cl-lib)

(declare-function org-entry-get "org")
(declare-function org-entry-put "org")
(declare-function org-get-heading "org")
(declare-function org-get-todo-state "org")
(declare-function org-todo "org")
(declare-function org-back-to-heading "org")
(declare-function org-end-of-subtree "org")
(declare-function org-capture "org-capture")
(declare-function claude-code-ide-send-prompt "claude-code-ide")

(defgroup ecb-org-delegate nil
  "Org task delegation to Linear and Claude Code."
  :group 'emacs-claude-bridge
  :prefix "ecb-org-delegate-")

(defcustom ecb-org-delegate-linear-team nil
  "Linear team name or ID for new issues.
When nil, the Linear MCP tool will use its default team."
  :type '(choice (const :tag "Default" nil)
                 (string :tag "Team name or ID"))
  :group 'ecb-org-delegate)

(defcustom ecb-org-delegate-linear-project nil
  "Linear project name or ID for new issues.
When nil, issues are created without a project."
  :type '(choice (const :tag "None" nil)
                 (string :tag "Project name or ID"))
  :group 'ecb-org-delegate)

(defcustom ecb-org-delegate-auto-sync nil
  "When non-nil, enable idle timer to sync org<->Linear states."
  :type 'boolean
  :group 'ecb-org-delegate)

(defcustom ecb-org-delegate-sync-idle-seconds 300
  "Seconds of idle time before auto-syncing org<->Linear states."
  :type 'integer
  :group 'ecb-org-delegate)

(defcustom ecb-org-delegate-state-map
  '(("Todo" . "TODO")
    ("In Progress" . "PROG")
    ("Done" . "DONE")
    ("Canceled" . "KILL")
    ("Cancelled" . "KILL"))
  "Alist mapping Linear issue state names to org TODO keywords."
  :type '(alist :key-type string :value-type string)
  :group 'ecb-org-delegate)

(defcustom ecb-org-delegate-claude-prompt-template
  "Please work on the following task:\n\n%s\n\nThe corresponding Linear issue ID is: %s"
  "Template for the prompt sent to Claude Code.
First %%s is the task description, second is the Linear issue ID."
  :type 'string
  :group 'ecb-org-delegate)

(defvar ecb-org-delegate--sync-timer nil
  "Idle timer for auto-syncing org<->Linear states.")

(defvar ecb-org-delegate--tracked-entries nil
  "List of (org-marker . linear-id) pairs tracked for sync.")

;;; Internal helpers

(defun ecb-org-delegate--linear-available-p ()
  "Return non-nil if Linear MCP tools appear to be available."
  (fboundp 'mcp__plugin_linear_linear__create_issue))

(defun ecb-org-delegate--claude-available-p ()
  "Return non-nil if claude-code-ide send function is available."
  (fboundp 'claude-code-ide-send-prompt))

(defun ecb-org-delegate--org-available-p ()
  "Return non-nil if org-mode is loaded."
  (featurep 'org))

(defun ecb-org-delegate--heading-text ()
  "Return the current org heading text without TODO keyword or tags."
  (when (ecb-org-delegate--org-available-p)
    (org-get-heading t t t t)))

(defun ecb-org-delegate--heading-body ()
  "Return the body text under the current org heading."
  (when (ecb-org-delegate--org-available-p)
    (save-excursion
      (org-back-to-heading t)
      (let ((start (progn (forward-line 1) (point)))
            (end (progn (org-end-of-subtree t t)
                        ;; Back up past trailing whitespace
                        (skip-chars-backward " \t\n")
                        (point))))
        (when (< start end)
          (string-trim (buffer-substring-no-properties start end)))))))

(defun ecb-org-delegate--linear-state-to-org (linear-state)
  "Map LINEAR-STATE name to an org TODO keyword."
  (or (cdr (assoc linear-state ecb-org-delegate-state-map))
      "TODO"))

;;; Linear integration

(defun ecb-org-delegate--create-linear-issue (title description)
  "Create a Linear issue with TITLE and DESCRIPTION.
Returns the issue identifier string (e.g. \"TEAM-123\") or nil on failure."
  (unless (ecb-org-delegate--linear-available-p)
    (message "ecb-org-delegate: Linear MCP tools not available")
    nil)
  (condition-case err
      (let* ((team (or ecb-org-delegate-linear-team
                       (error "ecb-org-delegate-linear-team must be set")))
             (args (list :title title :team team))
             (args (if description
                       (append args (list :description description))
                     args))
             (args (if ecb-org-delegate-linear-project
                       (append args (list :project ecb-org-delegate-linear-project))
                     args))
             (result (apply #'mcp__plugin_linear_linear__create_issue args)))
        ;; The MCP tool returns issue info; extract the identifier
        (when result
          (or (plist-get result :identifier)
              (plist-get result :id)
              (format "%s" result))))
    (error
     (message "ecb-org-delegate: Failed to create Linear issue: %s"
              (error-message-string err))
     nil)))

(defun ecb-org-delegate--get-linear-issue-state (issue-id)
  "Get the state name of Linear issue ISSUE-ID.
Returns a string like \"In Progress\" or nil."
  (unless (ecb-org-delegate--linear-available-p)
    nil)
  (condition-case err
      (let ((result (mcp__plugin_linear_linear__get_issue :id issue-id)))
        (when result
          (or (plist-get result :state)
              (plist-get (plist-get result :state) :name))))
    (error
     (message "ecb-org-delegate: Failed to get issue state for %s: %s"
              issue-id (error-message-string err))
     nil)))

;;; Claude Code integration

(defun ecb-org-delegate--send-to-claude (description linear-id)
  "Send task DESCRIPTION with LINEAR-ID to Claude Code."
  (unless (ecb-org-delegate--claude-available-p)
    (message "ecb-org-delegate: claude-code-ide not available")
    nil)
  (condition-case err
      (let ((prompt (format ecb-org-delegate-claude-prompt-template
                            description (or linear-id "N/A"))))
        (claude-code-ide-send-prompt prompt)
        t)
    (error
     (message "ecb-org-delegate: Failed to send to Claude: %s"
              (error-message-string err))
     nil)))

;;; Public commands

;;;###autoload
(defun ecb-org-delegate-at-point ()
  "Delegate the org heading at point to Linear and Claude Code.
Creates a Linear issue, stores the issue ID as a :LINEAR_ID: property,
and sends the task to Claude Code."
  (interactive)
  (unless (ecb-org-delegate--org-available-p)
    (user-error "Org-mode is not loaded"))
  (org-back-to-heading t)
  (let* ((title (ecb-org-delegate--heading-text))
         (body (ecb-org-delegate--heading-body))
         (description (if body (concat title "\n\n" body) title))
         (existing-id (org-entry-get nil "LINEAR_ID")))
    (when existing-id
      (unless (y-or-n-p (format "Heading already has LINEAR_ID %s. Create new issue? "
                                existing-id))
        (user-error "Aborted")))
    (let ((linear-id (ecb-org-delegate--create-linear-issue title body)))
      (when linear-id
        (org-entry-put nil "LINEAR_ID" linear-id)
        (message "ecb-org-delegate: Created Linear issue %s" linear-id)
        ;; Track for sync
        (push (cons (point-marker) linear-id) ecb-org-delegate--tracked-entries))
      ;; Send to Claude regardless of Linear success
      (ecb-org-delegate--send-to-claude description linear-id))))

;;;###autoload
(defun ecb-org-delegate-capture ()
  "Org capture template function for creating a delegated task.
Creates an org TODO, a Linear issue, and sends to Claude Code.
Use this as an org-capture template function."
  (interactive)
  (unless (ecb-org-delegate--org-available-p)
    (user-error "Org-mode is not loaded"))
  (let* ((title (read-string "Task title: "))
         (description (read-string "Description (optional): " nil nil ""))
         (full-description (if (string-empty-p description) title
                             (concat title "\n\n" description))))
    ;; Create Linear issue
    (let ((linear-id (ecb-org-delegate--create-linear-issue title
                       (unless (string-empty-p description) description))))
      ;; Build the capture template string
      (let ((template (concat "* TODO " title "\n"
                              ":PROPERTIES:\n"
                              (when linear-id
                                (format ":LINEAR_ID: %s\n" linear-id))
                              ":END:\n"
                              (unless (string-empty-p description)
                                (concat description "\n")))))
        ;; Send to Claude
        (ecb-org-delegate--send-to-claude full-description linear-id)
        (when linear-id
          (message "ecb-org-delegate: Created Linear issue %s and sent to Claude"
                   linear-id))
        template))))

;;;###autoload
(defun ecb-org-delegate-update ()
  "Update the org TODO state at point based on its Linear issue status.
Reads the :LINEAR_ID: property and checks the issue state on Linear."
  (interactive)
  (unless (ecb-org-delegate--org-available-p)
    (user-error "Org-mode is not loaded"))
  (org-back-to-heading t)
  (let ((linear-id (org-entry-get nil "LINEAR_ID")))
    (unless linear-id
      (user-error "No :LINEAR_ID: property on this heading"))
    (let ((linear-state (ecb-org-delegate--get-linear-issue-state linear-id)))
      (if linear-state
          (let ((org-state (ecb-org-delegate--linear-state-to-org linear-state)))
            (unless (string= org-state (org-get-todo-state))
              (org-todo org-state)
              (message "ecb-org-delegate: Updated to %s (Linear: %s)"
                       org-state linear-state)))
        (message "ecb-org-delegate: Could not retrieve state for %s" linear-id)))))

;;;###autoload
(defun ecb-org-delegate-sync-all ()
  "Sync all tracked org entries with their Linear issue states."
  (interactive)
  (let ((synced 0)
        (failed 0)
        (remaining nil))
    (dolist (entry ecb-org-delegate--tracked-entries)
      (let ((marker (car entry))
            (linear-id (cdr entry)))
        (if (and (marker-buffer marker)
                 (buffer-live-p (marker-buffer marker)))
            (condition-case _err
                (with-current-buffer (marker-buffer marker)
                  (save-excursion
                    (goto-char marker)
                    (let ((linear-state (ecb-org-delegate--get-linear-issue-state linear-id)))
                      (when linear-state
                        (let ((org-state (ecb-org-delegate--linear-state-to-org linear-state)))
                          (unless (string= org-state (org-get-todo-state))
                            (org-todo org-state)
                            (cl-incf synced)))))
                    (push entry remaining)))
              (error (cl-incf failed)))
          ;; Dead marker, drop it
          (cl-incf failed))))
    (setq ecb-org-delegate--tracked-entries (nreverse remaining))
    (when (called-interactively-p 'interactive)
      (message "ecb-org-delegate: Synced %d entries (%d dropped)" synced failed))))

;;; Auto-sync timer

(defun ecb-org-delegate--start-sync-timer ()
  "Start the idle timer for auto-syncing."
  (when (and ecb-org-delegate-auto-sync
             (not ecb-org-delegate--sync-timer))
    (setq ecb-org-delegate--sync-timer
          (run-with-idle-timer ecb-org-delegate-sync-idle-seconds t
                               #'ecb-org-delegate-sync-all))))

(defun ecb-org-delegate--stop-sync-timer ()
  "Stop the idle sync timer."
  (when ecb-org-delegate--sync-timer
    (cancel-timer ecb-org-delegate--sync-timer)
    (setq ecb-org-delegate--sync-timer nil)))

;;;###autoload
(defun ecb-org-delegate-toggle-auto-sync ()
  "Toggle automatic org<->Linear state synchronization."
  (interactive)
  (setq ecb-org-delegate-auto-sync (not ecb-org-delegate-auto-sync))
  (if ecb-org-delegate-auto-sync
      (progn
        (ecb-org-delegate--start-sync-timer)
        (message "ecb-org-delegate: Auto-sync enabled (every %ds idle)"
                 ecb-org-delegate-sync-idle-seconds))
    (ecb-org-delegate--stop-sync-timer)
    (message "ecb-org-delegate: Auto-sync disabled")))

;; Start timer if configured
(when ecb-org-delegate-auto-sync
  (ecb-org-delegate--start-sync-timer))

(provide 'ecb-org-delegate)
;;; ecb-org-delegate.el ends here
