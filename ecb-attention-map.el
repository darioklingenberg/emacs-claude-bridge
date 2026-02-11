;;; ecb-attention-map.el --- Mark ring attention map for Claude Code context  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dario Klingenberg

;; Author: Dario Klingenberg <dario@ellamind.com>
;; Keywords: tools, convenience, ai

;;; Commentary:

;; Collect mark ring, global mark ring, and evil jump list positions
;; to build an "attention map" -- a structured summary of where the
;; user has been working recently, with surrounding code context.
;;
;; This is useful for giving an LLM insight into what parts of the
;; codebase the user is focused on, without requiring them to manually
;; specify context.
;;
;; - `ecb-attention-map-collect' gathers all mark positions with context.
;; - `ecb-attention-map-as-string' formats as a text block for LLM input.
;; - `ecb-attention-map-send-to-claude' sends the map to Claude Code.
;; - `ecb-attention-map-mcp-resource' registers as an MCP resource.
;;
;; Soft dependencies: evil (for jump list), claude-code-ide.

;;; Code:

(require 'cl-lib)
(require 'ring)
(require 'subr-x)

(declare-function evil-jump-list "evil-jumps" nil)
(declare-function claude-code-ide-send-prompt "claude-code-ide")

(defgroup ecb-attention-map nil
  "Mark ring attention map for Claude Code context."
  :group 'emacs-claude-bridge
  :prefix "ecb-attention-map-")

(defcustom ecb-attention-map-context-lines 5
  "Number of lines of context to extract around each mark position."
  :type 'integer
  :group 'ecb-attention-map)

(defcustom ecb-attention-map-max-marks 30
  "Maximum number of mark positions to include in the attention map."
  :type 'integer
  :group 'ecb-attention-map)

(defcustom ecb-attention-map-dedup-distance 5
  "Minimum line distance between marks to consider them distinct.
Marks closer together than this in the same buffer are deduplicated."
  :type 'integer
  :group 'ecb-attention-map)

(defcustom ecb-attention-map-include-evil-jumps t
  "When non-nil, include evil jump list positions in the attention map."
  :type 'boolean
  :group 'ecb-attention-map)

(defcustom ecb-attention-map-claude-prompt-prefix
  "Here is my recent editing attention map -- the locations in my codebase I have been focused on. Use this as context for understanding what I am working on:\n\n"
  "Prefix text prepended to the attention map when sending to Claude."
  :type 'string
  :group 'ecb-attention-map)

;;; Internal data structure

(cl-defstruct (ecb-attention-mark
               (:constructor ecb-attention-mark-create)
               (:copier nil))
  "A mark position with surrounding context."
  buffer-name
  file-name
  line
  column
  context
  source)  ;; 'mark-ring, 'global-mark-ring, or 'evil-jump-list

;;; Internal helpers

(defun ecb-attention-map--marker-info (marker source)
  "Extract info from MARKER, annotated with SOURCE.
Returns an `ecb-attention-mark' struct or nil if the marker is invalid."
  (when (and marker
             (markerp marker)
             (marker-buffer marker)
             (buffer-live-p (marker-buffer marker)))
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (goto-char marker)
        (let* ((line (line-number-at-pos))
               (col (current-column))
               (ctx-start (save-excursion
                            (forward-line (- ecb-attention-map-context-lines))
                            (line-beginning-position)))
               (ctx-end (save-excursion
                          (forward-line (1+ ecb-attention-map-context-lines))
                          (line-beginning-position)))
               (context (buffer-substring-no-properties ctx-start ctx-end)))
          (ecb-attention-mark-create
           :buffer-name (buffer-name)
           :file-name (or buffer-file-name (buffer-name))
           :line line
           :column col
           :context context
           :source source))))))

(defun ecb-attention-map--collect-mark-ring ()
  "Collect marks from the current buffer's mark ring."
  (let ((results nil))
    (dolist (marker mark-ring)
      (when-let ((info (ecb-attention-map--marker-info marker 'mark-ring)))
        (push info results)))
    (nreverse results)))

(defun ecb-attention-map--collect-global-mark-ring ()
  "Collect marks from the global mark ring."
  (let ((results nil))
    (dolist (marker global-mark-ring)
      (when-let ((info (ecb-attention-map--marker-info marker 'global-mark-ring)))
        (push info results)))
    (nreverse results)))

(defun ecb-attention-map--collect-evil-jumps ()
  "Collect positions from the evil jump list, if available."
  (when (and ecb-attention-map-include-evil-jumps
             (boundp 'evil-jump-list))
    (let ((results nil))
      ;; evil-jump-list is a ring stored as a pair: (ring . index)
      ;; The ring contains markers.
      (when (and (boundp 'evil--jumps-buffer-targets)
                 (hash-table-p evil--jumps-buffer-targets))
        (maphash
         (lambda (_key ring-pair)
           (when (and ring-pair (ring-p (car ring-pair)))
             (let ((ring (car ring-pair)))
               (dotimes (i (ring-length ring))
                 (let ((marker (ring-ref ring i)))
                   (when-let ((info (ecb-attention-map--marker-info marker 'evil-jump-list)))
                     (push info results)))))))
         evil--jumps-buffer-targets))
      (nreverse results))))

(defun ecb-attention-map--dedup (marks)
  "Remove near-duplicate MARKS in the same buffer.
Two marks are considered duplicates if they are in the same buffer and
within `ecb-attention-map-dedup-distance' lines of each other.
Keeps the first occurrence (most recent)."
  (let ((seen nil)
        (result nil))
    (dolist (mark marks)
      (let* ((key (cons (ecb-attention-mark-buffer-name mark)
                        (ecb-attention-mark-line mark)))
             (dominated (cl-some
                         (lambda (existing)
                           (and (string= (car existing) (car key))
                                (< (abs (- (cdr existing) (cdr key)))
                                   ecb-attention-map-dedup-distance)))
                         seen)))
        (unless dominated
          (push key seen)
          (push mark result))))
    (nreverse result)))

;;; Public API

;;;###autoload
(defun ecb-attention-map-collect ()
  "Collect all mark positions with context into a list of `ecb-attention-mark' structs.
Gathers from mark-ring, global-mark-ring, and evil jump list.
Deduplicates nearby positions and limits to `ecb-attention-map-max-marks'."
  (let* ((local-marks (ecb-attention-map--collect-mark-ring))
         (global-marks (ecb-attention-map--collect-global-mark-ring))
         (evil-marks (ecb-attention-map--collect-evil-jumps))
         (all-marks (append local-marks global-marks evil-marks))
         (deduped (ecb-attention-map--dedup all-marks)))
    (seq-take deduped ecb-attention-map-max-marks)))

;;;###autoload
(defun ecb-attention-map-as-string ()
  "Format the attention map as a structured text block suitable for LLM context.
Returns a string."
  (let* ((marks (ecb-attention-map-collect))
         (grouped (make-hash-table :test 'equal))
         (buffer-order nil))
    ;; Group by buffer
    (dolist (mark marks)
      (let ((buf (ecb-attention-mark-buffer-name mark)))
        (unless (gethash buf grouped)
          (push buf buffer-order))
        (push mark (gethash buf grouped))))
    (setq buffer-order (nreverse buffer-order))
    ;; Format
    (if (null buffer-order)
        "(No marks collected -- the attention map is empty.)"
      (let ((sections nil))
        (dolist (buf buffer-order)
          (let* ((buf-marks (nreverse (gethash buf grouped)))
                 (file (ecb-attention-mark-file-name (car buf-marks)))
                 (lines nil))
            (dolist (m buf-marks)
              (push (format "  --- Line %d (col %d) [%s] ---\n%s"
                            (ecb-attention-mark-line m)
                            (ecb-attention-mark-column m)
                            (ecb-attention-mark-source m)
                            (ecb-attention-mark-context m))
                    lines))
            (push (concat (format "== %s ==\n" file)
                          (mapconcat #'identity (nreverse lines) "\n"))
                  sections)))
        (mapconcat #'identity (nreverse sections) "\n\n")))))

;;;###autoload
(defun ecb-attention-map-send-to-claude ()
  "Send the current attention map to Claude Code."
  (interactive)
  (unless (fboundp 'claude-code-ide-send-prompt)
    (user-error "claude-code-ide is not available"))
  (let ((map-text (ecb-attention-map-as-string)))
    (claude-code-ide-send-prompt
     (concat ecb-attention-map-claude-prompt-prefix map-text))
    (message "ecb-attention-map: Sent attention map to Claude Code (%d chars)"
             (length map-text))))

;;;###autoload
(defun ecb-attention-map-show ()
  "Display the attention map in a temporary buffer."
  (interactive)
  (let ((map-text (ecb-attention-map-as-string)))
    (with-current-buffer (get-buffer-create "*ecb-attention-map*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert map-text))
      (goto-char (point-min))
      (special-mode)
      (pop-to-buffer (current-buffer)))))

;;; MCP resource registration

;;;###autoload
(defun ecb-attention-map-mcp-resource ()
  "Register the attention map as an MCP resource, if the API is available.
This allows Claude Code to request the attention map as tool context."
  (interactive)
  ;; Check for claude-code-ide MCP registration API
  (cond
   ((fboundp 'claude-code-ide-register-mcp-resource)
    (claude-code-ide-register-mcp-resource
     :name "emacs_attention_map"
     :description "User's recent editing attention map -- mark ring positions with surrounding code context"
     :handler #'ecb-attention-map-as-string)
    (message "ecb-attention-map: Registered as MCP resource"))
   ((fboundp 'claude-code-ide-emacs-tools-register)
    ;; Alternative registration path
    (claude-code-ide-emacs-tools-register
     "emacs_attention_map"
     "Get the user's recent editing attention map with code context"
     #'ecb-attention-map-as-string)
    (message "ecb-attention-map: Registered via emacs-tools"))
   (t
    (when (called-interactively-p 'interactive)
      (message "ecb-attention-map: No MCP registration API found in claude-code-ide")))))

(provide 'ecb-attention-map)
;;; ecb-attention-map.el ends here
