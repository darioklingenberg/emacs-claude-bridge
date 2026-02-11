;;; emacs-claude-bridge.el --- Bridge Emacs with Claude Code via context-rich integrations  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Dario Klingenberg

;; Author: Dario Klingenberg <dario@ellamind.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, convenience, ai
;; URL: https://github.com/darioklingenberg/emacs-claude-bridge

;;; Commentary:

;; emacs-claude-bridge provides three novel integrations between Emacs and
;; Claude Code:
;;
;; 1. Org-Mode Task Delegation (ecb-org-delegate)
;;    Capture org TODO headings, create Linear issues, and delegate to Claude
;;    Code agents.  Auto-sync org state with Linear issue status.
;;
;; 2. Mark Ring Attention Map (ecb-attention-map)
;;    Collect mark ring, global mark ring, and evil jump list positions.
;;    Extract surrounding context and format as a structured attention map
;;    suitable for LLM context.
;;
;; 3. Undo-Tree Narration (ecb-undo-narration)
;;    Traverse buffer-undo-list to produce a human-readable narrative of
;;    recent editing activity, identifying hotspots and iteration patterns.
;;
;; Each sub-feature is self-contained and can be loaded independently.
;; All external dependencies are optional and checked at runtime.

;;; Code:

(defgroup emacs-claude-bridge nil
  "Bridge Emacs with Claude Code via context-rich integrations."
  :group 'tools
  :prefix "ecb-")

;;;###autoload
(defun ecb-load-all ()
  "Load all emacs-claude-bridge sub-features."
  (interactive)
  (require 'ecb-org-delegate)
  (require 'ecb-attention-map)
  (require 'ecb-undo-narration))

(provide 'emacs-claude-bridge)
;;; emacs-claude-bridge.el ends here
