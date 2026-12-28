;;; lispm-comfyui-workflows.el --- ComfyUI workflow sidebar, opening, saving, and reloading  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-comfyui
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.


;;; Commentary:

;; The workflows sidebar mode, opening/saving workflows on the
;; ComfyUI server or from local files, and reloading node types.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-ask)
(require 'lispm-ui-menu)
(require 'lispm-comfyui-graph)
(require 'lispm-comfyui-client)
(require 'lispm-comfyui-view)

(declare-function lispm-comfyui-mode "lispm-comfyui" ())
(autoload 'lispm-comfyui-mode "lispm-comfyui" nil t)

;;;; Workflows

(defvar-local lispm-comfyui--workflows-main nil
  "The window whose workflows this sidebar lists.")

(defvar-local lispm-comfyui--workflows-names nil
  "The names last read from the server's library.")

(defvar-local lispm-comfyui--workflows-server nil
  "The address the workflows were asked of.")

(defvar-local lispm-comfyui--workflows-status nil
  "What the sidebar says while waiting, or when a request failed.")

(defvar-local lispm-comfyui--workflows-request nil
  "The current request for names, whose identity discards older answers.")

(defvar-local lispm-comfyui--workflows-timer nil
  "The timer ending the wait for the list, or nil.")

(defvar-local lispm-comfyui--workflows-opening nil
  "The current request to open a workflow, or nil.")

(defvar-local lispm-comfyui--workflows-open-timer nil
  "The timer ending the wait for a workflow, or nil.")

(defvar-local lispm-comfyui--workflows-drawn nil
  "The state last drawn in this sidebar.")

(defun lispm-comfyui--workflow-line (entry current-name)
  "Return the propertized sidebar line for workflow ENTRY given CURRENT-NAME."
  (let* ((active-p (equal current-name entry))
         (label (concat (if active-p "  • " "    ")
                        (replace-regexp-in-string "[\n\r\t]+" " "
                                                  (file-name-sans-extension entry)))))
    (concat (propertize label
                        'lispm-comfyui-workflow entry
                        'mouse-face (list 'highlight)
                        'help-echo entry
                        'face (and active-p 'bold))
            (propertize "\n" 'lispm-comfyui-workflow entry))))

(defun lispm-comfyui--workflows-draw ()
  "Draw the library's names, marking the workflow in the main window."
  (let* ((inhibit-read-only t)
         (chosen (get-text-property (point) 'lispm-comfyui-workflow))
         (name (when (window-live-p lispm-comfyui--workflows-main)
                 (buffer-local-value 'lispm-comfyui--name
                                     (window-buffer lispm-comfyui--workflows-main))))
         (state (list lispm-comfyui--workflows-status lispm-comfyui--workflows-names name)))
    (unless (and (> (buffer-size) 0) (equal state lispm-comfyui--workflows-drawn))
      (let ((starts (mapcar (lambda (w)
                              (cons w (line-number-at-pos (window-start w) t)))
                            (get-buffer-window-list (current-buffer) nil t))))
        (setq lispm-comfyui--workflows-drawn state)
        (erase-buffer)
        (insert "\n  " (propertize "Workflows" 'face 'bold) "\n\n")
        (when lispm-comfyui--workflows-status
          (insert "  " (replace-regexp-in-string "[\n\r\t]+" " " lispm-comfyui--workflows-status) "\n"))
        (dolist (entry lispm-comfyui--workflows-names)
          (insert (lispm-comfyui--workflow-line entry name)))
        (unless (or lispm-comfyui--workflows-status lispm-comfyui--workflows-names)
          (insert "  No workflows in the library.\n"))
        (goto-char (point-min))
        (let ((position nil))
          (while (and (not (eobp)) (not position))
            (let ((entry (get-text-property (point) 'lispm-comfyui-workflow)))
              (when (and entry (equal entry (or chosen name))) (setq position (point))))
            (forward-line 1))
          (goto-char (or position (text-property-not-all (point-min) (point-max)
                                                        'lispm-comfyui-workflow nil)
                         (point-min))))
        (pcase-dolist (`(,window . ,line) starts)
          (save-excursion
            (goto-char (point-min))
            (forward-line (max 0 (1- line)))
            (set-window-start window (point) t))
          (set-window-point window (point))))
      (set-buffer-modified-p nil))))

(defun lispm-comfyui--workflows-cancel ()
  "Discard requests and cancel their timers when this sidebar goes."
  (dolist (timer (list lispm-comfyui--workflows-timer lispm-comfyui--workflows-open-timer))
    (when timer (cancel-timer timer)))
  (setq lispm-comfyui--workflows-request nil lispm-comfyui--workflows-timer nil
        lispm-comfyui--workflows-opening nil lispm-comfyui--workflows-open-timer nil))

(defun lispm-comfyui-workflows-refresh ()
  "Read the server's workflow list again, without waiting for it."
  (interactive)
  (lispm-comfyui--workflows-cancel)
  (let ((buffer (current-buffer))
        (server lispm-comfyui-url)
        (request (list t)))
    (unless (equal server lispm-comfyui--workflows-server)
      (setq lispm-comfyui--workflows-names nil))
    (setq lispm-comfyui--workflows-request request
          lispm-comfyui--workflows-server server
          lispm-comfyui--workflows-status
          (unless lispm-comfyui--workflows-names "Reading workflows…"))
    (lispm-comfyui--workflows-draw)
    (cl-labels ((answer (names error)
                 (when (and (buffer-live-p buffer) (equal server lispm-comfyui-url))
                   (with-current-buffer buffer
                     (when (eq request lispm-comfyui--workflows-request)
                       (when lispm-comfyui--workflows-timer
                         (cancel-timer lispm-comfyui--workflows-timer))
                       (setq lispm-comfyui--workflows-request nil
                             lispm-comfyui--workflows-timer nil
                             lispm-comfyui--workflows-names (unless error names)
                             lispm-comfyui--workflows-status
                             (and error (concat "Cannot list workflows: " error)))
                       (lispm-comfyui--workflows-draw))))))
      (setq lispm-comfyui--workflows-timer
            (run-with-timer 30 nil (lambda () (answer nil "The server did not answer."))))
      (lispm-comfyui-list-workflows #'answer))))

(defun lispm-comfyui--refresh-workflows ()
  "Read the library again in every workflows sidebar."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (derived-mode-p 'lispm-comfyui-workflows-mode)
        (lispm-comfyui-workflows-refresh)))))

(defun lispm-comfyui--workflows-ensure (&optional refresh)
  "Show this workflow's sidebar; with REFRESH, read the library again.
Return its window, or nil if the workflow's window is too narrow."
  (when-let* ((main (lispm-comfyui--window)))
    (let ((side (window-parameter main 'lispm-comfyui-workflows)))
      (unless (and (window-live-p side)
                   (eq (buffer-local-value 'major-mode (window-buffer side))
                       'lispm-comfyui-workflows-mode))
        (setq side nil)
        (when (> (window-total-width main) (+ lispm-comfyui-sidebar-width 40))
          (setq side (split-window main (- lispm-comfyui-sidebar-width) 'left))
          (let ((buffer (generate-new-buffer "*ComfyUI Workflows*")))
            (with-current-buffer buffer
              (lispm-comfyui-workflows-mode)
              (setq lispm-comfyui--workflows-main main))
            (set-window-buffer side buffer))
          (set-window-parameter main 'lispm-comfyui-workflows side)
          (set-window-dedicated-p side t)
          (set-window-fringes side 0 0)
          (set-window-scroll-bars side 0 nil 0 nil)
          (window-preserve-size side t t)
          (setq refresh t)))
      (when side
        (with-current-buffer (window-buffer side)
          (if (or refresh (not (equal lispm-comfyui-url lispm-comfyui--workflows-server)))
              (lispm-comfyui-workflows-refresh)
            (lispm-comfyui--workflows-draw))))
      side)))

(defun lispm-comfyui-show-workflows ()
  "Go to the workflows on the left, or back to the workflow shown."
  (interactive)
  (if (derived-mode-p 'lispm-comfyui-workflows-mode)
      (when (window-live-p lispm-comfyui--workflows-main)
        (select-window lispm-comfyui--workflows-main))
    (when-let* ((side (lispm-comfyui--workflows-ensure)))
      (select-window side))))

(defun lispm-comfyui-workflows-next (&optional backward)
  "Choose the next workflow, or the previous one with BACKWARD."
  (interactive)
  (let ((start (point)))
    (while (and (zerop (forward-line (if backward -1 1)))
                (not (get-text-property (point) 'lispm-comfyui-workflow))))
    (unless (get-text-property (point) 'lispm-comfyui-workflow)
      (goto-char start))))

(defun lispm-comfyui-workflows-previous ()
  "Choose the previous workflow."
  (interactive)
  (lispm-comfyui-workflows-next t))

(defun lispm-comfyui-workflows-open (&optional event)
  "Open the workflow at point, or at mouse EVENT, in the main window."
  (interactive (list (and (mouse-event-p last-input-event) last-input-event)))
  (when event (mouse-set-point event))
  (when-let* ((name (get-text-property (point) 'lispm-comfyui-workflow))
              (main lispm-comfyui--workflows-main)
              ((window-live-p main)))
    (let ((sidebar (current-buffer))
          (buffer (window-buffer main))
          (server lispm-comfyui-url)
          (request (list t)))
      (when lispm-comfyui--workflows-open-timer (cancel-timer lispm-comfyui--workflows-open-timer))
      (setq lispm-comfyui--workflows-opening request
            lispm-comfyui--workflows-status nil)
      (lispm-comfyui--workflows-draw)
      (cl-labels ((current ()
                   (and (buffer-live-p sidebar) (window-live-p main)
                        (eq buffer (window-buffer main)) (equal server lispm-comfyui-url)
                        (eq request (buffer-local-value 'lispm-comfyui--workflows-opening sidebar))))
                 (finish (json types error)
                   (when (current)
                     (with-current-buffer sidebar
                       (when lispm-comfyui--workflows-open-timer
                         (cancel-timer lispm-comfyui--workflows-open-timer))
                       (setq lispm-comfyui--workflows-opening nil
                             lispm-comfyui--workflows-open-timer nil
                             lispm-comfyui--workflows-status nil)
                       (condition-case err
                           (if error
                               (setq lispm-comfyui--workflows-status (concat "Cannot open workflow: " error))
                             (with-selected-window main
                               (lispm-comfyui--show (lispm-comfyui-graph-from-json json types) name)))
                         (error (setq lispm-comfyui--workflows-status (error-message-string err))))
                       (lispm-comfyui--workflows-draw)))))
        (setq lispm-comfyui--workflows-open-timer
              (run-with-timer 30 nil (lambda () (finish nil nil "The server did not answer."))))
        (lispm-comfyui-types-of-server
         (lambda (types error)
           (when (current)
             (if error (finish nil nil error)
               (lispm-comfyui-read-workflow
                name (lambda (json failure) (finish json types failure)))))))))))

(defvar lispm-comfyui-workflows-mode-map
  (let ((map (make-sparse-keymap)))
    (dolist (key '("n" "<down>")) (keymap-set map key #'lispm-comfyui-workflows-next))
    (dolist (key '("p" "<up>")) (keymap-set map key #'lispm-comfyui-workflows-previous))
    (keymap-set map "RET" #'lispm-comfyui-workflows-open)
    (keymap-set map "<down-mouse-1>" #'mouse-set-point)
    (keymap-set map "<mouse-1>" #'lispm-comfyui-workflows-open)
    (keymap-set map "N" #'lispm-comfyui-new)
    (keymap-set map "g" #'lispm-comfyui-workflows-refresh)
    (keymap-set map "w" #'lispm-comfyui-show-workflows)
    map)
  "Keys of the server's workflow list.")

(define-derived-mode lispm-comfyui-workflows-mode special-mode "ComfyUI Workflows"
  "The server's workflows: RET opens one; w goes back to the canvas.
\\{lispm-comfyui-workflows-mode-map}"
  (setq-local truncate-lines t
              cursor-type nil
              header-line-format nil)
  ;; A name too long for the sidebar ends in an ellipsis, not a dollar.
  (setq buffer-display-table (make-display-table))
  (set-display-table-slot buffer-display-table 'truncation ?…)
  (add-hook 'kill-buffer-hook #'lispm-comfyui--workflows-cancel nil t))

(defun lispm-comfyui--buffer-name (name)
  "The name of the buffer of the workflow NAME, nil for a new one."
  (if name (format "*ComfyUI: %s*" (file-name-sans-extension name)) "*ComfyUI*"))

(defun lispm-comfyui--show (graph name)
  "Show GRAPH, the workflow NAME, in a buffer; return the buffer."
  (when (and (derived-mode-p 'lispm-comfyui-workflows-mode)
             (window-live-p lispm-comfyui--workflows-main))
    (select-window lispm-comfyui--workflows-main))
  (let ((buffer (if (and (derived-mode-p 'lispm-comfyui-mode)
                         (not lispm-comfyui--modified) (null lispm-comfyui--name)
                         (null (lispm-comfyui-graph-nodes lispm-comfyui--root)))
                    (current-buffer)
                  (or (and name (get-buffer (lispm-comfyui--buffer-name name)))
                      (generate-new-buffer (lispm-comfyui--buffer-name name))))))
    (with-current-buffer buffer
      (when (and (derived-mode-p 'lispm-comfyui-mode)
                 lispm-comfyui--modified (lispm-comfyui-graph-nodes lispm-comfyui--root)
                 (not (lispm-ui-confirm
                       (format "The workflow %s has changes not saved; let them go?"
                               (or lispm-comfyui--name "Untitled"))
                       nil "Let Go")))
        (user-error "Kept as it was"))
      (unless (derived-mode-p 'lispm-comfyui-mode) (lispm-comfyui-mode))
      (lispm-comfyui--set-root graph)
      (setq lispm-comfyui--name name
            lispm-comfyui--modified nil
            lispm-comfyui--undo nil lispm-comfyui--redo nil
            lispm-comfyui--images nil lispm-comfyui--errors nil lispm-comfyui--runs nil
            lispm-comfyui--status nil lispm-comfyui--progress nil
            lispm-comfyui--executing nil lispm-comfyui--preview nil
            lispm-comfyui--selected nil lispm-comfyui--focus 0)
      (rename-buffer (lispm-comfyui--buffer-name name) t))
    (pop-to-buffer-same-window buffer)
    (with-current-buffer buffer
      (lispm-comfyui--workflows-ensure t)
      (lispm-comfyui--fit)
      (lispm-comfyui--draw))
    buffer))

(defun lispm-comfyui--workflow-file-p (file)
  "Non-nil if FILE is a JSON workflow or prompt file, by its name."
  (equal (downcase (or (file-name-extension file) "")) "json"))

(defun lispm-comfyui-open (name)
  "Open the workflow NAME of the server's library, or `:file' for a local file."
  (interactive
   (list (let ((names nil) (failure nil))
           (lispm-comfyui-list-workflows (lambda (list error) (setq names (or list t) failure error)))
           (with-timeout (30 (user-error "The server at %s did not answer" lispm-comfyui-url))
             (while (not names) (accept-process-output nil 0.05)))
           (when failure (user-error "Cannot list the workflows: %s" failure))
           (let ((list (and (listp names) names)))
             (if (lispm-ui-popup-available-p)
                 (let* ((items (append
                                (if list
                                    (mapcar (lambda (entry)
                                              (list :label (file-name-sans-extension entry)
                                                    :value entry
                                                    :checked (equal entry lispm-comfyui--name)))
                                            list)
                                  (list (list :label "No workflows in the library" :enabled nil)))
                                (list 'separator
                                      (list :label "Open File…" :value :file))))
                        (chosen (lispm-ui-menu-choose items)))
                   (or (plist-get chosen :value) (signal 'quit nil)))
               (if list
                   (completing-read "Open workflow: " list nil t)
                 :file))))))
  (if (eq name :file)
      (call-interactively #'lispm-comfyui-open-file)
    (lispm-comfyui--need-types)
    (let ((json nil) (failure nil))
      (lispm-comfyui-read-workflow name (lambda (value error) (setq json (or value t) failure error)))
      (with-timeout (30 (user-error "The server at %s did not answer" lispm-comfyui-url))
        (while (not json) (accept-process-output nil 0.05)))
      (when failure (user-error "Cannot read %s: %s" name failure))
      (lispm-comfyui--show (lispm-comfyui-graph-from-json json (lispm-comfyui-cached-types)) name))))

(defun lispm-comfyui-open-file (file)
  "Open the workflow in FILE, saved by ComfyUI, or a prompt in its API's form."
  (interactive
   (list (or (lispm-ui-choose-file :title "Open a Workflow File"
                                   :predicate #'lispm-comfyui--workflow-file-p)
             (signal 'quit nil))))
  (let* ((json (with-temp-buffer
                 (insert-file-contents file)
                 (goto-char (point-min))
                 (json-parse-buffer :object-type 'alist)))
         (graph (if (assq 'nodes json)
                    (progn (lispm-comfyui--need-types)
                           (lispm-comfyui-graph-from-json json (lispm-comfyui-cached-types)))
                  (lispm-comfyui-graph-from-prompt json (lispm-comfyui--need-types)))))
    (with-current-buffer (lispm-comfyui--show graph nil)
      (setq lispm-comfyui--modified t))))

(defun lispm-comfyui-new ()
  "Start a new, empty workflow."
  (interactive)
  (lispm-comfyui--show (lispm-comfyui-graph-create) nil))

(defun lispm-comfyui-save (&optional name)
  "Save the workflow in the server's library, as NAME if given.
Without a name, it is asked for the first time."
  (interactive)
  (let* ((name (or name lispm-comfyui--name
                   (let ((name (lispm-comfyui--read-string "Save workflow as: ")))
                     (when (string-blank-p name) (user-error "A workflow needs a name"))
                     name)))
         (name (if (string-suffix-p ".json" name) name (concat name ".json")))
         (buffer (current-buffer))
         (tick lispm-comfyui--tick))
    (lispm-comfyui-write-workflow
     name (lispm-comfyui-graph-string lispm-comfyui--root)
     (lambda (_answer error)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (if error
               (message "Cannot save %s: %s" name error)
             (setq lispm-comfyui--name name
                   lispm-comfyui--modified (/= tick lispm-comfyui--tick))
             (rename-buffer (lispm-comfyui--buffer-name name) t)
             (force-mode-line-update)
             (lispm-comfyui--refresh-workflows)
             (message "Saved %s" name))))))))

(defun lispm-comfyui-save-as ()
  "Save the workflow in the server's library under a name asked for."
  (interactive)
  (lispm-comfyui-save (lispm-comfyui--read-string
                       "Save workflow as: "
                       (and lispm-comfyui--name
                            (file-name-sans-extension lispm-comfyui--name)))))

(defun lispm-comfyui-reload (&rest _)
  "Read the server's node types again, and draw anew."
  (interactive)
  (clrhash lispm-comfyui--inputs-fetched)
  (lispm-comfyui--load-types t)
  (lispm-comfyui--draw))

(defun lispm-comfyui--modified-p () "Non-nil if the workflow changed." lispm-comfyui--modified)

(provide 'lispm-comfyui-workflows)
;;; lispm-comfyui-workflows.el ends here
