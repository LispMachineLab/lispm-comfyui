;;; lispm-comfyui-run.el --- Running ComfyUI workflows and tracking progress  -*- lexical-binding: t; -*-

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

;; Submitting prompts to the ComfyUI server, handling WebSocket
;; progress and preview events, error reporting, and image display.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-comfyui-graph)
(require 'lispm-comfyui-prompt)
(require 'lispm-comfyui-client)
(require 'lispm-comfyui-view)

;;;; Running

(defun lispm-comfyui--canvas-buffers ()
  "The buffers showing workflows."
  (seq-filter (lambda (buffer)
                (eq (buffer-local-value 'major-mode buffer) 'lispm-comfyui-mode))
              (buffer-list)))

(defun lispm-comfyui--run-of (prompt-id)
  "The buffer and run of PROMPT-ID, (BUFFER . RUN), or nil."
  (cl-loop for buffer in (lispm-comfyui--canvas-buffers)
           for run = (seq-find (lambda (run) (equal (plist-get run :id) prompt-id))
                               (buffer-local-value 'lispm-comfyui--runs buffer))
           when run return (cons buffer run)))

(defun lispm-comfyui--active-run ()
  "The buffer and run the server runs now, (BUFFER . RUN), or nil."
  (cl-loop for buffer in (lispm-comfyui--canvas-buffers)
           for run = (seq-find (lambda (run) (eq (plist-get run :status) 'running))
                               (buffer-local-value 'lispm-comfyui--runs buffer))
           when run return (cons buffer run)))

(defun lispm-comfyui--finish (run status &optional message)
  "End RUN, of this buffer, as STATUS says, with MESSAGE."
  (unless (memq (plist-get run :status) '(done failed stopped))
    (plist-put run :status status)
    (plist-put run :message message)
    (setq lispm-comfyui--executing nil
          lispm-comfyui--progress nil
          lispm-comfyui--preview nil
          lispm-comfyui--status
          (pcase status
            ('done (format "Done in %.1f s" (float-time (time-since (plist-get run :start)))))
            ('stopped "Stopped")
            (_ (concat "Failed: " (or message "")))))
    (lispm-comfyui--draw-soon)
    (lispm-comfyui--call-back run)))

(defun lispm-comfyui--call-back (run)
  "Call RUN's callbacks, once it is over and its images are here."
  (when (and (memq (plist-get run :status) '(done failed stopped))
             (<= (or (plist-get run :pending) 0) 0))
    (let ((callbacks (plist-get run :callbacks)))
      (plist-put run :callbacks nil)
      (dolist (callback callbacks)
        (with-demoted-errors "ComfyUI: %S" (funcall callback run))))))

(defun lispm-comfyui--take-images (run node images)
  "Fetch IMAGES NODE made in RUN, of this buffer, and show them in it."
  (let ((buffer (current-buffer))
        (node (format "%s" node))
        (first t))
    (seq-doseq (image images)
      (when (and (consp image) (alist-get 'filename image)
                 (string-match-p "\\.\\(png\\|jpe?g\\|webp\\|gif\\)\\'" (alist-get 'filename image)))
        (plist-put run :pending (1+ (or (plist-get run :pending) 0)))
        (lispm-comfyui-fetch-image
         image
         (lambda (file _error)
           (when (buffer-live-p buffer)
             (with-current-buffer buffer
               (plist-put run :pending (1- (plist-get run :pending)))
               (when file
                 (plist-put run :files (append (plist-get run :files) (list file)))
                 (setf (alist-get node lispm-comfyui--images nil nil #'equal)
                       (append (and (not first) (alist-get node lispm-comfyui--images nil nil #'equal))
                               (list file)))
                 (setq first nil)
                 (lispm-comfyui--draw-soon))
               (lispm-comfyui--call-back run)))))))))

(defun lispm-comfyui--on-message (type data)
  "Take the message of TYPE, with DATA, the server's WebSocket sent."
  (pcase type
    ("status"
     (setq lispm-comfyui--queue-remaining
           (or (alist-get 'queue_remaining (alist-get 'exec_info (alist-get 'status data))) 0))
     (dolist (buffer (lispm-comfyui--canvas-buffers))
       (with-current-buffer buffer (force-mode-line-update))))
    ("closed" (lispm-comfyui--recover))
    ("preview"
     (when-let* ((found (or (and (alist-get 'node data) (lispm-comfyui--active-run))
                            (lispm-comfyui--active-run))))
       (with-current-buffer (car found)
         (setq lispm-comfyui--preview
               (cons (or (alist-get 'node data) lispm-comfyui--executing) (alist-get 'file data)))
         (lispm-comfyui--draw-soon))))
    (_
     (when-let* ((id (alist-get 'prompt_id data))
                 (found (lispm-comfyui--run-of id)))
       (with-current-buffer (car found)
         (let ((run (cdr found)))
           (pcase type
             ("execution_start"
              (plist-put run :status 'running)
              (setq lispm-comfyui--status "Running…"))
             ("executing"
              (let ((node (alist-get 'node data)))
                (if (stringp node)
                    (progn
                      (plist-put run :status 'running)
                      (setq lispm-comfyui--executing node
                            lispm-comfyui--progress nil
                            lispm-comfyui--status
                            (format "Running %s" (lispm-comfyui--execution-name node))))
                  (lispm-comfyui--finish run 'done))))
             ("progress"
              (setq lispm-comfyui--progress (cons (alist-get 'value data) (alist-get 'max data)))
              (when (stringp (alist-get 'node data))
                (setq lispm-comfyui--executing (alist-get 'node data)))
              (setq lispm-comfyui--status
                    (format "%s %s/%s" (replace-regexp-in-string " [0-9]+/[0-9]+\\'" ""
                                                                 (or lispm-comfyui--status "Running"))
                            (alist-get 'value data) (alist-get 'max data))))
             ("executed"
              (let ((output (alist-get 'output data)))
                (lispm-comfyui--take-images run (or (alist-get 'display_node data)
                                                    (alist-get 'node data))
                                            (or (alist-get 'images output) []))))
             ("execution_success" (lispm-comfyui--finish run 'done))
             ("execution_interrupted" (lispm-comfyui--finish run 'stopped))
             ("execution_error"
              (let ((node (alist-get 'node_id data))
                    (message (format "%s" (or (alist-get 'exception_message data) "failed"))))
                (when node
                  (setf (alist-get (format "%s" node) lispm-comfyui--errors nil nil #'equal)
                        (string-trim message)))
                (lispm-comfyui--finish run 'failed (string-trim message)))))
           (lispm-comfyui--draw-soon)))))))

(add-hook 'lispm-comfyui-message-functions #'lispm-comfyui--on-message)

(defun lispm-comfyui--recover ()
  "After the WebSocket closed: open it again, and ask how the runs went."
  (when-let* ((buffers (seq-filter (lambda (buffer)
                                     (seq-find (lambda (run) (memq (plist-get run :status) '(queued running)))
                                               (buffer-local-value 'lispm-comfyui--runs buffer)))
                                   (lispm-comfyui--canvas-buffers))))
    (run-with-timer
     2 nil
     (lambda ()
       (ignore-errors (lispm-comfyui-connect-socket))
       (dolist (buffer buffers)
         (when (buffer-live-p buffer)
           (with-current-buffer buffer
             (dolist (run lispm-comfyui--runs)
               (when (memq (plist-get run :status) '(queued running))
                 (lispm-comfyui--check-run run))))))))))

(defun lispm-comfyui--check-run (run)
  "Ask the server how RUN, of this buffer, went, and take what it made."
  (let ((buffer (current-buffer)))
    (lispm-comfyui-history
     (plist-get run :id)
     (lambda (entry _error)
       (when (and entry (buffer-live-p buffer))
         (with-current-buffer buffer
           (pcase-dolist (`(,node . ,output) (alist-get 'outputs entry))
             (lispm-comfyui--take-images run (symbol-name node) (or (alist-get 'images output) [])))
           (let ((status (alist-get 'status_str (alist-get 'status entry))))
             (lispm-comfyui--finish run (if (equal status "error") 'failed 'done)))))))))

(defun lispm-comfyui--execution-name (key)
  "What the node numbered KEY in the prompt, as 12:5, is called."
  (let ((graph lispm-comfyui--root) (node nil))
    (dolist (part (split-string key ":"))
      (setq node (and graph (lispm-comfyui-node graph (string-to-number part)))
            graph (when-let* ((subgraph (and node (lispm-comfyui-node-subgraph lispm-comfyui--root node))))
                    (lispm-comfyui-subgraph-graph subgraph))))
    (if node (lispm-comfyui-node-name node (lispm-comfyui--types)) (concat "#" key))))

(defun lispm-comfyui--node-errors (answer)
  "What the server said was wrong with each node, in ANSWER to a prompt.
An alist from node numbers, strings, to messages."
  (cl-loop for (id . entry) in (alist-get 'node_errors answer)
           collect (cons (symbol-name id)
                         (mapconcat (lambda (error)
                                      (string-join (seq-remove #'string-empty-p
                                                               (list (or (alist-get 'message error) "")
                                                                     (or (alist-get 'details error) "")))
                                                   ": "))
                                    (alist-get 'errors entry) "; "))))

(defun lispm-comfyui-run (&optional callback)
  "Run the workflow on the server; each node is lit while it runs.
CALLBACK, if given, is called with the run once it is over, a plist
as `lispm-comfyui--runs' holds."
  (interactive)
  (let* ((types (lispm-comfyui--need-types))
         (resolved (make-hash-table))
         (prompt (condition-case err (lispm-comfyui-prompt lispm-comfyui--root types resolved)
                   (lispm-comfyui-error (user-error "%s" (cadr err)))))
         ;; The workflow kept with the images holds the texts dynamic
         ;; prompts became, as the frontend keeps them.
         (workflow (let ((copy (lispm-comfyui-graph-copy lispm-comfyui--root)))
                     (maphash (lambda (id texts)
                                (when-let* ((node (lispm-comfyui-node copy id)))
                                  (pcase-dolist (`(,name . ,text) texts)
                                    (ignore-errors (lispm-comfyui-set-widget node types name text)))))
                              resolved)
                     (lispm-comfyui-graph-json copy)))
         (buffer (current-buffer)))
    (unless prompt (user-error "The workflow has no node that runs"))
    (condition-case err
        (lispm-comfyui-connect-socket)
      (error (user-error "Cannot reach %s: %s.  Press , for Settings"
                         lispm-comfyui-url (lispm-comfyui--network-error lispm-comfyui-url err))))
    (setq lispm-comfyui--errors nil
          lispm-comfyui--status "Queueing…")
    (lispm-comfyui--draw-soon)
    (lispm-comfyui-queue
     prompt workflow
     (lambda (answer error)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (if error
               (let ((run (list :status 'failed :message error :start (current-time))))
                 (setq lispm-comfyui--errors (lispm-comfyui--node-errors answer)
                       lispm-comfyui--status (concat "Failed: " error))
                 (lispm-comfyui--draw-soon)
                 (unless callback (message "ComfyUI: %s" error))
                 (when callback (funcall callback run)))
             (let ((run (list :id (alist-get 'prompt_id answer) :status 'queued
                              :start (current-time) :pending 0
                              :callbacks (and callback (list callback)))))
               (push run lispm-comfyui--runs)
               (setq lispm-comfyui--status "Queued")
               ;; Seeds and the like change after each run, as the
               ;; frontend changes them.
               (let ((changed nil))
                 (dolist (graph (lispm-comfyui--graphs lispm-comfyui--root))
                   (dolist (node (lispm-comfyui-graph-nodes graph))
                     (when (lispm-comfyui-after-run node types) (setq changed t))))
                 (when changed
                   (setq lispm-comfyui--modified t)
                   (cl-incf lispm-comfyui--tick)))
               (lispm-comfyui--draw-soon)))))))))

(defun lispm-comfyui-stop ()
  "Stop the run of this workflow the server is running."
  (interactive)
  (let ((run (or (seq-find (lambda (run) (memq (plist-get run :status) '(queued running)))
                           lispm-comfyui--runs)
                 (user-error "Nothing of this workflow is running"))))
    (if (eq (plist-get run :status) 'running)
        (lispm-comfyui-interrupt (plist-get run :id))
      (lispm-comfyui-request "/queue" #'ignore :method "POST"
                             :data `((delete . [,(plist-get run :id)])))
      (lispm-comfyui--finish run 'stopped))
    (message "Stopping…")))

(defun lispm-comfyui-show-image ()
  "Show the image the node chosen made, or the last any made, in a window."
  (interactive)
  (let* ((node (lispm-comfyui--node))
         (files (or (and node (cdr (assoc (lispm-comfyui--execution-key (lispm-comfyui-node-id node))
                                          lispm-comfyui--images)))
                    (plist-get (car lispm-comfyui--runs) :files)
                    (user-error "No image yet: r runs the workflow"))))
    (display-buffer (find-file-noselect (car (last files))))))

(provide 'lispm-comfyui-run)
;;; lispm-comfyui-run.el ends here
