;;; lispm-comfyui-view.el --- ComfyUI buffer state, drawing, viewport, and selection  -*- lexical-binding: t; -*-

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

;; Buffer-local state, public canvas accessors, node type loading,
;; SVG rendering, viewport transforms, node selection, and UI prompt
;; helpers shared across LispM-ComfyUI modules.

;;; Code:

(require 'cl-lib)
(require 'color)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-ask)
(require 'lispm-ui-form)
(require 'lispm-ui-menu)
(require 'lispm-comfyui-graph)
(require 'lispm-comfyui-client)
(require 'lispm-comfyui-canvas)
(require 'lispm-comfyui-settings)

(declare-function lispm-comfyui--workflows-ensure "lispm-comfyui-workflows" (&optional refresh))
(autoload 'lispm-comfyui--workflows-ensure "lispm-comfyui-workflows")

;; An Emacs built without images, as one running tests, has none.
(declare-function image-flush "image.c" (spec &optional frame))
(declare-function image-size "image.c" (spec &optional pixels frame))

(defcustom lispm-comfyui-dark t
  "Non-nil to draw workflows dark, as ComfyUI does; nil to follow Emacs's colours."
  :type 'boolean
  :group 'lispm-comfyui)

(defcustom lispm-comfyui-font "Helvetica Neue, Helvetica, Arial, sans-serif"
  "The fonts workflows are drawn with, as SVG names them, the first found used."
  :type 'string
  :group 'lispm-comfyui)

(defcustom lispm-comfyui-sidebar-width 28
  "The width of the workflows on the left, in columns."
  :type 'natnum
  :group 'lispm-comfyui)

(defvar-local lispm-comfyui--root nil
  "The workflow this buffer shows.")

(defvar-local lispm-comfyui--graph nil
  "The graph this buffer shows: the workflow, or the inside of a subgraph.")

(defvar-local lispm-comfyui--path nil
  "The numbers of the subgraphs' nodes entered, from the workflow in.")

(defvar-local lispm-comfyui--marked nil
  "The numbers of the nodes marked, to make a subgraph of.")

(defvar-local lispm-comfyui--tick 0
  "How many times the workflow changed, for what is made of it.")

(defvar-local lispm-comfyui--types-cache nil
  "The node types last made for the workflow: (SERVER ROOT TICK . TYPES).")

(defvar-local lispm-comfyui--name nil
  "The name the graph is kept under in the server's library, or nil.")

(defvar-local lispm-comfyui--modified nil
  "Non-nil if the graph changed since it was opened or saved.")

(defvar-local lispm-comfyui--selected nil
  "The number of the node chosen, or nil.")

(defvar-local lispm-comfyui--focus 0
  "The index of the item chosen among the chosen node's.")

(defvar-local lispm-comfyui--view (list 0 0 1.0)
  "The view: the canvas's point at the window's top left, and the scale.")

(defvar-local lispm-comfyui--undo nil
  "Workflows to go back to, the last first, each (WORKFLOW PATH SELECTED).")

(defvar-local lispm-comfyui--redo nil
  "Graphs undone, to go forward to again.")

(defvar-local lispm-comfyui--layout nil
  "Where each node's items were last drawn, see `lispm-comfyui-canvas-layout'.")

(defvar-local lispm-comfyui--layout-state nil
  "What `lispm-comfyui--layout' was made from, to reuse it while unchanged.")

(defvar-local lispm-comfyui--images nil
  "The images each node made, an alist from the nodes' numbers in the
prompt, strings, 12:5 for one inside a subgraph, to files.")

(defvar-local lispm-comfyui--runs nil
  "This buffer's runs, the last first, each a plist: :id, the prompt's;
:files, the images it made; :pending, how many are still fetched;
:status, `queued', `running', `done', `failed' or `stopped';
:message; :start; :callbacks, called with the run once over.")

(defvar-local lispm-comfyui--executing nil
  "The number in the prompt of the node running, a string, or nil.")

(defvar-local lispm-comfyui--progress nil
  "How far the node running is, (DONE . OF), or nil.")

(defvar-local lispm-comfyui--preview nil
  "The preview of the image being made, (NODE . FILE), or nil.")

(defvar-local lispm-comfyui--errors nil
  "What went wrong at each node, an alist from its number in the prompt.")

(defvar-local lispm-comfyui--status nil
  "What is said of the server or the last run, or nil.")

(defvar-local lispm-comfyui--image nil
  "The image last drawn, let go when the next is.")

(defvar-local lispm-comfyui--drawn-size nil
  "The window size (WIDTH . HEIGHT) at which `lispm-comfyui--image' was drawn.")

(defvar-local lispm-comfyui--timer nil
  "A timer drawing the graph again, or nil.")

(defvar-local lispm-comfyui--inputs-pending 0
  "How many input images of this workflow are still being fetched.")

(defvar lispm-comfyui--queue-remaining 0
  "How many prompts the server has yet to run.")

(defvar lispm-comfyui--sizes (make-hash-table :test #'equal)
  "The sizes of images, by file, (WIDTH . HEIGHT).")

(defvar lispm-comfyui--inputs-fetched (make-hash-table :test #'equal)
  "Input images asked of the server, by name: their files, or t.")


;;;; Public canvas state accessors

(defun lispm-comfyui-canvas-name (&optional buffer)
  "Return the workflow name of BUFFER, defaulting to the current buffer."
  (buffer-local-value 'lispm-comfyui--name (or buffer (current-buffer))))

(defun lispm-comfyui-canvas-root (&optional buffer)
  "Return the root workflow graph of BUFFER, defaulting to the current buffer."
  (buffer-local-value 'lispm-comfyui--root (or buffer (current-buffer))))

(defun lispm-comfyui-canvas-modified-p (&optional buffer)
  "Return non-nil if BUFFER's workflow has unsaved changes.
BUFFER defaults to the current buffer."
  (and (buffer-local-value 'lispm-comfyui--modified (or buffer (current-buffer))) t))

(defun lispm-comfyui--canvas-buffers ()
  "The buffers showing workflows."
  (seq-filter (lambda (buffer)
                (eq (buffer-local-value 'major-mode buffer) 'lispm-comfyui-mode))
              (buffer-list)))

;;;; The node types

(defun lispm-comfyui--types ()
  "The node types of the server and of the workflow's subgraphs.
An empty table until the server's are read."
  (let ((server (or (lispm-comfyui-cached-types) (make-hash-table :test #'equal)))
        (root (or lispm-comfyui--root lispm-comfyui--graph)))
    (pcase lispm-comfyui--types-cache
      ((and `(,cached-server ,cached-root ,tick . ,types)
            (guard (and (eq cached-server server) (eq cached-root root)
                        (eql tick lispm-comfyui--tick))))
       types)
      (_ (let ((types (if root (lispm-comfyui-graph-types root server) server)))
           (setq lispm-comfyui--types-cache (cl-list* server root lispm-comfyui--tick types))
           types)))))

(defun lispm-comfyui--load-types (&optional again)
  "Read the server's node types, if not yet or AGAIN, and draw anew."
  (let ((buffer (current-buffer)))
    (setq lispm-comfyui--status "Reading the server's node types…")
    (lispm-comfyui-types-of-server
     (lambda (types error)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq lispm-comfyui--status
                 (if types nil (format "Cannot reach %s: %s.  Press , for Settings"
                                       lispm-comfyui-url error)))
           (lispm-comfyui--draw-soon))))
     again)))

(defun lispm-comfyui--need-types ()
  "The server's node types, waited for if they are still being read."
  (or (lispm-comfyui-cached-types)
      (let ((done nil) (failure nil))
        (lispm-comfyui-types-of-server (lambda (types error) (setq done (or types t) failure error)))
        (with-timeout (60 (user-error "The server at %s did not answer.  Press , for Settings"
                                      lispm-comfyui-url))
          (while (not done) (accept-process-output nil 0.05)))
        (unless (lispm-comfyui-cached-types)
          (user-error "Cannot reach %s: %s.  Press , for Settings" lispm-comfyui-url failure))))
  (lispm-comfyui--types))

;;;; The workflow and its subgraphs

(defun lispm-comfyui--graph-at (root path)
  "The graph inside the subgraphs of the nodes PATH, in ROOT, or nil."
  (let ((graph root))
    (dolist (id path graph)
      (let* ((node (and graph (lispm-comfyui-node graph id)))
             (subgraph (and node (lispm-comfyui-node-subgraph root node))))
        (setq graph (and subgraph (lispm-comfyui-subgraph-graph subgraph)))))))

(defun lispm-comfyui--set-root (root &optional path)
  "Show ROOT, a workflow, inside the subgraphs of PATH if they are there."
  (let ((graph (lispm-comfyui--graph-at root path)))
    (setq lispm-comfyui--root root
          lispm-comfyui--path (and graph path)
          lispm-comfyui--graph (or graph root)
          lispm-comfyui--marked nil
          lispm-comfyui--drawn-size nil)
    (cl-incf lispm-comfyui--tick)))

(defun lispm-comfyui--subgraph-shown ()
  "The definition of the subgraph shown, or nil for the workflow."
  (when lispm-comfyui--path
    (let ((inside (lispm-comfyui--graph-at lispm-comfyui--root (butlast lispm-comfyui--path))))
      (lispm-comfyui-node-subgraph
       lispm-comfyui--root (lispm-comfyui-node inside (car (last lispm-comfyui--path)))))))

(defun lispm-comfyui--io-nodes ()
  "The nodes standing for the inputs and outputs of the subgraph shown."
  (when-let* ((subgraph (lispm-comfyui--subgraph-shown)))
    (list (lispm-comfyui-subgraph-io-node subgraph 'input)
          (lispm-comfyui-subgraph-io-node subgraph 'output))))

(defun lispm-comfyui--execution-key (id)
  "The number in the prompt of the node numbered ID shown, a string."
  (string-join (mapcar (lambda (part) (format "%s" part))
                       (append lispm-comfyui--path (list id)))
               ":"))

(defun lispm-comfyui--local-id (key)
  "The number, a string, of the node shown that KEY, a node's number in
the prompt, is or is inside; nil if neither."
  (let ((parts (split-string key ":"))
        (path (mapcar (lambda (id) (format "%s" id)) lispm-comfyui--path)))
    (when (and (> (length parts) (length path)) (equal (seq-take parts (length path)) path))
      (nth (length path) parts))))

;;;; Drawing

(defun lispm-comfyui--colour (colour)
  "COLOUR as (R G B), each 0 to 1, or nil."
  (ignore-errors (color-name-to-rgb colour)))

(defun lispm-comfyui--mix (from to amount)
  "The colour AMOUNT of the way from FROM to TO, as #RRGGBB."
  (let ((a (lispm-comfyui--colour from)) (b (lispm-comfyui--colour to)))
    (if (and a b)
        (apply #'color-rgb-to-hex (append (cl-mapcar (lambda (x y) (+ x (* amount (- y x)))) a b)
                                          '(2)))
      from)))

(defun lispm-comfyui--palette ()
  "The colours and font the graph is drawn with."
  (let* ((font lispm-comfyui-font)
         (background (face-background 'default nil t))
         (foreground (face-foreground 'default nil t)))
    (if (or lispm-comfyui-dark
            (not (lispm-comfyui--colour background)) (not (lispm-comfyui--colour foreground)))
        (plist-put (copy-sequence lispm-comfyui-canvas-palette) :font font)
      (list :background background
            :grid (lispm-comfyui--mix background foreground 0.15)
            :node (lispm-comfyui--mix background foreground 0.06)
            :title (lispm-comfyui--mix background foreground 0.14)
            :border (lispm-comfyui--mix background foreground 0.35)
            :text foreground
            :dim (lispm-comfyui--mix background foreground 0.55)
            :widget (lispm-comfyui--mix background foreground 0.02)
            :focus (or (face-background 'region nil t) "#3b6fb6")
            :select foreground :run "#16a34a" :error "#dc2626" :bypass "#9c27b0"
            :link (lispm-comfyui--mix background foreground 0.5) :group-text foreground
            :font font))))

(defun lispm-comfyui--image-size (file)
  "The size of the image FILE, (WIDTH . HEIGHT)."
  (or (gethash file lispm-comfyui--sizes)
      (puthash file
               (or (and (display-graphic-p)
                        (ignore-errors
                          (let ((size (image-size (create-image file nil nil :scale 1) t)))
                            (and (> (car size) 0) size))))
                   '(512 . 512))
               lispm-comfyui--sizes)))

(defun lispm-comfyui--input-image (node types)
  "The input image NODE, of TYPES, loads, fetched if need be, or nil.
For a node whose widget chooses an image of the server's input folder,
as LoadImage's, which ComfyUI shows in it."
  (when-let* ((widget (seq-find (lambda (widget)
                                  (lispm-comfyui-spec-option (plist-get widget :spec) 'image_upload))
                                (lispm-comfyui-node-widgets node types)))
              (value (lispm-comfyui-widget-value widget (lispm-comfyui-node-values node)))
              ((stringp value))
              ((not (string-empty-p value))))
    (let ((cached (gethash value lispm-comfyui--inputs-fetched)))
      (cond ((stringp cached) cached)
            (cached nil)
            (t (puthash value t lispm-comfyui--inputs-fetched)
               (let* ((type (if (string-match " \\[\\([a-z]+\\)\\]\\'" value)
                                (match-string 1 value) "input"))
                      (name (replace-regexp-in-string " \\[[a-z]+\\]\\'" "" value))
                      (buffer (current-buffer))
                      (sync t))
                 (cl-incf lispm-comfyui--inputs-pending)
                 (lispm-comfyui-fetch-image
                  `((filename . ,(file-name-nondirectory name))
                    (subfolder . ,(or (file-name-directory name) ""))
                    (type . ,type))
                  (lambda (file _error)
                    (when file
                      (puthash value file lispm-comfyui--inputs-fetched))
                    (when (buffer-live-p buffer)
                      (with-current-buffer buffer
                        (setq lispm-comfyui--inputs-pending
                              (max 0 (1- lispm-comfyui--inputs-pending)))
                        (unless sync
                          (when file
                            (setq lispm-comfyui--layout-state nil))
                          (when (and (zerop lispm-comfyui--inputs-pending)
                                     (null lispm-comfyui--layout-state))
                            (lispm-comfyui--draw-soon)))))))
                 (setq sync nil)
                 (let ((found (gethash value lispm-comfyui--inputs-fetched)))
                   (and (stringp found) found))))))))

(defun lispm-comfyui--node-image (node types)
  "The image NODE, of TYPES, shows: (FILE WIDTH HEIGHT), or nil.
The preview of what it is making, the last image it made, or the
input image it loads."
  (let* ((key (lispm-comfyui--execution-key (lispm-comfyui-node-id node)))
         (inside (concat key ":"))
         (file (or (and lispm-comfyui--preview
                        (let ((of (format "%s" (car lispm-comfyui--preview))))
                          (or (equal of key) (string-prefix-p inside of)))
                        (cdr lispm-comfyui--preview))
                   (car (last (cdr (assoc key lispm-comfyui--images))))
                   ;; A subgraph's node shows the last image made inside.
                   (car (last (cdr (seq-find (lambda (entry) (string-prefix-p inside (car entry)))
                                             lispm-comfyui--images))))
                   (lispm-comfyui--input-image node types))))
    (when (and file (file-exists-p file))
      (let ((size (lispm-comfyui--image-size file)))
        (list file (car size) (cdr size))))))

(defun lispm-comfyui--layout-key ()
  "The values `lispm-comfyui--layout' depends on."
  (list lispm-comfyui--graph (lispm-comfyui--types) lispm-comfyui--tick
        lispm-comfyui--preview lispm-comfyui--images))

(defun lispm-comfyui--relayout ()
  "Place each node's items anew, in `lispm-comfyui--layout'."
  (let ((types (lispm-comfyui--types)))
    (setq lispm-comfyui--layout
          (lispm-comfyui-canvas-layout lispm-comfyui--graph types
                                       (lambda (node) (lispm-comfyui--node-image node types))
                                       (lispm-comfyui--io-nodes))
          lispm-comfyui--layout-state (lispm-comfyui--layout-key))))

(defun lispm-comfyui--ensure-layout ()
  "Place each node's items in `lispm-comfyui--layout' if not yet up to date."
  (unless (and lispm-comfyui--layout
               (equal lispm-comfyui--layout-state (lispm-comfyui--layout-key)))
    (lispm-comfyui--relayout)))

(defun lispm-comfyui--relayout-node (node)
  "Place NODE's items anew in `lispm-comfyui--layout'."
  (if (null lispm-comfyui--layout)
      (lispm-comfyui--relayout)
    (let* ((types (lispm-comfyui--types))
           (new (lispm-comfyui-canvas--node-layout
                 lispm-comfyui--graph types node (lispm-comfyui--node-image node types))))
      (setq lispm-comfyui--layout
            (mapcar (lambda (place)
                      (if (eq (plist-get place :node) node) new place))
                    lispm-comfyui--layout)
            lispm-comfyui--layout-state (lispm-comfyui--layout-key)))))

(defun lispm-comfyui--window ()
  "The window showing this buffer, the selected one if it does."
  (if (eq (window-buffer) (current-buffer)) (selected-window)
    (get-buffer-window (current-buffer) t)))

(defun lispm-comfyui--draw ()
  "Draw the graph in this buffer, as large as its window."
  (when lispm-comfyui--timer
    (cancel-timer lispm-comfyui--timer)
    (setq lispm-comfyui--timer nil))
  (lispm-comfyui--ensure-layout)
  (when-let* ((window (lispm-comfyui--window))
              ((display-images-p (window-frame window))))
    (let* ((width (max 50 (window-body-width window t)))
           (height (max 50 (1- (window-body-height window t))))
           (svg (lispm-comfyui-canvas-svg
                 (list :graph lispm-comfyui--graph :types (lispm-comfyui--types)
                       :layout lispm-comfyui--layout :view lispm-comfyui--view
                       :selected lispm-comfyui--selected :focus lispm-comfyui--focus
                       :marked lispm-comfyui--marked
                       :executing (and lispm-comfyui--executing
                                       (lispm-comfyui--local-id lispm-comfyui--executing))
                       :progress lispm-comfyui--progress
                       :message (unless (lispm-comfyui-cached-types)
                                  (if (and lispm-comfyui--status
                                           (string-prefix-p "Cannot reach" lispm-comfyui--status))
                                      (format "Cannot reach the ComfyUI server at %s.  Press , for Settings."
                                              lispm-comfyui-url)
                                    "Reading the server's node types…"))
                       :errors (cl-loop for (key . message) in lispm-comfyui--errors
                                        for local = (lispm-comfyui--local-id key)
                                        when local collect (cons local message)))
                 width height (lispm-comfyui--palette)))
           (image (create-image svg 'svg t :scale 1 :ascent 100
                                :base-uri (expand-file-name "canvas.svg" lispm-comfyui-directory)))
           (inhibit-read-only t))
      (unless (file-directory-p lispm-comfyui-directory)
        (make-directory lispm-comfyui-directory t))
      (erase-buffer)
      (insert (propertize " " 'display image 'pointer 'arrow))
      (set-buffer-modified-p nil)
      (goto-char (point-min))
      (set-window-start window (point-min) t)
      ;; Each drawing is an image as large as the window; the last one
      ;; is let go at once, or the image cache would heap them up.
      (when (and lispm-comfyui--image (not (equal image lispm-comfyui--image)))
        (image-flush lispm-comfyui--image (window-frame window)))
      (setq lispm-comfyui--image image
            lispm-comfyui--drawn-size (cons width height))))
  (force-mode-line-update))

(defun lispm-comfyui--draw-soon ()
  "Draw the graph again shortly, once for whatever comes meanwhile."
  (unless lispm-comfyui--timer
    (let ((buffer (current-buffer)))
      (setq lispm-comfyui--timer
            (run-with-timer 0.016 nil
                            (lambda ()
                              (when (buffer-live-p buffer)
                                (with-current-buffer buffer
                                  (setq lispm-comfyui--timer nil)
                                  (lispm-comfyui--draw)))))))))

(defun lispm-comfyui--window-changed (window)
  "Draw the graph anew for WINDOW, whose size or buffer changed."
  (with-current-buffer (window-buffer window)
    (when (derived-mode-p 'lispm-comfyui-mode)
      (with-selected-window window (lispm-comfyui--workflows-ensure))
      (let ((size (cons (max 50 (window-body-width window t))
                        (max 50 (1- (window-body-height window t))))))
        (unless (and lispm-comfyui--image (equal size lispm-comfyui--drawn-size))
          (lispm-comfyui--draw-soon))))))

(defun lispm-comfyui--breadcrumbs ()
  "The subgraphs entered, as ` › NAME', or an empty string."
  (let ((graph lispm-comfyui--root) (crumbs ""))
    (dolist (id lispm-comfyui--path crumbs)
      (let* ((node (and graph (lispm-comfyui-node graph id)))
             (subgraph (and node (lispm-comfyui-node-subgraph lispm-comfyui--root node))))
        (setq crumbs (concat crumbs " › " (if subgraph (lispm-comfyui-subgraph-name subgraph) "?"))
              graph (and subgraph (lispm-comfyui-subgraph-graph subgraph)))))))

(defun lispm-comfyui-title ()
  "The title of this workflow's window."
  (concat "ComfyUI — " (file-name-sans-extension (or lispm-comfyui--name "Untitled"))
          (if lispm-comfyui--modified " •" "")
          (lispm-comfyui--breadcrumbs)))

(defun lispm-comfyui-status ()
  "What the bottom of this workflow's window says."
  (delq nil
        (list (let ((count (length (lispm-comfyui-graph-nodes lispm-comfyui--graph))))
                (if (= count 1) "1 node" (format "%d nodes" count)))
              (and lispm-comfyui--marked (format "%d marked" (length lispm-comfyui--marked)))
              (cond (lispm-comfyui--status lispm-comfyui--status)
                    ((> lispm-comfyui--queue-remaining 0)
                     (format "%d in the server's queue" lispm-comfyui--queue-remaining))))))

(defun lispm-comfyui--header ()
  "The header line: the workflow, and what the server or the last run says."
  (concat
   " " (propertize (or lispm-comfyui--name "Untitled") 'face 'bold)
   (if lispm-comfyui--modified " •" "")
   (lispm-comfyui--breadcrumbs)
   (format "   %d nodes" (length (lispm-comfyui-graph-nodes lispm-comfyui--graph)))
   (if lispm-comfyui--marked (format ", %d marked" (length lispm-comfyui--marked)) "")
   (cond (lispm-comfyui--status (concat "   " lispm-comfyui--status))
         ((> lispm-comfyui--queue-remaining 0)
          (format "   %d in the server's queue" lispm-comfyui--queue-remaining))
         (t ""))))

;;;; The view

(defun lispm-comfyui--view-size ()
  "The size of the window on the canvas, (WIDTH . HEIGHT), in its units."
  (let ((window (lispm-comfyui--window)) (scale (nth 2 lispm-comfyui--view)))
    (if window
        (cons (/ (window-body-width window t) scale) (/ (window-body-height window t) scale))
      (cons 1200 800))))

(defun lispm-comfyui--canvas-point (position)
  "The point of the canvas at POSITION, pixels in the window, (X . Y)."
  (pcase-let ((`(,x ,y ,scale) lispm-comfyui--view))
    (cons (+ x (/ (car position) scale)) (+ y (/ (cdr position) scale)))))

(defun lispm-comfyui--set-scale (scale &optional around)
  "Make the view's scale SCALE, keeping AROUND (X . Y), on the canvas, still.
AROUND is the middle of the window by default."
  (pcase-let* ((`(,x ,y ,old) lispm-comfyui--view)
               (`(,width . ,height) (lispm-comfyui--view-size))
               (around (or around (cons (+ x (/ width 2)) (+ y (/ height 2)))))
               (scale (min 3.0 (max 0.15 scale)))
               (ratio (/ old scale)))
    (setq lispm-comfyui--view
          (list (- (car around) (* ratio (- (car around) x)))
                (- (cdr around) (* ratio (- (cdr around) y)))
                scale))))

(defun lispm-comfyui--fit ()
  "Make the view show the whole graph."
  (lispm-comfyui--ensure-layout)
  (if-let* ((bounds (lispm-comfyui-canvas-bounds lispm-comfyui--layout))
            (window (lispm-comfyui--window)))
      (pcase-let* ((`(,x1 ,y1 ,x2 ,y2) bounds)
                   (margin 40)
                   (width (window-body-width window t))
                   (height (window-body-height window t))
                   (scale (min 1.2 (/ width (float (+ (- x2 x1) margin margin)))
                               (/ height (float (+ (- y2 y1) margin margin))))))
        (setq scale (max 0.15 scale))
        (setq lispm-comfyui--view
              (list (- (/ (+ x1 x2) 2.0) (/ width scale 2.0))
                    (- (/ (+ y1 y2) 2.0) (/ height scale 2.0))
                    scale)))
    (setq lispm-comfyui--view (list -100 -100 1.0))))

(defun lispm-comfyui--show-selected ()
  "Move the view as little as shows the node chosen, if it can."
  (when-let* ((place (and lispm-comfyui--selected
                          (lispm-comfyui-canvas-place lispm-comfyui--layout lispm-comfyui--selected))))
    (pcase-let* ((`(,x1 ,y1 ,x2 ,y2) (lispm-comfyui-canvas-box place))
                 (`(,x ,y ,scale) lispm-comfyui--view)
                 (`(,width . ,height) (lispm-comfyui--view-size))
                 (margin 30))
      (when (or (> (- x2 x1) (- width margin margin)) (< x1 (+ x margin)) (> x2 (- (+ x width) margin)))
        (setq x (if (> (- x2 x1) (- width margin margin)) (- x1 margin)
                  (if (< x1 (+ x margin)) (- x1 margin) (- (+ x2 margin) width)))))
      (when (or (< y1 (+ y margin)) (> y2 (- (+ y height) margin)))
        (setq y (if (or (> (- y2 y1) (- height margin margin)) (< y1 (+ y margin))) (- y1 margin)
                  (- (+ y2 margin) height))))
      (setq lispm-comfyui--view (list x y scale)))))

;;;; Choosing

(defun lispm-comfyui--node ()
  "The node chosen, or nil: one of the graph's, or a subgraph's inputs or outputs."
  (and lispm-comfyui--selected
       (or (lispm-comfyui-node lispm-comfyui--graph lispm-comfyui--selected)
           (seq-find (lambda (node) (eql (lispm-comfyui-node-id node) lispm-comfyui--selected))
                     (lispm-comfyui--io-nodes)))))

(defun lispm-comfyui--io-p (node)
  "Non-nil if NODE stands for a subgraph's inputs or outputs."
  (and node (numberp (lispm-comfyui-node-id node)) (< (lispm-comfyui-node-id node) 0)))

(defun lispm-comfyui--need-node ()
  "The node chosen; a user error if none is."
  (or (lispm-comfyui--node) (user-error "No node is chosen")))

(defun lispm-comfyui--item ()
  "The item chosen of the node chosen, a plist, or nil."
  (when-let* ((place (and lispm-comfyui--selected
                          (lispm-comfyui-canvas-place lispm-comfyui--layout lispm-comfyui--selected))))
    (nth lispm-comfyui--focus (plist-get place :items))))

(defun lispm-comfyui--select (id &optional focus)
  "Choose the node numbered ID, and its item FOCUS, its title by default."
  (setq lispm-comfyui--selected id
        lispm-comfyui--focus (or focus 0))
  (lispm-comfyui--ensure-layout)
  (lispm-comfyui--show-selected)
  (lispm-comfyui--draw))

(defun lispm-comfyui--centre (place)
  "The middle of the node at PLACE, (X . Y)."
  (pcase-let ((`(,x1 ,y1 ,x2 ,y2) (lispm-comfyui-canvas-box place)))
    (cons (/ (+ x1 x2) 2.0) (/ (+ y1 y2) 2.0))))

(defun lispm-comfyui--towards (dx dy)
  "Choose the nearest node the way DX DY point from the node chosen."
  (let ((from (and lispm-comfyui--selected
                   (lispm-comfyui-canvas-place lispm-comfyui--layout lispm-comfyui--selected))))
    (if (null from)
        (lispm-comfyui--select-first)
      (let* ((origin (lispm-comfyui--centre from))
             (best nil) (best-score nil))
        (dolist (place lispm-comfyui--layout)
          (unless (eq place from)
            (pcase-let* ((`(,x . ,y) (lispm-comfyui--centre place))
                         (along (+ (* dx (- x (car origin))) (* dy (- y (cdr origin)))))
                         (across (abs (+ (* dy (- x (car origin))) (* (- dx) (- y (cdr origin)))))))
              (when (and (> along 0) (<= across (* 3 along)))
                (let ((score (+ along (* 2 across))))
                  (when (or (null best-score) (< score best-score))
                    (setq best place best-score score)))))))
        (if best
            (lispm-comfyui--select (lispm-comfyui-node-id (plist-get best :node)))
          (message "No node that way"))))))

(defun lispm-comfyui--reading-order ()
  "The nodes' places in reading order: by columns, left to right."
  (sort (copy-sequence lispm-comfyui--layout)
        (lambda (a b)
          (let ((ax (round (plist-get a :x) 100)) (bx (round (plist-get b :x) 100)))
            (if (= ax bx) (< (plist-get a :y) (plist-get b :y)) (< ax bx))))))

(defun lispm-comfyui--select-first ()
  "Choose the first node, in reading order."
  (if-let* ((first (car (lispm-comfyui--reading-order))))
      (lispm-comfyui--select (lispm-comfyui-node-id (plist-get first :node)))
    (message "The workflow has no nodes yet: a adds one")))


;;;; Prompting

(defun lispm-comfyui--choose (prompt choices &optional current)
  "Ask PROMPT to choose one of CHOICES, a list of strings or an alist.
Delegates to `lispm-ui-choose' with CURRENT checked."
  (let* ((strings (mapcar (lambda (c) (if (consp c) (car c) c)) choices))
         (current (and current (member current strings) current))
         (chosen (lispm-ui-choose (mapcar (lambda (s) (cons s s)) strings)
                                  current nil
                                  (string-trim-right prompt "[ \t]*:?[ \t]*"))))
    (if chosen (car chosen) (signal 'quit nil))))

(defun lispm-comfyui--read-string (prompt &optional initial default)
  "Ask PROMPT for a string with INITIAL and DEFAULT via `lispm-ui-read-string'."
  (lispm-ui-read-string prompt :initial initial :default default))

(defun lispm-comfyui--read-number (prompt &optional default)
  "Ask PROMPT for a number with optional DEFAULT via `lispm-ui-read-number'."
  (lispm-ui-read-number prompt default))

(provide 'lispm-comfyui-view)
;;; lispm-comfyui-view.el ends here
