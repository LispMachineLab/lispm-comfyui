;;; lispm-comfyui-input.el --- Keyboard navigation, mouse dragging, and wheel/pinch input  -*- lexical-binding: t; -*-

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

;; Node-to-node keyboard navigation, panning, zooming, mouse
;; hit-testing/dragging, and scroll-wheel/pinch gesture handlers.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-comfyui-graph)
(require 'lispm-comfyui-client)
(require 'lispm-comfyui-canvas)
(require 'lispm-comfyui-view)
(require 'lispm-comfyui-edit)
(require 'lispm-comfyui-workflows)

;;;; Going about

(defun lispm-comfyui-left () "Choose the node on the left." (interactive) (lispm-comfyui--towards -1 0))
(defun lispm-comfyui-right () "Choose the node on the right." (interactive) (lispm-comfyui--towards 1 0))
(defun lispm-comfyui-up () "Choose the node above." (interactive) (lispm-comfyui--towards 0 -1))
(defun lispm-comfyui-down () "Choose the node below." (interactive) (lispm-comfyui--towards 0 1))

(defun lispm-comfyui--next-node (step)
  "Choose the node STEP nodes on, in reading order."
  (let* ((order (lispm-comfyui--reading-order))
         (position (or (seq-position order lispm-comfyui--selected
                                     (lambda (place id)
                                       (equal (lispm-comfyui-node-id (plist-get place :node)) id)))
                       (if (> step 0) -1 0))))
    (when order
      (lispm-comfyui--select (lispm-comfyui-node-id
                              (plist-get (nth (mod (+ position step) (length order)) order) :node))))))

(defun lispm-comfyui-next-node () "Choose the next node." (interactive) (lispm-comfyui--next-node 1))
(defun lispm-comfyui-previous-node () "Choose the previous node." (interactive) (lispm-comfyui--next-node -1))

(defun lispm-comfyui--next-item (step)
  "Choose the item STEP items on of the node chosen."
  (let* ((place (or (and lispm-comfyui--selected
                         (lispm-comfyui-canvas-place lispm-comfyui--layout lispm-comfyui--selected))
                    (progn (lispm-comfyui--select-first)
                           (lispm-comfyui-canvas-place lispm-comfyui--layout lispm-comfyui--selected))))
         (count (length (plist-get place :items))))
    (when (> count 0)
      (setq lispm-comfyui--focus (mod (+ lispm-comfyui--focus step) count))
      (lispm-comfyui--draw))))

(defun lispm-comfyui-next-item () "Choose the next item of the node." (interactive) (lispm-comfyui--next-item 1))
(defun lispm-comfyui-previous-item () "Choose the previous item of the node." (interactive) (lispm-comfyui--next-item -1))

(defun lispm-comfyui-go-to-node ()
  "Choose a node asked for by its number or title."
  (interactive)
  (let* ((types (lispm-comfyui--types))
         (candidates (mapcar (lambda (node)
                               (cons (format "#%s %s" (lispm-comfyui-node-id node)
                                             (lispm-comfyui-node-name node types))
                                     (lispm-comfyui-node-id node)))
                             (lispm-comfyui-graph-nodes lispm-comfyui--graph))))
    (unless candidates (user-error "The workflow has no nodes"))
    (lispm-comfyui--select (cdr (assoc (lispm-comfyui--choose "Go to node: " candidates) candidates)))))

(defun lispm-comfyui--pan (dx dy)
  "Move the view by DX DY of the window's size."
  (pcase-let ((`(,x ,y ,scale) lispm-comfyui--view)
              (`(,width . ,height) (lispm-comfyui--view-size)))
    (setq lispm-comfyui--view (list (+ x (* dx width)) (+ y (* dy height)) scale))
    (lispm-comfyui--draw)))

(defun lispm-comfyui-pan-left () "Look left." (interactive) (lispm-comfyui--pan -0.25 0))
(defun lispm-comfyui-pan-right () "Look right." (interactive) (lispm-comfyui--pan 0.25 0))
(defun lispm-comfyui-pan-up () "Look up." (interactive) (lispm-comfyui--pan 0 -0.25))
(defun lispm-comfyui-pan-down () "Look down." (interactive) (lispm-comfyui--pan 0 0.25))

(defun lispm-comfyui-zoom-in () "Draw larger." (interactive)
       (lispm-comfyui--set-scale (* 1.2 (nth 2 lispm-comfyui--view))) (lispm-comfyui--draw))
(defun lispm-comfyui-zoom-out () "Draw smaller." (interactive)
       (lispm-comfyui--set-scale (/ (nth 2 lispm-comfyui--view) 1.2)) (lispm-comfyui--draw))

(defun lispm-comfyui-fit ()
  "Show the whole workflow."
  (interactive)
  (lispm-comfyui--fit)
  (lispm-comfyui--draw))

(defun lispm-comfyui-show-selected ()
  "Show the node chosen in the middle of the window."
  (interactive)
  (when-let* ((place (and lispm-comfyui--selected
                          (lispm-comfyui-canvas-place lispm-comfyui--layout lispm-comfyui--selected))))
    (pcase-let ((`(,x . ,y) (lispm-comfyui--centre place))
                (`(,width . ,height) (lispm-comfyui--view-size)))
      (setq lispm-comfyui--view (list (- x (/ width 2)) (- y (/ height 2)) (nth 2 lispm-comfyui--view)))
      (lispm-comfyui--draw))))

;;;; The mouse

(defun lispm-comfyui--event-point (event)
  "Where EVENT is, as a point of the canvas, (X . Y), or nil."
  (let ((position (posn-x-y (event-start event))))
    (and position (lispm-comfyui--canvas-point position))))

(defun lispm-comfyui--empty-action-at (window position)
  "The empty workflow's action at pixel POSITION in WINDOW, or nil."
  (when (and position
             (null (lispm-comfyui-graph-nodes lispm-comfyui--graph))
             (lispm-comfyui-cached-types))
    (let ((size (or lispm-comfyui--drawn-size
                    (and (window-live-p window)
                         (cons (max 50 (window-body-width window t))
                               (max 50 (1- (window-body-height window t)))))
                    '(800 . 600))))
      (lispm-comfyui-canvas-empty-hit (car size) (cdr size) (car position) (cdr position)))))

(defun lispm-comfyui-mouse-down (event)
  "Choose what EVENT is on; drag a node to move it, or the canvas to look about."
  (interactive "e")
  (let* ((window (posn-window (event-start event)))
         (start (posn-x-y (event-start event)))
         (empty-action (lispm-comfyui--empty-action-at window start))
         (point (lispm-comfyui--event-point event))
         (hit (and point (lispm-comfyui-canvas-hit lispm-comfyui--layout (car point) (cdr point))))
         (node (and hit (or (lispm-comfyui-node lispm-comfyui--graph (car hit))
                            (seq-find (lambda (node) (eql (lispm-comfyui-node-id node) (car hit)))
                                      (lispm-comfyui--io-nodes)))))
         (origin (and node (cons (lispm-comfyui-node-x node) (lispm-comfyui-node-y node))))
         (view lispm-comfyui--view)
         (selected (car hit))
         (focus (or (cdr hit) 0))
         (moved nil) (last nil))
    (when (window-live-p window)
      (select-window window))
    (unless (and (equal lispm-comfyui--selected selected) (eql lispm-comfyui--focus focus))
      (setq lispm-comfyui--selected selected lispm-comfyui--focus focus)
      (lispm-comfyui--draw))
    (track-mouse
      (while (progn (setq last (read-event)) (mouse-movement-p last))
        (let ((more t))
          (while (and more (input-pending-p))
            (let ((next (read-event)))
              (if (mouse-movement-p next)
                  (setq last next)
                (push next unread-command-events)
                (setq more nil)))))
        (when-let* ((position (posn-x-y (event-start last))))
          (let ((dx (/ (- (car position) (car start)) (nth 2 view)))
                (dy (/ (- (cdr position) (cdr start)) (nth 2 view))))
            (when (or moved (> (+ (abs dx) (abs dy)) 3))
              (unless (or moved (null node)) (lispm-comfyui--remember))
              (setq moved t)
              (if node
                  (progn
                    (if (lispm-comfyui--io-p node)
                        (lispm-comfyui--place-io node (round (+ (car origin) dx)) (round (+ (cdr origin) dy)))
                      (setf (lispm-comfyui-node-x node) (round (+ (car origin) dx))
                            (lispm-comfyui-node-y node) (round (+ (cdr origin) dy))))
                    (setq lispm-comfyui--modified t)
                    (lispm-comfyui--relayout-node node))
                (setq lispm-comfyui--view (list (- (car view) dx) (- (cadr view) dy) (nth 2 view))))
              (lispm-comfyui--draw)
              (redisplay))))))
    (if (memq (event-basic-type last) '(mouse-1))
        (when (and empty-action (not moved))
          (let ((lispm-ui-in-gui-action t))
            (pcase empty-action
              ('add-node (call-interactively #'lispm-comfyui-add-node))
              ('open (call-interactively #'lispm-comfyui-open)))))
      (push last unread-command-events))))

(defun lispm-comfyui-mouse-double (event)
  "Do what the item EVENT is on calls for, as RET does.
On empty canvas, add a node."
  (interactive "e")
  (let* ((point (lispm-comfyui--event-point event))
         (hit (and point (lispm-comfyui-canvas-hit lispm-comfyui--layout (car point) (cdr point)))))
    (if hit
        (progn
          (setq lispm-comfyui--selected (car hit) lispm-comfyui--focus (cdr hit))
          (lispm-comfyui--draw)
          (lispm-comfyui-act))
      (let ((lispm-ui-in-gui-action t))
        (call-interactively #'lispm-comfyui-add-node)))))

(defun lispm-comfyui--wheel-buffer (event)
  "The buffer under wheel EVENT, or this buffer for a numeric amount."
  (let ((window (and (consp event) (posn-window (event-start event)))))
    (if (window-live-p window) (window-buffer window) (current-buffer))))

(defun lispm-comfyui--wheel (dx dy &optional event)
  "Scroll the view under EVENT by DX DY lines' worth.
Without EVENT, scroll this buffer's view."
  (with-current-buffer (lispm-comfyui--wheel-buffer event)
    (pcase-let ((`(,x ,y ,scale) lispm-comfyui--view))
      (setq lispm-comfyui--view (list (+ x (/ (* dx 40) scale)) (+ y (/ (* dy 40) scale)) scale))
      (lispm-comfyui--draw-soon))))

(defun lispm-comfyui--wheel-amount (amount &optional horizontal)
  "The lines turned by AMOUNT, a wheel event or a number of lines.
For a precise touchpad event, forty pixels count as one line, as
`lispm-comfyui--wheel' pans them.  HORIZONTAL uses its sideways delta.
Repeated events' click counts do not accelerate the movement."
  (let* ((delta (and (consp amount) (nth 4 amount)))
         (pixels (and (consp delta) (if horizontal (car delta) (cdr delta)))))
    (cond ((numberp amount) (abs amount))
          ((numberp pixels) (/ (abs pixels) 40.0))
          ((consp amount) (event-line-count amount))
          (t 1))))

(defun lispm-comfyui-wheel-up (&optional amount)
  "Look up by AMOUNT, a Shift-wheel event or a number of lines."
  (interactive "e")
  (lispm-comfyui--wheel 0 (- (lispm-comfyui--wheel-amount amount)) amount))

(defun lispm-comfyui-wheel-down (&optional amount)
  "Look down by AMOUNT, a Shift-wheel event or a number of lines."
  (interactive "e")
  (lispm-comfyui--wheel 0 (lispm-comfyui--wheel-amount amount) amount))

(defun lispm-comfyui-wheel-left (&optional amount)
  "Look left by AMOUNT, a sideways wheel event or a number of lines."
  (interactive "e")
  (lispm-comfyui--wheel (- (lispm-comfyui--wheel-amount amount t)) 0 amount))

(defun lispm-comfyui-wheel-right (&optional amount)
  "Look right by AMOUNT, a sideways wheel event or a number of lines."
  (interactive "e")
  (lispm-comfyui--wheel (lispm-comfyui--wheel-amount amount t) 0 amount))

(defun lispm-comfyui-wheel-zoom (event)
  "Zoom about where EVENT, a vertical wheel's turn, is.
Its line count, or precise touchpad delta, sets how far to zoom."
  (interactive "e")
  (with-current-buffer (lispm-comfyui--wheel-buffer event)
    (let ((point (lispm-comfyui--event-point event))
          (amount (lispm-comfyui--wheel-amount event)))
      (lispm-comfyui--set-scale (* (nth 2 lispm-comfyui--view)
                                   (expt 1.1 (if (memq (event-basic-type event) '(wheel-up mouse-4))
                                                 amount (- amount))))
                                point)
      (lispm-comfyui--draw-soon))))

(defun lispm-comfyui-pinch (event)
  "Zoom as EVENT, a pinch of a touchpad, says."
  (interactive "e")
  (let ((scale (nth 4 event)))
    (when (numberp scale)
      (lispm-comfyui--set-scale (* (nth 2 lispm-comfyui--view) (if (> scale 1) 1.04 (/ 1 1.04)))
                                (lispm-comfyui--event-point event))
      (lispm-comfyui--draw-soon))))

(provide 'lispm-comfyui-input)
;;; lispm-comfyui-input.el ends here
