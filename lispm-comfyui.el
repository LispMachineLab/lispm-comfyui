;;; lispm-comfyui.el --- ComfyUI's workflows, drawn, edited and run  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-comfyui
;; Version: 0.5.5
;; Package-Requires: ((emacs "30.1") (lispm-ui "0.12.0") (websocket "1.15"))
;; Keywords: multimedia, tools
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

;; ComfyUI (https://github.com/comfyanonymous/ComfyUI) generates images,
;; and video and sound, by workflows: graphs of nodes, a model loaded,
;; a prompt encoded, a sampler run, an image decoded and saved, each
;; node's outputs linked to the next ones' inputs.  M-x lispm-comfyui
;; draws a workflow as ComfyUI's own frontend does, from the server at
;; `lispm-comfyui-url', and edits and runs it from the keyboard: the
;; workflows of the server's library are opened and saved, nodes added,
;; linked, their values set, and the graph run, each node lit while it
;; runs and the images it makes shown in it.
;;
;; The arrow keys go from node to node, the way they point; n and p
;; from item to item of a node, its inputs, outputs and widgets; RET
;; does what the item chosen calls for: a value is set, an input linked
;; from an output, an output to an input.  Each key is also a menu
;; item: C-h m lists them.  The wheel zooms about the pointer; with
;; Shift, or turned sideways, it pans, as dragging the canvas does.
;;
;; With LispM Agent, its agents edit and run the workflow shown, with
;; the tools of lispm-comfyui-tools.el.


;;; Code:

(require 'lispm-kit-commands)
(require 'lispm-ui-ask)
(require 'lispm-comfyui-graph)
(require 'lispm-comfyui-prompt)
(require 'lispm-comfyui-client)
(require 'lispm-comfyui-canvas)
(require 'lispm-comfyui-settings)
(require 'lispm-comfyui-view)
(require 'lispm-comfyui-edit)
(require 'lispm-comfyui-run)
(require 'lispm-comfyui-workflows)
(require 'lispm-comfyui-input)

;;;; The window

;; Each command once: its keys, its menu item and, for the main ones,
;; the words of a button, for an interface showing them as buttons.
(lispm-kit-define-commands lispm-comfyui-mode
  (lispm-comfyui-act :key "RET" :help "Set the value, link the socket, or rename the node")
  (lispm-comfyui-left :key ("<left>" "b" "C-b") :help "Choose the node on the left")
  (lispm-comfyui-right :key ("<right>" "f" "C-f") :help "Choose the node on the right")
  (lispm-comfyui-up :key ("<up>" "M-p") :help "Choose the node above")
  (lispm-comfyui-down :key ("<down>" "M-n") :help "Choose the node below")
  (lispm-comfyui-next-item :key ("n" "C-n") :help "Choose the next item of the node")
  (lispm-comfyui-previous-item :key ("p" "C-p") :help "Choose the previous item of the node")
  (lispm-comfyui-move-left :key "M-<left>" :help "Move the node left")
  (lispm-comfyui-move-right :key "M-<right>" :help "Move the node right")
  (lispm-comfyui-move-up :key "M-<up>" :help "Move the node up")
  (lispm-comfyui-move-down :key "M-<down>" :help "Move the node down")
  (lispm-comfyui-pan-left :key "S-<left>" :help "Look left")
  (lispm-comfyui-pan-right :key "S-<right>" :help "Look right")
  (lispm-comfyui-pan-up :key "S-<up>" :help "Look up")
  (lispm-comfyui-pan-down :key "S-<down>" :help "Look down")
  (lispm-comfyui-mouse-down :key "<down-mouse-1>")
  (lispm-comfyui-mouse-double :key "<double-down-mouse-1>")
  (ignore :key ("<mouse-1>" "<double-mouse-1>" "<drag-mouse-1>"))
  (lispm-comfyui-wheel-up :key ("S-<wheel-up>" "S-<mouse-4>"))
  (lispm-comfyui-wheel-down :key ("S-<wheel-down>" "S-<mouse-5>"))
  (lispm-comfyui-wheel-left :key ("<wheel-left>" "<mouse-6>"))
  (lispm-comfyui-wheel-right :key ("<wheel-right>" "<mouse-7>"))
  (lispm-comfyui-wheel-zoom :key ("<wheel-up>" "<wheel-down>" "<mouse-4>" "<mouse-5>"
                                 "C-<wheel-up>" "C-<wheel-down>" "C-<mouse-4>" "C-<mouse-5>"))
  (lispm-comfyui-pinch :key "<pinch>")
  :menu "Workflow"
  (lispm-comfyui-new :key "N" :help "Start a new workflow"
                     :label "New Workflow" :button "New Workflow")
  (lispm-comfyui-open :key "o" :help "Open a workflow of the server's library"
                      :label "Open…" :button "Open")
  (lispm-comfyui-open-file :key "O" :help "Open a workflow file" :label "Open File…")
  "---"
  (lispm-comfyui-save :key ("s" "C-x C-s") :help "Save the workflow in the server's library"
                      :label "Save" :button "Save")
  (lispm-comfyui-save-as :key ("S" "C-x C-w") :help "Save the workflow under another name"
                         :label "Save As…")
  "---"
  (lispm-comfyui-run :key ("r" "C-c C-c") :help "Run the workflow on the server"
                     :label "Run" :button "Run")
  (lispm-comfyui-stop :key ("x" "C-c C-k") :help "Stop the workflow running"
                      :label "Stop" :button "Stop" :enabled (lispm-comfyui--running-p))
  (lispm-comfyui-show-image :key "i" :help "Show the image made in a window" :label "Show Image")
  "---"
  (lispm-comfyui-reload :key "g" :help "Read the server's node types again"
                        :label "Read Node Types Again")
  (lispm-comfyui-settings :key "," :help "The ComfyUI server, the colours, the font"
                          :label "Settings…" :button "Settings")
  :menu "Edit"
  (lispm-comfyui-undo :key ("u" "C-/" "C-_" "C-x u") :help "Undo the last change" :label "Undo")
  (lispm-comfyui-redo :key ("U" "C-?" "M-_") :help "Redo the change undone" :label "Redo")
  "---"
  (lispm-comfyui-add-node :key "a" :help "Add a node, linked to the socket chosen"
                          :label "Add Node…" :button "Add Node")
  (lispm-comfyui-edit-value :key "e" :help "Set a value of the node" :label "Set Value…"
                            :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-connect :key "c" :help "Link the socket chosen" :label "Link…"
                         :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-disconnect :key "k" :help "Unlink the socket chosen" :label "Unlink"
                            :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-rename-node :key "t" :help "Give the node a title" :label "Rename Node…"
                             :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-duplicate-node :key "D" :help "Copy the node" :label "Duplicate Node"
                                :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-bypass :key "B" :help "Bypass the node, or no longer" :label "Bypass Node"
                        :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-mute :key "M" :help "Mute the node, or no longer" :label "Mute Node"
                      :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-delete-node :key ("d" "<delete>" "<deletechar>") :help "Delete the node"
                             :label "Delete Node" :enabled (lispm-comfyui--chosen-p))
  :menu "Subgraph"
  (lispm-comfyui-enter-subgraph :key ("C-M-d" ">") :help "Show the inside of the subgraph's node"
                                :label "Enter Subgraph" :enabled (lispm-comfyui--subgraph-node-p))
  (lispm-comfyui-leave-subgraph :key ("C-M-u" "<" "^") :help "Show what the subgraph is inside"
                                :label "Leave Subgraph" :enabled lispm-comfyui--path)
  "---"
  (lispm-comfyui-mark :key "m" :help "Mark the node, or no longer" :label "Mark Node"
                      :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-unmark-all :key "M-m" :help "Mark no node" :label "Unmark All"
                            :enabled lispm-comfyui--marked)
  (lispm-comfyui-make-subgraph :key "G" :help "Make a subgraph of the nodes marked"
                               :label "Make Subgraph…" :enabled (lispm-comfyui--chosen-p))
  (lispm-comfyui-unpack-subgraph :key "X" :help "Put the nodes inside the subgraph in its place"
                                 :label "Unpack Subgraph" :enabled (lispm-comfyui--subgraph-node-p))
  :menu "View"
  (lispm-comfyui-show-workflows :key "w" :help "Go to the workflows on the left"
                                :label "Show Workflows")
  (lispm-comfyui-go-to-node :key ("j" "/") :help "Go to a node by its title" :label "Go to Node…")
  (lispm-comfyui-next-node :key "TAB" :help "Choose the next node" :label "Next Node")
  (lispm-comfyui-previous-node :key "<backtab>" :help "Choose the previous node" :label "Previous Node")
  "---"
  (lispm-comfyui-zoom-in :key ("+" "=") :help "Draw larger" :label "Zoom In")
  (lispm-comfyui-zoom-out :key "-" :help "Draw smaller" :label "Zoom Out")
  (lispm-comfyui-fit :key ("0" "z") :help "Show the whole workflow" :label "Show All")
  (lispm-comfyui-show-selected :key "." :help "Show the node chosen in the middle"
                               :label "Show Chosen Node"))

(define-derived-mode lispm-comfyui-mode special-mode "ComfyUI"
  "A ComfyUI workflow, drawn as ComfyUI's frontend draws it.
The arrow keys go from node to node; n and p from item to item of the
node chosen, its inputs, outputs and widgets; RET does what the item
calls for.  The wheel zooms about the pointer; Shift-wheel and sideways
wheel turns pan the canvas, as dragging it does.
w goes to the workflows on the left, and back.
\\{lispm-comfyui-mode-map}"
  (let ((graph (lispm-comfyui-graph-create)))
    (setq-local lispm-comfyui--root graph
                lispm-comfyui--graph graph))
  (setq buffer-read-only t
        truncate-lines t
        cursor-type nil)
  (setq-local cursor-in-non-selected-windows nil
              line-spacing nil
              auto-hscroll-mode nil
              scroll-margin 0
              auto-window-vscroll nil
              global-hl-line-mode nil
              vertical-scroll-bar nil
              horizontal-scroll-bar nil
              left-fringe-width 0
              right-fringe-width 0
              header-line-format '(:eval (lispm-comfyui--header))
              revert-buffer-function #'lispm-comfyui-reload
              mwheel-scroll-up-function #'lispm-comfyui-wheel-down
              mwheel-scroll-down-function #'lispm-comfyui-wheel-up
              mwheel-scroll-left-function #'lispm-comfyui-wheel-right
              mwheel-scroll-right-function #'lispm-comfyui-wheel-left)
  ;; The canvas owns wheel events even when precise text scrolling is on.
  (setq-local minor-mode-overriding-map-alist
              (cons (cons 'pixel-scroll-precision-mode lispm-comfyui-mode-map)
                    minor-mode-overriding-map-alist))
  (add-hook 'window-size-change-functions #'lispm-comfyui--window-changed nil t)
  (add-hook 'window-buffer-change-functions #'lispm-comfyui--window-changed nil t)
  (add-hook 'kill-buffer-query-functions #'lispm-comfyui--may-kill nil t)
  (add-hook 'kill-buffer-hook #'lispm-comfyui--cancel-timer nil t)
  (unless (lispm-comfyui-cached-types) (lispm-comfyui--load-types)))

(defun lispm-comfyui--cancel-timer ()
  "Cancel this workflow's redraw timer when the buffer goes."
  (when lispm-comfyui--timer
    (cancel-timer lispm-comfyui--timer)
    (setq lispm-comfyui--timer nil)))

(defun lispm-comfyui--may-kill ()
  "Non-nil if this buffer may go: its workflow saved, or let go."
  (or (not lispm-comfyui--modified)
      (null (lispm-comfyui-graph-nodes lispm-comfyui--root))
      (lispm-ui-confirm
       (format "The workflow %s changed since it was saved; close it anyway?"
               (or lispm-comfyui--name "Untitled"))
       nil "Close")))

;;;###autoload
(defun lispm-comfyui ()
  "Show ComfyUI's workflows: the one last shown, or a new one."
  (interactive)
  (when (and (derived-mode-p 'lispm-comfyui-workflows-mode)
             (window-live-p lispm-comfyui--workflows-main))
    (select-window lispm-comfyui--workflows-main))
  (if-let* ((buffer (car (lispm-comfyui--canvas-buffers))))
      (progn (pop-to-buffer-same-window buffer)
             (lispm-comfyui--workflows-ensure t)
             (lispm-comfyui--draw))
    (lispm-comfyui-new)))

(provide 'lispm-comfyui)

;; LispM's agents get their tools once LispM's tools are there.
(with-eval-after-load 'lispm-tools
  (require 'lispm-comfyui-tools))
;;; lispm-comfyui.el ends here
