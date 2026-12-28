;;; lispm-comfyui-subgraph.el --- ComfyUI subgraph definitions, conversion, and unpacking  -*- lexical-binding: t; -*-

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

;; Subgraph definitions, IO nodes, promoted widgets, instance
;; alignment, proxy-widget migration, and subgraph conversion/unpacking.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-comfyui-types)
(require 'lispm-comfyui-graph-model)

;;;; Subgraphs

(defun lispm-comfyui-subgraph-io-node (subgraph which)
  "A node standing for SUBGRAPH's inputs, WHICH being `input', or outputs.
Inside SUBGRAPH, links from it carry the subgraph's inputs, links to
it its outputs: its inputs' slots are its outputs, and the other way
round.  It is no node of the graph, only drawn and linked to."
  (let* ((input (eq which 'input))
         (saved (if input (lispm-comfyui-subgraph-input-node subgraph)
                  (lispm-comfyui-subgraph-output-node subgraph)))
         (bounding (lispm-comfyui--field saved 'bounding))
         (slots (if input (lispm-comfyui-subgraph-inputs subgraph)
                  (lispm-comfyui-subgraph-outputs subgraph))))
    (lispm-comfyui-node-create
     :id (if input lispm-comfyui-input-node lispm-comfyui-output-node)
     :type (if input "Subgraph Inputs" "Subgraph Outputs")
     :title (if input "Inputs" "Outputs")
     :x (if (vectorp bounding) (aref bounding 0) 0)
     :y (+ 30 (if (vectorp bounding) (aref bounding 1) 0))
     :width 160
     :inputs (unless input slots)
     :outputs (when input slots)
     :values nil)))

(defun lispm-comfyui--unique-name (name names)
  "NAME, or NAME followed by _1, _2 and so on, the first not among NAMES."
  (if (not (member name names)) name
    (cl-loop for n from 1
             for candidate = (format "%s_%d" name n)
             unless (member candidate names) return candidate)))

(defun lispm-comfyui--promoted-p (subgraph index)
  "Non-nil if SUBGRAPH's input INDEX stands for a widget inside.
As ComfyUI's frontend makes it: linked to an input that is a widget's."
  (let ((inside (lispm-comfyui-subgraph-graph subgraph)))
    (seq-find (lambda (link)
                (and (eql (lispm-comfyui-link-from link) lispm-comfyui-input-node)
                     (eql (lispm-comfyui-link-from-slot link) index)
                     (when-let* ((node (lispm-comfyui-node inside (lispm-comfyui-link-to link)))
                                 (slot (nth (lispm-comfyui-link-to-slot link) (lispm-comfyui-node-inputs node))))
                       (lispm-comfyui-slot-widget slot))))
              (lispm-comfyui-graph-links inside))))

(defun lispm-comfyui--inner-widget (subgraph index types)
  "The widget inside SUBGRAPH its input INDEX stands for, or nil.
Returns (NODE . WIDGET), WIDGET as `lispm-comfyui-widgets' makes them:
that of the first input it is linked to that is a widget's, as
ComfyUI's frontend shows it on the subgraph's nodes.  TYPES has the
subgraphs' types, see `lispm-comfyui-graph-types'."
  (let ((inside (lispm-comfyui-subgraph-graph subgraph)))
    (cl-loop for link in (lispm-comfyui-graph-links inside)
             when (and (eql (lispm-comfyui-link-from link) lispm-comfyui-input-node)
                       (eql (lispm-comfyui-link-from-slot link) index))
             thereis
             (let* ((node (lispm-comfyui-node inside (lispm-comfyui-link-to link)))
                    (slot (and node (nth (lispm-comfyui-link-to-slot link)
                                         (lispm-comfyui-node-inputs node))))
                    (name (and slot (lispm-comfyui-slot-widget slot))))
               (when-let* ((widget (and name (seq-find (lambda (widget)
                                                         (equal (plist-get widget :name) name))
                                                       (lispm-comfyui-node-widgets node types)))))
                 (cons node widget))))))

(defun lispm-comfyui--promoted-spec (node widget types)
  "The specification of an input standing for WIDGET of NODE, of TYPES.
As WIDGET's, its value then the default, with no control: a subgraph's
node holds a single value for it."
  (let* ((spec (plist-get widget :spec))
         (type (if (eq (plist-get widget :kind) 'dynamic)
                   (vconcat (lispm-comfyui-widget-choices spec))
                 (lispm-comfyui-spec-type spec)))
         (value (lispm-comfyui-widget-value widget (lispm-comfyui-node-value-list node types))))
    (vector type (append (list (cons 'default value) (cons 'control_after_generate :false))
                         (seq-remove (lambda (entry)
                                       (memq (car entry) '(default control_after_generate forceInput)))
                                     (lispm-comfyui-spec-options spec))))))

(defun lispm-comfyui--subgraph-definition (subgraph types)
  "A node type's definition, as /object_info has them, for SUBGRAPH's nodes.
Its inputs are SUBGRAPH's, those standing for widgets inside widgets
of theirs; its outputs SUBGRAPH's.  `lispm-subgraph' holds SUBGRAPH."
  (let ((inputs (lispm-comfyui-subgraph-inputs subgraph))
        (outputs (lispm-comfyui-subgraph-outputs subgraph)))
    `((input . ((required
                 . ,(cl-loop for slot in inputs
                             for index from 0
                             collect (cons (intern (lispm-comfyui-slot-name slot))
                                           (if-let* ((found (lispm-comfyui--inner-widget
                                                             subgraph index types)))
                                               (lispm-comfyui--promoted-spec (car found) (cdr found) types)
                                             (vector (lispm-comfyui-slot-type slot))))))))
      (input_order . ((required . ,(vconcat (mapcar #'lispm-comfyui-slot-name inputs)))))
      (output . ,(vconcat (mapcar #'lispm-comfyui-slot-type outputs)))
      (output_name . ,(vconcat (mapcar #'lispm-comfyui-slot-name outputs)))
      (output_is_list . [])
      (name . ,(lispm-comfyui-subgraph-id subgraph))
      (display_name . ,(lispm-comfyui-subgraph-name subgraph))
      (category . "subgraph")
      (description . "")
      (lispm-subgraph . ,subgraph))))

(defun lispm-comfyui-graph-types (graph types)
  "TYPES, the server's node types, with the types of GRAPH's subgraphs' nodes.
The table is TYPES itself when GRAPH's workflow has no subgraphs."
  (let ((subgraphs (lispm-comfyui-graph-subgraphs (lispm-comfyui-graph-top graph))))
    (if (null subgraphs)
        types
      (let ((merged (copy-hash-table types)))
        (cl-labels ((define (subgraph seen)
                      (unless (or (gethash (lispm-comfyui-subgraph-id subgraph) merged)
                                  (memq subgraph seen))
                        ;; Those inside first, whose widgets it may show.
                        (dolist (node (lispm-comfyui-graph-nodes (lispm-comfyui-subgraph-graph subgraph)))
                          (when-let* ((inner (lispm-comfyui-node-subgraph graph node)))
                            (define inner (cons subgraph seen))))
                        (puthash (lispm-comfyui-subgraph-id subgraph)
                                 (lispm-comfyui--subgraph-definition subgraph merged)
                                 merged))))
          (dolist (subgraph subgraphs) (define subgraph nil)))
        merged))))

(defun lispm-comfyui--graphs (graph)
  "GRAPH's workflow and the insides of its subgraphs."
  (let ((top (lispm-comfyui-graph-top graph)))
    (cons top (mapcar #'lispm-comfyui-subgraph-graph (lispm-comfyui-graph-subgraphs top)))))

(defun lispm-comfyui--align-instance (graph node subgraph types)
  "Make NODE, of GRAPH, have SUBGRAPH's inputs and outputs, in their order.
Links and values follow inputs by name; an input or output SUBGRAPH no
longer has goes, with its links.  Given TYPES, with the subgraphs'
types, the inputs standing for widgets inside are marked so, and those
holding no value hold the widget's."
  (let ((id (lispm-comfyui-node-id node))
        (old-inputs (lispm-comfyui-node-inputs node))
        (old-outputs (lispm-comfyui-node-outputs node))
        (named (lambda (slots name)
                 (seq-find (lambda (slot) (equal (lispm-comfyui-slot-name slot) name)) slots))))
    (let ((inputs (mapcar (lambda (slot)
                            (let ((old (funcall named old-inputs (lispm-comfyui-slot-name slot))))
                              (lispm-comfyui-slot-create
                               :name (lispm-comfyui-slot-name slot) :type (lispm-comfyui-slot-type slot)
                               :widget (and old (lispm-comfyui-slot-widget old))
                               :extra (and old (lispm-comfyui-slot-extra old)))))
                          (lispm-comfyui-subgraph-inputs subgraph)))
          (outputs (mapcar (lambda (slot)
                             (let ((old (funcall named old-outputs (lispm-comfyui-slot-name slot))))
                               (lispm-comfyui-slot-create
                                :name (lispm-comfyui-slot-name slot) :type (lispm-comfyui-slot-type slot)
                                :extra (and old (lispm-comfyui-slot-extra old)))))
                           (lispm-comfyui-subgraph-outputs subgraph))))
      (dolist (link (copy-sequence (lispm-comfyui-graph-links graph)))
        (let ((index
               (cond ((equal (lispm-comfyui-link-to link) id)
                      (let ((old (nth (lispm-comfyui-link-to-slot link) old-inputs)))
                        (or (and old (seq-position inputs (lispm-comfyui-slot-name old)
                                                   (lambda (slot name)
                                                     (equal (lispm-comfyui-slot-name slot) name))))
                            :gone)))
                     ((equal (lispm-comfyui-link-from link) id)
                      (let ((old (nth (lispm-comfyui-link-from-slot link) old-outputs)))
                        (or (and old (seq-position outputs (lispm-comfyui-slot-name old)
                                                   (lambda (slot name)
                                                     (equal (lispm-comfyui-slot-name slot) name))))
                            :gone))))))
          (cond ((eq index :gone)
                 (setf (lispm-comfyui-graph-links graph) (delq link (lispm-comfyui-graph-links graph))))
                ((null index))
                ((equal (lispm-comfyui-link-to link) id) (setf (lispm-comfyui-link-to-slot link) index))
                (t (setf (lispm-comfyui-link-from-slot link) index)))))
      (when types
        (cl-loop for slot in inputs
                 for index from 0
                 for found = (lispm-comfyui--inner-widget subgraph index types)
                 do (setf (lispm-comfyui-slot-widget slot)
                          (and (lispm-comfyui--promoted-p subgraph index)
                               (lispm-comfyui-slot-name slot)))
                 when (and found (eq (car-safe (lispm-comfyui-node-values node)) :promoted)
                           (not (assoc (lispm-comfyui-slot-name slot)
                                       (cdr (lispm-comfyui-node-values node)))))
                 do (nconc (lispm-comfyui-node-values node)
                           (list (cons (lispm-comfyui-slot-name slot)
                                       (lispm-comfyui-widget-value
                                        (cdr found)
                                        (lispm-comfyui-node-value-list (car found) types)))))))
      (setf (lispm-comfyui-node-inputs node) inputs
            (lispm-comfyui-node-outputs node) outputs))))

(defun lispm-comfyui-align-instances (graph &optional types)
  "Make each subgraph's node of GRAPH's workflow have its subgraph's slots.
See `lispm-comfyui--align-instance'; TYPES are the server's node types."
  (let* ((top (lispm-comfyui-graph-top graph))
         (merged (and types (lispm-comfyui-graph-types top types))))
    (dolist (inside (lispm-comfyui--graphs top))
      (dolist (node (lispm-comfyui-graph-nodes inside))
        (when-let* ((subgraph (lispm-comfyui-node-subgraph top node)))
          (lispm-comfyui--align-instance inside node subgraph merged))))))

(defun lispm-comfyui--add-link (graph from from-slot to to-slot type)
  "Link output FROM-SLOT of the node numbered FROM to input TO-SLOT of TO.
In GRAPH, unchecked, replacing the link into that input; return it."
  (setf (lispm-comfyui-graph-links graph)
        (seq-remove (lambda (link) (and (equal (lispm-comfyui-link-to link) to)
                                        (equal (lispm-comfyui-link-to-slot link) to-slot)))
                    (lispm-comfyui-graph-links graph)))
  (let ((link (lispm-comfyui-link-create :id (lispm-comfyui--new-link-id graph)
                                         :from from :from-slot from-slot
                                         :to to :to-slot to-slot :type type)))
    (setf (lispm-comfyui-graph-links graph) (append (lispm-comfyui-graph-links graph) (list link)))
    link))

(defun lispm-comfyui-subgraph-add-slot (graph subgraph which name type)
  "Give SUBGRAPH, of GRAPH's workflow, a new input, WHICH `input', or output.
Named NAME, or NAME_1 and so on if taken, of TYPE; return its index.
Its nodes get it too."
  (let* ((input (eq which 'input))
         (slots (if input (lispm-comfyui-subgraph-inputs subgraph)
                  (lispm-comfyui-subgraph-outputs subgraph)))
         (slot (lispm-comfyui-slot-create
                :name (lispm-comfyui--unique-name name (mapcar #'lispm-comfyui-slot-name slots))
                :type type :extra `((id . ,(lispm-comfyui-uuid))))))
    (if input
        (setf (lispm-comfyui-subgraph-inputs subgraph) (append slots (list slot)))
      (setf (lispm-comfyui-subgraph-outputs subgraph) (append slots (list slot))))
    (lispm-comfyui-align-instances graph)
    (length slots)))

(defun lispm-comfyui-subgraph-remove-slot (graph subgraph which index)
  "Take input INDEX, WHICH `input', or output INDEX from SUBGRAPH.
With its links inside, and those of SUBGRAPH's nodes, in GRAPH's workflow."
  (let* ((input (eq which 'input))
         (inside (lispm-comfyui-subgraph-graph subgraph))
         (io (if input lispm-comfyui-input-node lispm-comfyui-output-node)))
    (setf (lispm-comfyui-graph-links inside)
          (seq-remove (lambda (link)
                        (if input
                            (and (eql (lispm-comfyui-link-from link) io)
                                 (eql (lispm-comfyui-link-from-slot link) index))
                          (and (eql (lispm-comfyui-link-to link) io)
                               (eql (lispm-comfyui-link-to-slot link) index))))
                      (lispm-comfyui-graph-links inside)))
    (dolist (link (lispm-comfyui-graph-links inside))
      (if input
          (when (and (eql (lispm-comfyui-link-from link) io)
                     (> (lispm-comfyui-link-from-slot link) index))
            (cl-decf (lispm-comfyui-link-from-slot link)))
        (when (and (eql (lispm-comfyui-link-to link) io)
                   (> (lispm-comfyui-link-to-slot link) index))
          (cl-decf (lispm-comfyui-link-to-slot link)))))
    (if input
        (setf (lispm-comfyui-subgraph-inputs subgraph)
              (append (seq-take (lispm-comfyui-subgraph-inputs subgraph) index)
                      (nthcdr (1+ index) (lispm-comfyui-subgraph-inputs subgraph))))
      (setf (lispm-comfyui-subgraph-outputs subgraph)
            (append (seq-take (lispm-comfyui-subgraph-outputs subgraph) index)
                    (nthcdr (1+ index) (lispm-comfyui-subgraph-outputs subgraph)))))
    (lispm-comfyui-align-instances graph)))

(defun lispm-comfyui-subgraph-rename-slot (graph subgraph which index name)
  "Name SUBGRAPH's input INDEX, WHICH `input', or output INDEX, NAME.
Its nodes in GRAPH's workflow keep their links and values for it."
  (let* ((input (eq which 'input))
         (slot (nth index (if input (lispm-comfyui-subgraph-inputs subgraph)
                            (lispm-comfyui-subgraph-outputs subgraph))))
         (old (lispm-comfyui-slot-name slot))
         (top (lispm-comfyui-graph-top graph))
         (name (lispm-comfyui--unique-name
                name (remove old (mapcar #'lispm-comfyui-slot-name
                                         (if input (lispm-comfyui-subgraph-inputs subgraph)
                                           (lispm-comfyui-subgraph-outputs subgraph)))))))
    (setf (lispm-comfyui-slot-name slot) name)
    (dolist (inside (lispm-comfyui--graphs top))
      (dolist (node (lispm-comfyui-graph-nodes inside))
        (when (eq (lispm-comfyui-node-subgraph top node) subgraph)
          (dolist (each (if input (lispm-comfyui-node-inputs node) (lispm-comfyui-node-outputs node)))
            (when (equal (lispm-comfyui-slot-name each) old)
              (setf (lispm-comfyui-slot-name each) name)
              (when (lispm-comfyui-slot-widget each)
                (setf (lispm-comfyui-slot-widget each) name))))
          (when-let* ((cell (and input (eq (car-safe (lispm-comfyui-node-values node)) :promoted)
                                 (assoc old (cdr (lispm-comfyui-node-values node))))))
            (setcar cell name)))))
    name))

(defun lispm-comfyui-migrate-proxy-widgets (graph types)
  "Make the widgets older frontends showed on subgraphs' nodes inputs.
Each entry of a node's proxyWidgets, a widget inside it, takes the
node's value at its place: through the subgraph's input linked to the
widget, or one made for it, as ComfyUI's frontend does.  Entries of
nested subgraphs and previews are let go.  TYPES are the server's."
  (let ((top (lispm-comfyui-graph-top graph)))
    (dolist (inside (lispm-comfyui--graphs top))
      (dolist (node (lispm-comfyui-graph-nodes inside))
        (when (eq (car-safe (lispm-comfyui-node-values node)) :legacy)
          (lispm-comfyui--migrate-node top node types))))
    (lispm-comfyui-align-instances top types)))

(defun lispm-comfyui--migrate-node (top node types)
  "Make NODE's proxyWidgets inputs of its subgraph, in TOP's workflow."
  (let* ((subgraph (lispm-comfyui-node-subgraph top node))
         (properties (alist-get 'properties (lispm-comfyui-node-extra node)))
         (entries (append (lispm-comfyui--field properties 'proxyWidgets) nil))
         (values (cddr (lispm-comfyui-node-values node)))
         ;; The frontend first gives the inputs standing for widgets the
         ;; values in turn, then each entry its own.
         (promoted (copy-sequence (cadr (lispm-comfyui-node-values node)))))
    (cl-loop
     for entry in entries
     for value in (append values (make-list (max 0 (- (length entries) (length values))) :null))
     for source = (and (vectorp entry) (> (length entry) 1) (format "%s" (aref entry 0)))
     for name = (and source (aref entry 1))
     for hole = (lispm-comfyui--hole-p value)
     when (and subgraph (stringp name) (not (string-prefix-p "$$" name))
               (not (string-match-p "\\`[[:space:]]*[0-9]+[[:space:]]*:" name)))
     do
     (let* ((inside (lispm-comfyui-subgraph-graph subgraph))
            (merged (lispm-comfyui-graph-types top types))
            (inner (seq-find (lambda (inner) (equal (format "%s" (lispm-comfyui-node-id inner)) source))
                             (lispm-comfyui-graph-nodes inside)))
            (index (and inner (lispm-comfyui-input-index inner name)))
            (link (and index (lispm-comfyui-input-link inside inner index))))
       (cond
        ((null inner))
        ((and link (eql (lispm-comfyui-link-from link) lispm-comfyui-input-node))
         (unless hole
           (setf (alist-get (lispm-comfyui-slot-name
                             (nth (lispm-comfyui-link-from-slot link) (lispm-comfyui-subgraph-inputs subgraph)))
                            promoted nil nil #'equal)
                 value)))
        (link)
        ((seq-find (lambda (widget) (equal (plist-get widget :name) name))
                   (lispm-comfyui-node-widgets inner merged))
         (let* ((spec (lispm-comfyui--widget-spec inner merged name))
                (slot (lispm-comfyui-subgraph-add-slot top subgraph 'input name
                                                       (lispm-comfyui-socket-type spec)))
                (input-name (lispm-comfyui-slot-name (nth slot (lispm-comfyui-subgraph-inputs subgraph)))))
           (lispm-comfyui--add-link inside lispm-comfyui-input-node slot
                                    (lispm-comfyui-node-id inner)
                                    (lispm-comfyui-ensure-input inner merged name)
                                    (lispm-comfyui-socket-type spec))
           (unless hole (setf (alist-get input-name promoted nil nil #'equal) value)))))))
    (setf (alist-get 'properties (lispm-comfyui-node-extra node))
          (lispm-comfyui--without properties '(proxyWidgets)))
    (setf (lispm-comfyui-node-values node) (cons :promoted promoted))))

(defun lispm-comfyui--partition-links (links ids)
  "Partition LINKS relative to node IDS into (INTERNAL INCOMING OUTGOING)."
  (let (internal incoming outgoing)
    (dolist (link links)
      (let ((from-in (member (lispm-comfyui-link-from link) ids))
            (to-in (member (lispm-comfyui-link-to link) ids)))
        (cond ((and from-in to-in) (push link internal))
              (to-in (push link incoming))
              (from-in (push link outgoing)))))
    (list (nreverse internal) (nreverse incoming) (nreverse outgoing))))

(defun lispm-comfyui--register-subgraph-slots (graph top subgraph links which)
  "Add slots for boundary LINKS of WHICH (`input' or `output') to SUBGRAPH.
Return an alist mapping (FROM . FROM-SLOT) to the new slot index."
  (let (keys)
    (dolist (link links keys)
      (let ((key (cons (lispm-comfyui-link-from link) (lispm-comfyui-link-from-slot link))))
        (unless (assoc key keys)
          (let* ((peer (lispm-comfyui-node graph (if (eq which 'input)
                                                     (lispm-comfyui-link-to link)
                                                   (lispm-comfyui-link-from link))))
                 (slot (if (eq which 'input)
                           (nth (lispm-comfyui-link-to-slot link) (lispm-comfyui-node-inputs peer))
                         (nth (lispm-comfyui-link-from-slot link) (lispm-comfyui-node-outputs peer)))))
            (push (cons key (lispm-comfyui-subgraph-add-slot
                             top subgraph which (lispm-comfyui-slot-name slot)
                             (lispm-comfyui-link-type link)))
                  keys)))))))

(defun lispm-comfyui--wire-subgraph-inside (inside incoming outgoing input-keys output-keys)
  "Wire boundary links inside INSIDE for INCOMING and OUTGOING links."
  (dolist (link incoming)
    (let ((key (cons (lispm-comfyui-link-from link) (lispm-comfyui-link-from-slot link))))
      (lispm-comfyui--add-link inside lispm-comfyui-input-node (cdr (assoc key input-keys))
                               (lispm-comfyui-link-to link) (lispm-comfyui-link-to-slot link)
                               (lispm-comfyui-link-type link))))
  (pcase-dolist (`((,from . ,slot) . ,index) output-keys)
    (let ((match (seq-find (lambda (link) (and (equal (lispm-comfyui-link-from link) from)
                                               (equal (lispm-comfyui-link-from-slot link) slot)))
                           outgoing)))
      (lispm-comfyui--add-link inside from slot lispm-comfyui-output-node index
                               (lispm-comfyui-link-type match)))))

(defun lispm-comfyui-graph-convert-to-subgraph (graph types nodes &optional name)
  "Make NODES of GRAPH a subgraph, and put a node of it in their place.
An output outside feeding them becomes an input of the subgraph, and
an output of theirs feeding nodes outside one of its outputs.  TYPES
are the server's node types; NAME names the subgraph.  Return the
node."
  (unless nodes (signal 'lispm-comfyui-error (list "No nodes to make a subgraph of")))
  (pcase-let* ((top (lispm-comfyui-graph-top graph))
               (links (lispm-comfyui-graph-links graph))
               (`(,internal ,incoming ,outgoing)
                (lispm-comfyui--partition-links links (mapcar #'lispm-comfyui-node-id nodes)))
               (inside (lispm-comfyui-graph-create :root top))
               (subgraph (lispm-comfyui-subgraph-create :id (lispm-comfyui-uuid)
                                                        :name (or name "New Subgraph") :graph inside))
               (input-keys (lispm-comfyui--register-subgraph-slots graph top subgraph incoming 'input))
               (output-keys (lispm-comfyui--register-subgraph-slots graph top subgraph outgoing 'output))
               (x1 (apply #'min (mapcar #'lispm-comfyui-node-x nodes)))
               (y1 (apply #'min (mapcar #'lispm-comfyui-node-y nodes)))
               (x2 (apply #'max (mapcar (lambda (node) (+ (lispm-comfyui-node-x node)
                                                          (or (lispm-comfyui-node-width node) 240)))
                                        nodes))))
    (setf (lispm-comfyui-subgraph-input-node subgraph)
          `((id . ,lispm-comfyui-input-node) (bounding . [,(- x1 260) ,y1 160 60]))
          (lispm-comfyui-subgraph-output-node subgraph)
          `((id . ,lispm-comfyui-output-node) (bounding . [,(+ x2 100) ,y1 160 60]))
          (lispm-comfyui-graph-nodes inside) nodes
          (lispm-comfyui-graph-links inside) internal)
    (lispm-comfyui--wire-subgraph-inside inside incoming outgoing input-keys output-keys)
    (setf (lispm-comfyui-graph-subgraphs top)
          (append (lispm-comfyui-graph-subgraphs top) (list subgraph)))
    (let* ((merged (lispm-comfyui-graph-types top types))
           (node (lispm-comfyui-node-make graph (gethash (lispm-comfyui-subgraph-id subgraph) merged)
                                          (lispm-comfyui-subgraph-id subgraph) x1 y1)))
      (setf (lispm-comfyui-graph-nodes graph)
            (append (seq-remove (lambda (n) (memq n nodes)) (lispm-comfyui-graph-nodes graph))
                    (list node))
            (lispm-comfyui-graph-links graph)
            (seq-remove (lambda (l) (or (memq l internal) (memq l incoming) (memq l outgoing))) links))
      (pcase-dolist (`((,from . ,slot) . ,index) input-keys)
        (lispm-comfyui--add-link graph from slot (lispm-comfyui-node-id node) index
                                 (lispm-comfyui-slot-type (nth index (lispm-comfyui-subgraph-inputs subgraph)))))
      (dolist (link outgoing)
        (let ((key (cons (lispm-comfyui-link-from link) (lispm-comfyui-link-from-slot link))))
          (lispm-comfyui--add-link graph (lispm-comfyui-node-id node) (cdr (assoc key output-keys))
                                   (lispm-comfyui-link-to link) (lispm-comfyui-link-to-slot link)
                                   (lispm-comfyui-link-type link))))
      (lispm-comfyui-align-instances top types)
      node)))

(defun lispm-comfyui--unpack-copy-nodes (graph node inner-nodes)
  "Copy INNER-NODES into GRAPH positioned relative to NODE.
Return a hash table mapping original inner node IDs to their copies."
  (let ((dx (if inner-nodes (- (lispm-comfyui-node-x node)
                               (apply #'min (mapcar #'lispm-comfyui-node-x inner-nodes)))
              0))
        (dy (if inner-nodes (- (lispm-comfyui-node-y node)
                               (apply #'min (mapcar #'lispm-comfyui-node-y inner-nodes)))
              0))
        (copies (make-hash-table)))
    (dolist (inner inner-nodes copies)
      (let ((copy (lispm-comfyui-node-copy inner)))
        (setf (lispm-comfyui-node-id copy) (lispm-comfyui--new-node-id graph)
              (lispm-comfyui-node-x copy) (+ (lispm-comfyui-node-x inner) dx)
              (lispm-comfyui-node-y copy) (+ (lispm-comfyui-node-y inner) dy))
        (puthash (lispm-comfyui-node-id inner) copy copies)))))

(defun lispm-comfyui--unpack-link (graph subgraph merged id outer copies promoted link)
  "Rewire a single inner LINK of SUBGRAPH into GRAPH when unpacking node ID.
MERGED is the merged type table, OUTER the original outer links,
COPIES the map of inner IDs to copied nodes, and PROMOTED the
promoted widget alist."
  (let* ((from (lispm-comfyui-link-from link))
         (to (lispm-comfyui-link-to link))
         (type (lispm-comfyui-link-type link))
         (copy-id (lambda (inner-id) (lispm-comfyui-node-id (gethash inner-id copies))))
         (source (lambda (index)
                   (seq-find (lambda (l) (and (equal (lispm-comfyui-link-to l) id)
                                              (eql (lispm-comfyui-link-to-slot l) index)))
                             outer)))
         (targets (lambda (index)
                    (seq-filter (lambda (l) (and (equal (lispm-comfyui-link-from l) id)
                                                 (eql (lispm-comfyui-link-from-slot l) index)))
                                outer))))
    (cond
     ((and (gethash from copies) (gethash to copies))
      (lispm-comfyui--add-link graph (funcall copy-id from) (lispm-comfyui-link-from-slot link)
                               (funcall copy-id to) (lispm-comfyui-link-to-slot link) type))
     ((and (eql from lispm-comfyui-input-node) (gethash to copies))
      (let* ((index (lispm-comfyui-link-from-slot link))
             (outer-link (funcall source index))
             (copy (gethash to copies))
             (slot (nth (lispm-comfyui-link-to-slot link) (lispm-comfyui-node-inputs copy))))
        (cond
         (outer-link
          (lispm-comfyui--add-link graph (lispm-comfyui-link-from outer-link)
                                   (lispm-comfyui-link-from-slot outer-link)
                                   (lispm-comfyui-node-id copy) (lispm-comfyui-link-to-slot link) type))
         ((and slot (lispm-comfyui-slot-widget slot))
          (when-let* ((cell (assoc (lispm-comfyui-slot-name
                                    (nth index (lispm-comfyui-subgraph-inputs subgraph)))
                                   promoted)))
            (ignore-errors (lispm-comfyui-set-widget copy merged (lispm-comfyui-slot-widget slot)
                                                     (cdr cell))))))))
     ((and (gethash from copies) (eql to lispm-comfyui-output-node))
      (dolist (outer-link (funcall targets (lispm-comfyui-link-to-slot link)))
        (lispm-comfyui--add-link graph (funcall copy-id from) (lispm-comfyui-link-from-slot link)
                                 (lispm-comfyui-link-to outer-link) (lispm-comfyui-link-to-slot outer-link)
                                 type)))
     ((and (eql from lispm-comfyui-input-node) (eql to lispm-comfyui-output-node))
      (when-let* ((outer-link (funcall source (lispm-comfyui-link-from-slot link))))
        (dolist (target (funcall targets (lispm-comfyui-link-to-slot link)))
          (lispm-comfyui--add-link graph (lispm-comfyui-link-from outer-link)
                                   (lispm-comfyui-link-from-slot outer-link)
                                   (lispm-comfyui-link-to target) (lispm-comfyui-link-to-slot target)
                                   type)))))))

(defun lispm-comfyui-graph-unpack (graph types node)
  "Put the nodes inside NODE, a subgraph's node of GRAPH, in its place.
Copies of them, numbered anew, linked as NODE was, the values NODE
held for widgets inside set on them.  TYPES are the server's node
types.  Return the copies."
  (let* ((top (lispm-comfyui-graph-top graph))
         (subgraph (or (lispm-comfyui-node-subgraph top node)
                       (signal 'lispm-comfyui-error (list "Not a subgraph's node"))))
         (merged (lispm-comfyui-graph-types top types))
         (inside (lispm-comfyui-subgraph-graph subgraph))
         (inner-nodes (lispm-comfyui-graph-nodes inside))
         (copies (lispm-comfyui--unpack-copy-nodes graph node inner-nodes))
         (promoted (and (eq (car-safe (lispm-comfyui-node-values node)) :promoted)
                        (cdr (lispm-comfyui-node-values node))))
         (id (lispm-comfyui-node-id node))
         (outer (lispm-comfyui-graph-links graph)))
    (setf (lispm-comfyui-graph-nodes graph)
          (append (remq node (lispm-comfyui-graph-nodes graph))
                  (mapcar (lambda (inner) (gethash (lispm-comfyui-node-id inner) copies)) inner-nodes))
          (lispm-comfyui-graph-links graph)
          (seq-remove (lambda (link) (or (equal (lispm-comfyui-link-from link) id)
                                         (equal (lispm-comfyui-link-to link) id)))
                      outer))
    (dolist (link (lispm-comfyui-graph-links inside))
      (lispm-comfyui--unpack-link graph subgraph merged id outer copies promoted link))
    (mapcar (lambda (inner) (gethash (lispm-comfyui-node-id inner) copies)) inner-nodes)))

(provide 'lispm-comfyui-subgraph)
;;; lispm-comfyui-subgraph.el ends here
