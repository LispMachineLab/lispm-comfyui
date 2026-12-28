;;; lispm-comfyui-graph.el --- ComfyUI's workflows as graphs  -*- lexical-binding: t; -*-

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

;; A workflow as ComfyUI's own frontend saves it, read from and
;; written back to JSON.  Re-exports the node type, graph model,
;; and subgraph modules.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-comfyui-types)
(require 'lispm-comfyui-graph-model)
(require 'lispm-comfyui-subgraph)

;;;; JSON serialization

;; Read.

(defun lispm-comfyui--slot-from-json (alist)
  "The slot ALIST, a slot as saved, describes."
  (lispm-comfyui-slot-create
   :name (lispm-comfyui--field alist 'name)
   :type (let ((type (lispm-comfyui--field alist 'type)))
           (if (stringp type) type (format "%s" (or type "*"))))
   :widget (lispm-comfyui--field (lispm-comfyui--field alist 'widget) 'name)
   :extra (lispm-comfyui--without alist '(name type widget link links slot_index linkIds))))

(defun lispm-comfyui--node-from-json (alist subgraph-ids)
  "The node ALIST, a node as saved, describes.
SUBGRAPH-IDS are the types of the workflow's subgraphs' nodes."
  (let* ((pos (lispm-comfyui--pair (alist-get 'pos alist)))
         (size (lispm-comfyui--pair (alist-get 'size alist)))
         (values (alist-get 'widgets_values alist))
         (inputs (mapcar #'lispm-comfyui--slot-from-json (lispm-comfyui--field alist 'inputs)))
         (instance (member (lispm-comfyui--field alist 'type) subgraph-ids)))
    (lispm-comfyui-node-create
     :id (lispm-comfyui--field alist 'id)
     :type (lispm-comfyui--field alist 'type)
     :title (lispm-comfyui--field alist 'title)
     :x (car pos) :y (cdr pos) :width (car size) :height (cdr size)
     :mode (or (lispm-comfyui--field alist 'mode) 0)
     :inputs inputs
     :outputs (mapcar #'lispm-comfyui--slot-from-json (lispm-comfyui--field alist 'outputs))
     ;; A subgraph's node's values are read once its subgraph is.
     :values (cond (instance (cons :saved (and (vectorp values) (append values nil))))
                   ((vectorp values) (append values nil))
                   ((consp values) (cons :object values)))
     :extra (lispm-comfyui--without
             alist '(id type title pos size mode inputs outputs widgets_values)))))

(defun lispm-comfyui--link-from-json (value)
  "The link VALUE, as saved, an array or an object, describes."
  (if (vectorp value)
      (lispm-comfyui-link-create :id (aref value 0) :from (aref value 1)
                                 :from-slot (aref value 2) :to (aref value 3)
                                 :to-slot (aref value 4)
                                 :type (let ((type (and (> (length value) 5) (aref value 5))))
                                         (if (stringp type) type "*")))
    (lispm-comfyui-link-create :id (lispm-comfyui--field value 'id)
                               :from (lispm-comfyui--field value 'origin_id)
                               :from-slot (lispm-comfyui--field value 'origin_slot)
                               :to (lispm-comfyui--field value 'target_id)
                               :to-slot (lispm-comfyui--field value 'target_slot)
                               :type (let ((type (lispm-comfyui--field value 'type)))
                                       (if (stringp type) type "*")))))

(defun lispm-comfyui--graph-of-json (alist root subgraph-ids)
  "The nodes, links and groups of ALIST, a workflow or a subgraph, as a graph.
ROOT is the workflow, for a subgraph.  A link into an input that names
another link is let go, as the frontend lets it go."
  (let* ((nodes (mapcar (lambda (node) (lispm-comfyui--node-from-json node subgraph-ids))
                        (lispm-comfyui--field alist 'nodes)))
         (named (make-hash-table :test #'equal))
         (links (progn
                  (seq-doseq (node (lispm-comfyui--field alist 'nodes))
                    (cl-loop for input across (or (lispm-comfyui--field node 'inputs) [])
                             for index from 0
                             do (puthash (cons (format "%s" (lispm-comfyui--field node 'id)) index)
                                         (lispm-comfyui--field input 'link)
                                         named)))
                  (seq-filter
                   (lambda (link)
                     (let ((key (cons (format "%s" (lispm-comfyui-link-to link))
                                      (lispm-comfyui-link-to-slot link))))
                       (or (not (numberp (lispm-comfyui-link-to link)))
                           (< (lispm-comfyui-link-to link) 0)
                           (not (gethash key named))
                           (equal (gethash key named) (lispm-comfyui-link-id link)))))
                   (delq nil (mapcar (lambda (link) (and (not (memq link '(nil :null)))
                                                         (lispm-comfyui--link-from-json link)))
                                     (lispm-comfyui--field alist 'links)))))))
    (lispm-comfyui-graph-create
     :nodes nodes :links links :root root
     :groups (append (lispm-comfyui--field alist 'groups) nil)
     :last-node-id (apply #'max (or (lispm-comfyui--field alist 'last_node_id) 0)
                          (seq-filter #'numberp (mapcar #'lispm-comfyui-node-id nodes)))
     :last-link-id (apply #'max (or (lispm-comfyui--field alist 'last_link_id) 0)
                          (seq-filter #'numberp (mapcar #'lispm-comfyui-link-id links))))))

(defun lispm-comfyui--subgraph-from-json (alist root subgraph-ids)
  "The definition of a subgraph ALIST, as saved, describes, in ROOT."
  (lispm-comfyui-subgraph-create
   :id (lispm-comfyui--field alist 'id)
   :name (or (lispm-comfyui--field alist 'name) "Subgraph")
   :inputs (mapcar #'lispm-comfyui--slot-from-json (lispm-comfyui--field alist 'inputs))
   :outputs (mapcar #'lispm-comfyui--slot-from-json (lispm-comfyui--field alist 'outputs))
   :graph (lispm-comfyui--graph-of-json alist root subgraph-ids)
   :input-node (lispm-comfyui--field alist 'inputNode)
   :output-node (lispm-comfyui--field alist 'outputNode)
   :extra (lispm-comfyui--without
           alist '(id name inputs outputs nodes links groups inputNode outputNode))))

(defun lispm-comfyui-graph-from-json (alist &optional types)
  "The graph ALIST, a workflow as ComfyUI's frontend saves it, describes.
ALIST is that JSON as `json-parse-string' reads it with `:object-type'
`alist'.  Its subgraphs' nodes are made to have their subgraphs'
inputs and outputs, as the frontend makes them.  Given TYPES, the node
types of the server, the widgets an older frontend showed on them,
their proxyWidgets, become inputs, as the frontend makes them."
  (let* ((definitions (append (lispm-comfyui--field (lispm-comfyui--field alist 'definitions)
                                                    'subgraphs)
                              nil))
         (ids (mapcar (lambda (definition) (lispm-comfyui--field definition 'id)) definitions))
         (graph (lispm-comfyui--graph-of-json alist nil ids)))
    (setf (lispm-comfyui-graph-subgraphs graph)
          (mapcar (lambda (definition) (lispm-comfyui--subgraph-from-json definition graph ids))
                  definitions)
          (lispm-comfyui-graph-extra graph)
          (lispm-comfyui--without alist '(nodes links groups last_node_id last_link_id definitions)))
    (lispm-comfyui--renumber-subgraph-nodes graph (or (lispm-comfyui--field alist 'last_node_id) 0))
    ;; The numbers of the nodes and links inside subgraphs are the
    ;; workflow's own: new ones follow all of them.
    (dolist (subgraph (lispm-comfyui-graph-subgraphs graph))
      (let ((inside (lispm-comfyui-subgraph-graph subgraph))
            (state (lispm-comfyui--field (lispm-comfyui-subgraph-extra subgraph) 'state)))
        (setf (lispm-comfyui-graph-last-node-id graph)
              (max (lispm-comfyui-graph-last-node-id graph)
                   (lispm-comfyui-graph-last-node-id inside)
                   (or (lispm-comfyui--field state 'lastNodeId) 0))
              (lispm-comfyui-graph-last-link-id graph)
              (max (lispm-comfyui-graph-last-link-id graph)
                   (lispm-comfyui-graph-last-link-id inside)
                   (or (lispm-comfyui--field state 'lastLinkId) 0)))))
    (dolist (inside (lispm-comfyui--graphs graph))
      (dolist (node (lispm-comfyui-graph-nodes inside))
        (when-let* ((subgraph (lispm-comfyui-node-subgraph graph node))
                    ((eq (car-safe (lispm-comfyui-node-values node)) :saved)))
          (lispm-comfyui--read-instance-values node subgraph))))
    (lispm-comfyui-align-instances graph types)
    (when types (lispm-comfyui-migrate-proxy-widgets graph types))
    graph))

(defun lispm-comfyui--renumber-subgraph-nodes (graph last)
  "Give the nodes inside GRAPH's subgraphs numbers no other node has.
As ComfyUI's frontend does when it reads a workflow: a node whose
number a node of the workflow or of a subgraph before has gets the
next after LAST, the workflow's last, and the links and proxyWidgets
naming it follow."
  (let ((used (make-hash-table :test #'equal))
        (renumbered nil))
    (dolist (node (lispm-comfyui-graph-nodes graph))
      (puthash (format "%s" (lispm-comfyui-node-id node)) t used))
    (dolist (subgraph (lispm-comfyui-graph-subgraphs graph))
      (let ((inside (lispm-comfyui-subgraph-graph subgraph))
            (map nil))
        (dolist (node (lispm-comfyui-graph-nodes inside))
          (let ((id (lispm-comfyui-node-id node)))
            (if (gethash (format "%s" id) used)
                (let ((new (cl-loop do (cl-incf last)
                                    unless (gethash (format "%s" last) used) return last)))
                  (push (cons id new) map)
                  (setf (lispm-comfyui-node-id node) new)
                  (puthash (format "%s" new) t used))
              (puthash (format "%s" id) t used)
              (when (numberp id) (setq last (max last id))))))
        (when map
          (dolist (link (lispm-comfyui-graph-links inside))
            (when-let* ((cell (assoc (lispm-comfyui-link-from link) map)))
              (setf (lispm-comfyui-link-from link) (cdr cell)))
            (when-let* ((cell (assoc (lispm-comfyui-link-to link) map)))
              (setf (lispm-comfyui-link-to link) (cdr cell))))
          (push (cons (lispm-comfyui-subgraph-id subgraph) map) renumbered))))
    (dolist (inside (lispm-comfyui--graphs graph))
      (dolist (node (lispm-comfyui-graph-nodes inside))
        (when-let* ((map (cdr (assoc (lispm-comfyui-node-type node) renumbered)))
                    (entries (lispm-comfyui--field (alist-get 'properties (lispm-comfyui-node-extra node))
                                                   'proxyWidgets)))
          (seq-doseq (entry entries)
            (when-let* (((vectorp entry))
                        (cell (seq-find (lambda (cell) (equal (format "%s" (car cell))
                                                              (format "%s" (aref entry 0))))
                                        map)))
              (aset entry 0 (format "%s" (cdr cell))))))))
    (setf (lispm-comfyui-graph-last-node-id graph)
          (max last (lispm-comfyui-graph-last-node-id graph)))))

(defun lispm-comfyui--read-instance-values (node subgraph)
  "Read NODE's values as saved, one for each of SUBGRAPH's inputs standing
for a widget, in their order, as the frontend reads them, a value its
quarantine of proxyWidgets keeps winning.  A node with proxyWidgets
keeps the values as saved too, for `lispm-comfyui-migrate-proxy-widgets'."
  (let* ((values (cdr (lispm-comfyui-node-values node)))
         (properties (alist-get 'properties (lispm-comfyui-node-extra node)))
         (quarantine (cl-loop for entry across (or (lispm-comfyui--field properties 'proxyWidgetErrorQuarantine) [])
                              for original = (lispm-comfyui--field entry 'originalEntry)
                              when (and (vectorp original) (equal (format "%s" (aref original 0)) "-1")
                                        (assq 'hostValue entry))
                              collect (cons (aref original 1) (alist-get 'hostValue entry))))
         (rest values)
         (promoted nil))
    (cl-loop for slot in (lispm-comfyui-subgraph-inputs subgraph)
             for index from 0
             when (lispm-comfyui--promoted-p subgraph index)
             do (let* ((name (lispm-comfyui-slot-name slot))
                       (cell (assoc name quarantine))
                       (value (if cell (cdr cell) (car rest))))
                  (setq rest (cdr rest))
                  (unless (lispm-comfyui--hole-p value)
                    (push (cons name value) promoted))))
    (setf (lispm-comfyui-node-values node)
          (if (lispm-comfyui--field properties 'proxyWidgets)
              (cons :legacy (cons (nreverse promoted) values))
            (cons :promoted (nreverse promoted))))))

(defun lispm-comfyui-graph-from-string (string &optional types)
  "The graph of STRING, a workflow's JSON; see `lispm-comfyui-graph-from-json'."
  (lispm-comfyui-graph-from-json (json-parse-string string :object-type 'alist) types))

;; Write.

(defun lispm-comfyui--slot-json (slot &rest more)
  "SLOT as saved, with MORE, more fields as alternating keys and values."
  (append `((name . ,(lispm-comfyui-slot-name slot))
            (type . ,(lispm-comfyui-slot-type slot)))
          (when (lispm-comfyui-slot-widget slot)
            `((widget . ((name . ,(lispm-comfyui-slot-widget slot))))))
          (cl-loop for (key value) on more by #'cddr collect (cons key value))
          (lispm-comfyui-slot-extra slot)))

(defun lispm-comfyui--values-json (node)
  "NODE's widgets' values as saved."
  (let ((values (lispm-comfyui-node-values node)))
    (pcase (car-safe values)
      (:object (cdr values))
      (:legacy (vconcat (cddr values)))
      (:promoted
       (vconcat (cl-loop for slot in (lispm-comfyui-node-inputs node)
                         when (lispm-comfyui-slot-widget slot)
                         collect (let ((cell (assoc (lispm-comfyui-slot-name slot) (cdr values))))
                                   (if cell (cdr cell) :null)))))
      (_ (vconcat values)))))

(defun lispm-comfyui--node-json (graph node)
  "NODE of GRAPH as saved."
  (let ((id (lispm-comfyui-node-id node))
        (links (lispm-comfyui-graph-links graph)))
    (append
     `((id . ,id)
       (type . ,(lispm-comfyui-node-type node))
       (pos . [,(lispm-comfyui-node-x node) ,(lispm-comfyui-node-y node)])
       (size . [,(or (lispm-comfyui-node-width node) 200)
                ,(or (lispm-comfyui-node-height node) 100)]))
     (lispm-comfyui-node-extra node)
     `((mode . ,(lispm-comfyui-node-mode node))
       (inputs
        . ,(vconcat
            (cl-loop for slot in (lispm-comfyui-node-inputs node)
                     for index from 0
                     for link = (seq-find (lambda (link)
                                            (and (equal (lispm-comfyui-link-to link) id)
                                                 (equal (lispm-comfyui-link-to-slot link) index)))
                                          links)
                     collect (lispm-comfyui--slot-json
                              slot 'link (if link (lispm-comfyui-link-id link) :null)))))
       (outputs
        . ,(vconcat
            (cl-loop for slot in (lispm-comfyui-node-outputs node)
                     for index from 0
                     for ids = (cl-loop for link in links
                                        when (and (equal (lispm-comfyui-link-from link) id)
                                                  (equal (lispm-comfyui-link-from-slot link) index))
                                        collect (lispm-comfyui-link-id link))
                     collect (lispm-comfyui--slot-json
                              slot 'links (if ids (vconcat ids) :null) 'slot_index index)))))
     (when (lispm-comfyui-node-title node)
       `((title . ,(lispm-comfyui-node-title node))))
     `((widgets_values . ,(lispm-comfyui--values-json node))))))

(defun lispm-comfyui--link-json (link &optional object)
  "LINK as saved: an array, or an OBJECT, as a subgraph's are."
  (if object
      `((id . ,(lispm-comfyui-link-id link)) (origin_id . ,(lispm-comfyui-link-from link))
        (origin_slot . ,(lispm-comfyui-link-from-slot link)) (target_id . ,(lispm-comfyui-link-to link))
        (target_slot . ,(lispm-comfyui-link-to-slot link)) (type . ,(lispm-comfyui-link-type link)))
    (vector (lispm-comfyui-link-id link) (lispm-comfyui-link-from link)
            (lispm-comfyui-link-from-slot link) (lispm-comfyui-link-to link)
            (lispm-comfyui-link-to-slot link) (lispm-comfyui-link-type link))))

(defun lispm-comfyui--subgraph-json (subgraph root)
  "The definition SUBGRAPH, of the workflow ROOT, as saved."
  (let* ((inside (lispm-comfyui-subgraph-graph subgraph))
         (links (lispm-comfyui-graph-links inside))
         (extra (lispm-comfyui-subgraph-extra subgraph))
         (state (lispm-comfyui--field extra 'state)))
    (append
     `((id . ,(lispm-comfyui-subgraph-id subgraph))
       (name . ,(lispm-comfyui-subgraph-name subgraph))
       (state . ((lastGroupId . ,(or (lispm-comfyui--field state 'lastGroupId) 0))
                 (lastNodeId . ,(lispm-comfyui-graph-last-node-id root))
                 (lastLinkId . ,(lispm-comfyui-graph-last-link-id root))
                 (lastRerouteId . ,(or (lispm-comfyui--field state 'lastRerouteId) 0))))
       (inputNode . ,(or (lispm-comfyui-subgraph-input-node subgraph)
                         `((id . ,lispm-comfyui-input-node) (bounding . [0 0 120 60]))))
       (outputNode . ,(or (lispm-comfyui-subgraph-output-node subgraph)
                          `((id . ,lispm-comfyui-output-node) (bounding . [600 0 120 60]))))
       (inputs . ,(vconcat
                   (cl-loop for slot in (lispm-comfyui-subgraph-inputs subgraph)
                            for index from 0
                            collect (lispm-comfyui--slot-json
                                     slot 'linkIds
                                     (vconcat (cl-loop for link in links
                                                       when (and (eql (lispm-comfyui-link-from link)
                                                                      lispm-comfyui-input-node)
                                                                 (eql (lispm-comfyui-link-from-slot link) index))
                                                       collect (lispm-comfyui-link-id link)))))))
       (outputs . ,(vconcat
                    (cl-loop for slot in (lispm-comfyui-subgraph-outputs subgraph)
                             for index from 0
                             collect (lispm-comfyui--slot-json
                                      slot 'linkIds
                                      (vconcat (cl-loop for link in links
                                                        when (and (eql (lispm-comfyui-link-to link)
                                                                       lispm-comfyui-output-node)
                                                                  (eql (lispm-comfyui-link-to-slot link) index))
                                                        collect (lispm-comfyui-link-id link)))))))
       (nodes . ,(vconcat (mapcar (lambda (node) (lispm-comfyui--node-json inside node))
                                  (lispm-comfyui-graph-nodes inside))))
       (groups . ,(vconcat (lispm-comfyui-graph-groups inside)))
       (links . ,(vconcat (mapcar (lambda (link) (lispm-comfyui--link-json link t)) links))))
     (lispm-comfyui--without extra '(state))
     (unless (assq 'version extra)
       '((version . 1) (revision . 0) (config . nil) (widgets . []) (extra . nil))))))

(defun lispm-comfyui-used-subgraphs (graph)
  "The definitions of the subgraphs GRAPH's workflow has nodes of.
Those of nodes inside its subgraphs too."
  (let ((used nil) (seen nil))
    (cl-labels ((visit (inside)
                  (dolist (node (lispm-comfyui-graph-nodes inside))
                    (when-let* ((subgraph (lispm-comfyui-node-subgraph graph node))
                                ((not (memq subgraph seen))))
                      (push subgraph seen)
                      (visit (lispm-comfyui-subgraph-graph subgraph))))))
      (visit graph))
    (dolist (subgraph (lispm-comfyui-graph-subgraphs graph))
      (when (memq subgraph seen) (push subgraph used)))
    (nreverse used)))

(defun lispm-comfyui-graph-json (graph)
  "GRAPH, a workflow, as ComfyUI's frontend saves it, to `json-serialize'.
Only the subgraphs it has nodes of are saved with it."
  (let ((subgraphs (lispm-comfyui-used-subgraphs graph)))
    (append
     `((last_node_id . ,(lispm-comfyui-graph-last-node-id graph))
       (last_link_id . ,(lispm-comfyui-graph-last-link-id graph))
       (nodes . ,(vconcat (mapcar (lambda (node) (lispm-comfyui--node-json graph node))
                                  (lispm-comfyui-graph-nodes graph))))
       (links . ,(vconcat (mapcar #'lispm-comfyui--link-json (lispm-comfyui-graph-links graph))))
       (groups . ,(vconcat (lispm-comfyui-graph-groups graph))))
     (when subgraphs
       `((definitions . ((subgraphs . ,(vconcat (mapcar (lambda (subgraph)
                                                          (lispm-comfyui--subgraph-json subgraph graph))
                                                        subgraphs)))))))
     (or (lispm-comfyui-graph-extra graph)
         '((config . nil) (extra . nil) (version . 0.4))))))

(defun lispm-comfyui-graph-string (graph)
  "GRAPH as the JSON of a workflow, a string."
  (json-serialize (lispm-comfyui-graph-json graph)))

(provide 'lispm-comfyui-graph)
;;; lispm-comfyui-graph.el ends here
