;;; lispm-comfyui-graph-model.el --- ComfyUI graph structures, queries, editing, and placement  -*- lexical-binding: t; -*-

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

;; Core graph data structures (`lispm-comfyui-graph', nodes, links,
;; slots, subgraphs), graph inspection, editing operations, copying,
;; and automatic node placement.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-comfyui-types)

;;;; Graphs

(cl-defstruct (lispm-comfyui-slot (:constructor lispm-comfyui-slot-create) (:copier nil))
  "An input or an output of a node.
WIDGET is, for an input standing for a widget, the widget's name.
EXTRA is the rest of what was saved of it, an alist."
  name type widget extra)

(cl-defstruct (lispm-comfyui-node (:constructor lispm-comfyui-node-create) (:copier nil))
  "A node of a graph.
ID is its number, TYPE the name of its type, TITLE what it is
called, if not its type's name.  X and Y are where it is on the
canvas, the top left of its body, below its title; WIDTH and HEIGHT
its size as saved.  MODE is 0 for a node that runs, 2 for one muted,
4 for one bypassed.  INPUTS and OUTPUTS are its slots, VALUES its
widgets' values: a list; (:object . ALIST) for a node saving them by
name; for a subgraph's node, (:promoted . ALIST), the values of its
inputs standing for widgets inside, by name, or (:legacy . LIST),
values as an older frontend saved them, for its proxyWidgets.  EXTRA
is the rest of what was saved of it."
  id type title x y width height (mode 0) inputs outputs values extra)

(cl-defstruct (lispm-comfyui-link (:constructor lispm-comfyui-link-create) (:copier nil))
  "A link from output FROM-SLOT of the node FROM to input TO-SLOT of TO."
  id from from-slot to to-slot type)

(cl-defstruct (lispm-comfyui-graph (:constructor lispm-comfyui-graph-create) (:copier nil))
  "A workflow, or the inside of a subgraph: its NODES, LINKS and GROUPS,
the last node and link numbers given, and EXTRA, the rest of what was
saved of it.  GROUPS are kept as they were read.  A workflow's
SUBGRAPHS are the definitions of its subgraphs, those inside others
too; the inside of a subgraph has ROOT, the workflow, which numbers
its nodes and links, numbers being the workflow's own throughout."
  nodes links groups (last-node-id 0) (last-link-id 0) extra subgraphs root)

(cl-defstruct (lispm-comfyui-subgraph (:constructor lispm-comfyui-subgraph-create) (:copier nil))
  "The definition of a subgraph: its ID, a UUID, which is the type of its
nodes; its NAME; its INPUTS and OUTPUTS, slots each; GRAPH, what is
inside, where links from the node numbered -10 come from its inputs
and links to -20 go to its outputs; INPUT-NODE and OUTPUT-NODE, those
two nodes as saved; and EXTRA, the rest of what was saved of it."
  id name inputs outputs graph input-node output-node extra)

(defconst lispm-comfyui-input-node -10
  "The number of the node a subgraph's inputs come out of, inside it.")

(defconst lispm-comfyui-output-node -20
  "The number of the node a subgraph's outputs go into, inside it.")

(defun lispm-comfyui-graph-top (graph)
  "The workflow GRAPH is of: GRAPH, or the root of the subgraph it is."
  (or (lispm-comfyui-graph-root graph) graph))

(defun lispm-comfyui--new-node-id (graph)
  "A number for a new node of GRAPH, unused in its whole workflow."
  (cl-incf (lispm-comfyui-graph-last-node-id (lispm-comfyui-graph-top graph))))

(defun lispm-comfyui--new-link-id (graph)
  "A number for a new link of GRAPH, unused in its whole workflow."
  (cl-incf (lispm-comfyui-graph-last-link-id (lispm-comfyui-graph-top graph))))

(defun lispm-comfyui-subgraph (graph id)
  "The definition of the subgraph ID in GRAPH's workflow, or nil."
  (seq-find (lambda (subgraph) (equal (lispm-comfyui-subgraph-id subgraph) id))
            (lispm-comfyui-graph-subgraphs (lispm-comfyui-graph-top graph))))

(defun lispm-comfyui-node-subgraph (graph node)
  "The definition of the subgraph NODE, of GRAPH, is a node of, or nil."
  (lispm-comfyui-subgraph graph (lispm-comfyui-node-type node)))

(defun lispm-comfyui-uuid ()
  "A new random UUID, as ComfyUI's frontend names subgraphs."
  (apply #'format "%04x%04x-%04x-4%03x-%04x-%04x%04x%04x"
         (append (list (random 65536) (random 65536) (random 65536) (random 4096)
                       (logior #x8000 (random #x4000)))
                 (list (random 65536) (random 65536) (random 65536)))))

(defun lispm-comfyui--number (value)
  "VALUE, read as a number; 0 if it is none."
  (cond ((numberp value) value)
        ((stringp value) (string-to-number value))
        (t 0)))

(defun lispm-comfyui--pair (value)
  "VALUE, a pair saved as [A, B] or as {\"0\": A, \"1\": B}, as (A . B)."
  (cond ((vectorp value) (cons (lispm-comfyui--number (aref value 0))
                               (lispm-comfyui--number (aref value 1))))
        ((consp value) (cons (lispm-comfyui--number (alist-get '\0 value))
                             (lispm-comfyui--number (alist-get '\1 value))))
        (t (cons 0 0))))

(defun lispm-comfyui--without (alist keys)
  "ALIST without the entries of KEYS."
  (seq-remove (lambda (entry) (memq (car entry) keys)) alist))

(defun lispm-comfyui--hole-p (value)
  "Non-nil if VALUE, as saved for a widget, holds nothing."
  (or (memq value '(nil :null)) (and (consp value) (consp (car value)))))


;; Copy.

(defun lispm-comfyui--slot-copy (slot)
  "A copy of SLOT."
  (lispm-comfyui-slot-create
   :name (lispm-comfyui-slot-name slot) :type (lispm-comfyui-slot-type slot)
   :widget (lispm-comfyui-slot-widget slot)
   :extra (copy-tree (lispm-comfyui-slot-extra slot) t)))

(defun lispm-comfyui-node-copy (node)
  "A copy of NODE sharing nothing with it that an edit changes."
  (lispm-comfyui-node-create
   :id (lispm-comfyui-node-id node) :type (lispm-comfyui-node-type node)
   :title (lispm-comfyui-node-title node)
   :x (lispm-comfyui-node-x node) :y (lispm-comfyui-node-y node)
   :width (lispm-comfyui-node-width node)
   :height (lispm-comfyui-node-height node)
   :mode (lispm-comfyui-node-mode node)
   :inputs (mapcar #'lispm-comfyui--slot-copy (lispm-comfyui-node-inputs node))
   :outputs (mapcar #'lispm-comfyui--slot-copy (lispm-comfyui-node-outputs node))
   :values (copy-tree (lispm-comfyui-node-values node) t)
   :extra (copy-tree (lispm-comfyui-node-extra node) t)))

(defun lispm-comfyui--link-copy (link)
  "A copy of LINK."
  (lispm-comfyui-link-create
   :id (lispm-comfyui-link-id link) :from (lispm-comfyui-link-from link)
   :from-slot (lispm-comfyui-link-from-slot link)
   :to (lispm-comfyui-link-to link) :to-slot (lispm-comfyui-link-to-slot link)
   :type (lispm-comfyui-link-type link)))

(defun lispm-comfyui--graph-copy (graph root)
  "A copy of GRAPH's nodes, links and groups, ROOT its workflow's copy."
  (lispm-comfyui-graph-create
   :nodes (mapcar #'lispm-comfyui-node-copy (lispm-comfyui-graph-nodes graph))
   :links (mapcar #'lispm-comfyui--link-copy (lispm-comfyui-graph-links graph))
   :groups (copy-tree (lispm-comfyui-graph-groups graph) t)
   :last-node-id (lispm-comfyui-graph-last-node-id graph)
   :last-link-id (lispm-comfyui-graph-last-link-id graph)
   :extra (copy-tree (lispm-comfyui-graph-extra graph) t)
   :root root))

(defun lispm-comfyui-graph-copy (graph)
  "A copy of GRAPH, a workflow, sharing nothing with it that an edit changes.
Its subgraphs are copied with it."
  (let ((copy (lispm-comfyui--graph-copy graph nil)))
    (setf (lispm-comfyui-graph-subgraphs copy)
          (mapcar (lambda (subgraph)
                    (lispm-comfyui-subgraph-create
                     :id (lispm-comfyui-subgraph-id subgraph)
                     :name (lispm-comfyui-subgraph-name subgraph)
                     :inputs (mapcar #'lispm-comfyui--slot-copy (lispm-comfyui-subgraph-inputs subgraph))
                     :outputs (mapcar #'lispm-comfyui--slot-copy (lispm-comfyui-subgraph-outputs subgraph))
                     :graph (lispm-comfyui--graph-copy (lispm-comfyui-subgraph-graph subgraph) copy)
                     :input-node (copy-tree (lispm-comfyui-subgraph-input-node subgraph) t)
                     :output-node (copy-tree (lispm-comfyui-subgraph-output-node subgraph) t)
                     :extra (copy-tree (lispm-comfyui-subgraph-extra subgraph) t)))
                  (lispm-comfyui-graph-subgraphs graph)))
    copy))

;;;; Looking at a graph

(defun lispm-comfyui-node (graph id)
  "The node of GRAPH numbered ID, or nil."
  (seq-find (lambda (node) (equal (lispm-comfyui-node-id node) id))
            (lispm-comfyui-graph-nodes graph)))

(defun lispm-comfyui-node-name (node &optional types)
  "What NODE is called: its title, or its type's name in TYPES."
  (or (lispm-comfyui-node-title node)
      (when-let* ((definition (and types (gethash (lispm-comfyui-node-type node) types))))
        (lispm-comfyui-type-title definition))
      (lispm-comfyui-node-type node)))

(defun lispm-comfyui-input-link (graph node index)
  "The link of GRAPH into input INDEX of NODE, or nil."
  (let ((id (lispm-comfyui-node-id node)))
    (seq-find (lambda (link)
                (and (equal (lispm-comfyui-link-to link) id)
                     (equal (lispm-comfyui-link-to-slot link) index)))
              (lispm-comfyui-graph-links graph))))

(defun lispm-comfyui-output-links (graph node index)
  "The links of GRAPH from output INDEX of NODE."
  (let ((id (lispm-comfyui-node-id node)))
    (seq-filter (lambda (link)
                  (and (equal (lispm-comfyui-link-from link) id)
                       (equal (lispm-comfyui-link-from-slot link) index)))
                (lispm-comfyui-graph-links graph))))

(defun lispm-comfyui-input-index (node name)
  "The index of NODE's input named NAME, or nil."
  (seq-position (lispm-comfyui-node-inputs node) name
                (lambda (slot name) (equal (lispm-comfyui-slot-name slot) name))))

(defun lispm-comfyui-output-index (node name)
  "The index of NODE's output named NAME, or nil."
  (seq-position (lispm-comfyui-node-outputs node) name
                (lambda (slot name) (equal (lispm-comfyui-slot-name slot) name))))

(defun lispm-comfyui-node-value-list (node types)
  "NODE's widgets' values as a list, in the order of its type in TYPES.
A subgraph's node's are its inputs standing for widgets inside, each
holding the value of the widget inside where it holds none of its own."
  (let ((values (lispm-comfyui-node-values node)))
    (pcase (car-safe values)
      (:promoted
       (when-let* ((definition (gethash (lispm-comfyui-node-type node) types)))
         (cl-loop for (name spec) in (lispm-comfyui-type-inputs definition)
                  when (lispm-comfyui-widget-kind spec)
                  collect (let ((cell (assoc name (cdr values))))
                            (if cell (cdr cell) (lispm-comfyui-widget-default spec))))))
      (:legacy nil)
      (_ values))))

(defun lispm-comfyui-node-widgets (node types)
  "The widgets of NODE, whose type is in TYPES, as `lispm-comfyui-widgets'.
Nil for a node of a type TYPES has not, or one saving its values by name.
TYPES has subgraphs' types too, see `lispm-comfyui-graph-types'."
  (let ((definition (gethash (lispm-comfyui-node-type node) types))
        (values (lispm-comfyui-node-values node)))
    (when (and definition (not (lispm-comfyui-values-by-name-p values)))
      (lispm-comfyui-widgets definition (lispm-comfyui-node-value-list node types)))))

(defun lispm-comfyui-node-widget-alist (node types)
  "The values of NODE's widgets by name; see `lispm-comfyui-widget-alist'."
  (let ((definition (gethash (lispm-comfyui-node-type node) types))
        (values (lispm-comfyui-node-values node)))
    (cond ((lispm-comfyui-values-by-name-p values)
           (mapcar (lambda (entry) (cons (symbol-name (car entry)) (cdr entry))) (cdr values)))
          (definition (lispm-comfyui-widget-alist
                       definition (lispm-comfyui-node-value-list node types))))))

;;;; Nodes only the frontend runs

(defconst lispm-comfyui-virtual-types '("Note" "MarkdownNote" "Reroute" "PrimitiveNode")
  "Types of nodes that only ComfyUI's frontend knows, which never run.")

(define-error 'lispm-comfyui-error "ComfyUI")

;;;; Editing a graph

(defun lispm-comfyui-node-make (graph definition type x y)
  "A new node of TYPE, of DEFINITION, at X Y, numbered next in GRAPH.
The node is not yet in GRAPH."
  (let ((id (lispm-comfyui--new-node-id graph))
        (subgraph (alist-get 'lispm-subgraph definition)))
    (lispm-comfyui-node-create
     :id id :type type :x x :y y :width 240
     ;; A subgraph's node has all its subgraph's inputs, those standing
     ;; for widgets inside as widgets.
     :inputs (cl-loop for (name spec) in (lispm-comfyui-type-inputs definition)
                      when (or subgraph (not (lispm-comfyui-widget-kind spec)))
                      collect (lispm-comfyui-slot-create
                               :name name :type (lispm-comfyui-socket-type spec)
                               :widget (and (lispm-comfyui-widget-kind spec) name)))
     :outputs (cl-loop for (name type) in (lispm-comfyui-type-outputs definition)
                       collect (lispm-comfyui-slot-create :name name :type type))
     :values (if subgraph (list :promoted)
               (lispm-comfyui-values-from-alist definition nil))
     :extra `((flags . nil) (order . 0)
              (properties . ((Node\ name\ for\ S&R . ,type)))))))

(defun lispm-comfyui-graph-add-node (graph types type &optional x y)
  "Add a node of TYPE, one of TYPES, to GRAPH, at X Y; return it."
  (let ((definition (or (gethash type types)
                        (signal 'lispm-comfyui-error
                                (list (format "The server has no node type %s" type))))))
    (let ((node (lispm-comfyui-node-make graph definition type (or x 0) (or y 0))))
      (setf (lispm-comfyui-graph-nodes graph)
            (append (lispm-comfyui-graph-nodes graph) (list node)))
      node)))

(defun lispm-comfyui-remove-node (graph node)
  "Remove NODE from GRAPH, with its links."
  (let ((id (lispm-comfyui-node-id node)))
    (setf (lispm-comfyui-graph-links graph)
          (seq-remove (lambda (link) (or (equal (lispm-comfyui-link-from link) id)
                                         (equal (lispm-comfyui-link-to link) id)))
                      (lispm-comfyui-graph-links graph)))
    (setf (lispm-comfyui-graph-nodes graph)
          (delq node (lispm-comfyui-graph-nodes graph)))))

(defun lispm-comfyui--widget-spec (node types name)
  "The specification of NODE's widget NAME, of TYPES, or nil."
  (plist-get (seq-find (lambda (widget) (equal (plist-get widget :name) name))
                       (lispm-comfyui-node-widgets node types))
             :spec))

(defun lispm-comfyui-ensure-input (node types name)
  "The index of NODE's input NAME, of TYPES, made for a widget if need be.
A widget gets an input when a link is to feed it, as in ComfyUI's
frontend.  Signals `lispm-comfyui-error' if NODE has no such input."
  (or (lispm-comfyui-input-index node name)
      (let ((spec (or (lispm-comfyui--widget-spec node types name)
                      (signal 'lispm-comfyui-error
                              (list (format "Node #%s has no input %s"
                                            (lispm-comfyui-node-id node) name))))))
        (setf (lispm-comfyui-node-inputs node)
              (append (lispm-comfyui-node-inputs node)
                      (list (lispm-comfyui-slot-create
                             :name name :type (lispm-comfyui-socket-type spec) :widget name))))
        (1- (length (lispm-comfyui-node-inputs node))))))

(defun lispm-comfyui-input-type (node types index)
  "The type of NODE's input INDEX, its slot's or its widget's, of TYPES."
  (let ((slot (nth index (lispm-comfyui-node-inputs node))))
    (or (and (lispm-comfyui-slot-widget slot)
             (when-let* ((spec (lispm-comfyui--widget-spec
                                node types (lispm-comfyui-slot-widget slot))))
               (lispm-comfyui-socket-type spec)))
        (lispm-comfyui-slot-type slot))))

(defun lispm-comfyui-graph-disconnect (graph node index)
  "Remove GRAPH's link into input INDEX of NODE, if any.
An input that only stands for a widget goes too, as the widget is
shown again."
  (when-let* ((link (lispm-comfyui-input-link graph node index)))
    (setf (lispm-comfyui-graph-links graph) (delq link (lispm-comfyui-graph-links graph))))
  (let ((slot (nth index (lispm-comfyui-node-inputs node))))
    (when (and slot (lispm-comfyui-slot-widget slot)
               (not (lispm-comfyui-slot-extra slot)))
      (lispm-comfyui--remove-input graph node index))))

(defun lispm-comfyui--remove-input (graph node index)
  "Remove NODE's input INDEX, renumbering the links into those after it."
  (let ((id (lispm-comfyui-node-id node)))
    (dolist (link (lispm-comfyui-graph-links graph))
      (when (and (equal (lispm-comfyui-link-to link) id)
                 (> (lispm-comfyui-link-to-slot link) index))
        (cl-decf (lispm-comfyui-link-to-slot link))))
    (setf (lispm-comfyui-node-inputs node)
          (append (seq-take (lispm-comfyui-node-inputs node) index)
                  (nthcdr (1+ index) (lispm-comfyui-node-inputs node))))))

(defun lispm-comfyui-graph-connect (graph types from output to input)
  "Link output OUTPUT of the node FROM to the input named INPUT of TO.
OUTPUT is an index or a name.  GRAPH's nodes are of TYPES.  A link
into that input before is replaced.  Returns the new link; signals
`lispm-comfyui-error' if the types do not match."
  (let* ((from-slot (if (integerp output) output
                      (or (lispm-comfyui-output-index from output)
                          (signal 'lispm-comfyui-error
                                  (list (format "Node #%s has no output %s"
                                                (lispm-comfyui-node-id from) output))))))
         (slot (or (nth from-slot (lispm-comfyui-node-outputs from))
                   (signal 'lispm-comfyui-error
                           (list (format "Node #%s has no output %s"
                                         (lispm-comfyui-node-id from) output)))))
         (index (lispm-comfyui-ensure-input to types input))
         (type (lispm-comfyui-slot-type slot))
         (input-type (lispm-comfyui-input-type to types index)))
    (unless (lispm-comfyui-types-match-p type input-type)
      (signal 'lispm-comfyui-error
              (list (format "Output %s of node #%s is %s; input %s of node #%s takes %s"
                            (lispm-comfyui-slot-name slot) (lispm-comfyui-node-id from) type
                            input (lispm-comfyui-node-id to) input-type))))
    (when (equal (lispm-comfyui-node-id from) (lispm-comfyui-node-id to))
      (signal 'lispm-comfyui-error (list "A node cannot feed itself")))
    (when-let* ((old (lispm-comfyui-input-link graph to index)))
      (setf (lispm-comfyui-graph-links graph) (delq old (lispm-comfyui-graph-links graph))))
    (let ((link (lispm-comfyui-link-create
                 :id (lispm-comfyui--new-link-id graph)
                 :from (lispm-comfyui-node-id from) :from-slot from-slot
                 :to (lispm-comfyui-node-id to) :to-slot index :type type)))
      (setf (lispm-comfyui-graph-links graph)
            (append (lispm-comfyui-graph-links graph) (list link)))
      link)))

(defun lispm-comfyui-check-value (spec value)
  "VALUE made fit for a widget of SPEC; signals `lispm-comfyui-error' if not.
Numbers are kept within the widget's bounds, integers made whole.
A declared choice keeps its type, including numeric COMBO values."
  (let ((kind (lispm-comfyui-widget-kind spec))
        (min (lispm-comfyui-spec-option spec 'min))
        (max (lispm-comfyui-spec-option spec 'max)))
    (pcase kind
      ((or 'int 'float)
       (let ((number (cond ((numberp value) value)
                           ((and (stringp value)
                                 (string-match-p "\\`[-+]?[0-9.eE+-]+\\'" value))
                            (string-to-number value))
                           (t (signal 'lispm-comfyui-error
                                      (list (format "%S is not a number" value)))))))
         (when (numberp min) (setq number (max min number)))
         (when (numberp max) (setq number (min max number)))
         (if (eq kind 'int) (truncate number) (float number))))
      ('boolean (if (or (memq value '(nil :false :null 0)) (equal value "false")) :false t))
      ('string (if (stringp value) value (format "%s" value)))
      (_ (let* ((choices (lispm-comfyui-widget-choices spec))
                (value (if (or (stringp value) (member value choices))
                           value
                         (format "%s" value))))
           (if (or (null choices) (member value choices))
               value
             (signal 'lispm-comfyui-error
                     (list (format "%S is not among the choices: %s" value
                                   (mapconcat (lambda (choice) (format "%s" choice))
                                              (seq-take choices 20) ", "))))))))))

(cl-defun lispm-comfyui-set-widget (node types name value)
  "Set NODE's widget NAME, of TYPES, to VALUE; return the value set.
NAME followed by \"/control\" sets how the widget changes after each
run, one of `lispm-comfyui-controls'.  VALUE is checked against the
widget first, with `lispm-comfyui-check-value'."
  (let* ((definition (gethash (lispm-comfyui-node-type node) types))
         (alist (lispm-comfyui-node-widget-alist node types))
         (cell (or (assoc name alist)
                   (signal 'lispm-comfyui-error
                           (list (format "Node #%s has no widget %s"
                                         (lispm-comfyui-node-id node) name)))))
         (value (if (string-suffix-p "/control" name)
                    (if (member value lispm-comfyui-controls) value
                      (signal 'lispm-comfyui-error
                              (list (format "A control is one of %s"
                                            (string-join lispm-comfyui-controls ", ")))))
                  (lispm-comfyui-check-value
                   (lispm-comfyui--widget-spec node types name) value))))
    (setcdr cell value)
    (let ((values (lispm-comfyui-node-values node)))
      (when (eq (car-safe values) :promoted)
        (setf (alist-get name (cdr values) nil nil #'equal) value)
        (cl-return-from lispm-comfyui-set-widget value))
      (when (and (not (lispm-comfyui-values-by-name-p values))
                 (seq-find (lambda (widget) (null (plist-get widget :index)))
                           (lispm-comfyui-node-widgets node types)))
        ;; Widgets a choice brings that a list of values has no room
        ;; for: the node's values are saved by name from now on.
        (setq values (cons :object (mapcar (lambda (entry) (cons (intern (car entry)) (cdr entry)))
                                           (seq-remove (lambda (entry)
                                                         (string-suffix-p "/control" (car entry)))
                                                       alist))))
        (setf (lispm-comfyui-node-values node) values))
      (if (lispm-comfyui-values-by-name-p values)
          (setf (alist-get (intern name) (cdr values)) value)
        (setf (lispm-comfyui-node-values node)
              (lispm-comfyui-values-from-alist definition alist values))))
    value))

(defun lispm-comfyui-after-run (node types)
  "Change NODE's widgets, of TYPES, as their controls say after a run.
Returns non-nil if any changed."
  (let ((changed nil))
    (dolist (widget (and (listp (lispm-comfyui-node-values node))
                         (not (keywordp (car (lispm-comfyui-node-values node))))
                         (lispm-comfyui-node-widgets node types)))
      (let* ((values (lispm-comfyui-node-values node))
             (control (lispm-comfyui-widget-control widget values))
             (spec (plist-get widget :spec))
             (value (lispm-comfyui-widget-value widget values))
             (min (or (lispm-comfyui-spec-option spec 'min) 0))
             (max (or (lispm-comfyui-spec-option spec 'max) most-positive-fixnum))
             (new
              (pcase (cons control (plist-get widget :kind))
                (`("randomize" . int)
                 (+ min (random (max 1 (min (- max min) 1125899906842624)))))
                (`("increment" . int) (min max (1+ value)))
                (`("decrement" . int) (max min (1- value)))
                (`(,(or "randomize" "increment" "decrement") . combo)
                 (let* ((choices (lispm-comfyui-widget-choices spec))
                        (position (or (seq-position choices value) 0)))
                   (pcase control
                     ("randomize" (seq-random-elt choices))
                     ("increment" (nth (min (1- (length choices)) (1+ position)) choices))
                     (_ (nth (max 0 (1- position)) choices)))))
                (_ value))))
        (unless (equal new value)
          (setq changed t)
          (setf (nth (plist-get widget :index) (lispm-comfyui-node-values node)) new))))
    changed))


;;;; Placing nodes

(defun lispm-comfyui-place (graph node &optional near)
  "Put NODE, of GRAPH, where it overlaps no other node.
It goes right of the nodes feeding it, or right of NEAR, another node,
or at the left of the graph, and down from there until it is clear."
  (let* ((others (remq node (lispm-comfyui-graph-nodes graph)))
         (feeders (delq nil (cl-loop for index from 0 below (length (lispm-comfyui-node-inputs node))
                                     for link = (lispm-comfyui-input-link graph node index)
                                     when link
                                     collect (lispm-comfyui-node graph (lispm-comfyui-link-from link)))))
         (anchors (or feeders (and near (list near))))
         (x (if anchors
                (+ 60 (apply #'max (mapcar (lambda (other) (+ (lispm-comfyui-node-x other)
                                                              (or (lispm-comfyui-node-width other) 200)))
                                           anchors)))
              (if others (apply #'min (mapcar #'lispm-comfyui-node-x others)) 0)))
         (y (if anchors (apply #'min (mapcar #'lispm-comfyui-node-y anchors))
              (if others (+ 60 (apply #'max (mapcar (lambda (other) (+ (lispm-comfyui-node-y other)
                                                                       (or (lispm-comfyui-node-height other) 100)))
                                                    others)))
                0)))
         (width (or (lispm-comfyui-node-width node) 240))
         (height (or (lispm-comfyui-node-height node) 100)))
    (while (seq-find (lambda (other)
                       (and (< x (+ (lispm-comfyui-node-x other) (or (lispm-comfyui-node-width other) 200) 20))
                            (< (lispm-comfyui-node-x other) (+ x width 20))
                            (< y (+ (lispm-comfyui-node-y other) (or (lispm-comfyui-node-height other) 100) 50))
                            (< (lispm-comfyui-node-y other) (+ y height 50))))
                     others)
      (setq y (+ y 40)))
    (setf (lispm-comfyui-node-x node) x
          (lispm-comfyui-node-y node) y)))

(defun lispm-comfyui-graph-from-prompt (prompt types)
  "A graph of PROMPT, as ComfyUI's server takes it, laid out left to right.
PROMPT is an alist from node numbers to their inputs and types, as
`json-parse-string' reads it with `:object-type' `alist'.  Each node
goes in the column after those feeding it."
  (let ((graph (lispm-comfyui-graph-create))
        (made (make-hash-table :test #'equal))
        (depth (make-hash-table :test #'equal)))
    (pcase-dolist (`(,key . ,entry) prompt)
      (let* ((type (lispm-comfyui--field entry 'class_type))
             (definition (or (gethash type types)
                             (signal 'lispm-comfyui-error
                                     (list (format "The server has no node type %s" type)))))
             (node (lispm-comfyui-node-make graph definition type 0 0))
             (id (string-to-number (format "%s" key))))
        (when (> id 0)
          (setf (lispm-comfyui-node-id node) id
                (lispm-comfyui-graph-last-node-id graph)
                (max id (lispm-comfyui-graph-last-node-id graph))))
        (when-let* ((title (lispm-comfyui--field (lispm-comfyui--field entry '_meta) 'title)))
          (unless (equal title (lispm-comfyui-type-title definition))
            (setf (lispm-comfyui-node-title node) title)))
        (puthash (format "%s" key) node made)
        (setf (lispm-comfyui-graph-nodes graph)
              (append (lispm-comfyui-graph-nodes graph) (list node)))))
    (pcase-dolist (`(,key . ,entry) prompt)
      (let ((node (gethash (format "%s" key) made)))
        (pcase-dolist (`(,name . ,value) (lispm-comfyui--field entry 'inputs))
          (let ((name (symbol-name name)))
            (if (and (vectorp value) (= (length value) 2) (stringp (aref value 0)))
                (when-let* ((from (gethash (aref value 0) made)))
                  (lispm-comfyui-graph-connect graph types from (aref value 1) node name))
              (ignore-errors (lispm-comfyui-set-widget node types name value)))))))
    (cl-labels ((depth-of (node seen)
                  (or (gethash (lispm-comfyui-node-id node) depth)
                      (puthash (lispm-comfyui-node-id node)
                               (if (memq node seen) 0
                                 (1+ (apply #'max -1
                                            (cl-loop for link in (lispm-comfyui-graph-links graph)
                                                     when (equal (lispm-comfyui-link-to link)
                                                                 (lispm-comfyui-node-id node))
                                                     collect (depth-of (lispm-comfyui-node
                                                                        graph (lispm-comfyui-link-from link))
                                                                       (cons node seen))))))
                               depth))))
      (let ((columns (make-hash-table)))
        (dolist (node (lispm-comfyui-graph-nodes graph))
          (let* ((column (depth-of node nil))
                 (y (gethash column columns 0)))
            (setf (lispm-comfyui-node-x node) (* column 320)
                  (lispm-comfyui-node-y node) y)
            (puthash column (+ y 60 (lispm-comfyui-node-estimated-height node types)) columns)))))
    graph))

(defun lispm-comfyui-node-estimated-height (node types)
  "About how tall NODE, of TYPES, is drawn, below its title."
  (+ 12 (* 22 (+ (max (length (lispm-comfyui-node-inputs node))
                      (length (lispm-comfyui-node-outputs node)))
                 (length (lispm-comfyui-node-widgets node types))))))

(provide 'lispm-comfyui-graph-model)
;;; lispm-comfyui-graph-model.el ends here
