;;; lispm-comfyui-types.el --- ComfyUI node types and widget schemas  -*- lexical-binding: t; -*-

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

;; Node type definitions parsed from ComfyUI /object_info, socket
;; type matching, and widget specification/value mapping.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;;;; Node types

(defun lispm-comfyui-types (object-info)
  "A table of node types from OBJECT-INFO, what /object_info says.
OBJECT-INFO is that JSON as `json-parse-string' reads it with
`:object-type' `alist'.  The table maps each type's name, a string,
to its definition."
  (let ((types (make-hash-table :test #'equal :size (length object-info))))
    (pcase-dolist (`(,name . ,definition) object-info)
      (puthash (if (symbolp name) (symbol-name name) name) definition types))
    types))

(defun lispm-comfyui--field (alist key)
  "The value of KEY, a symbol, in ALIST, a JSON object; nil if absent.
JSON's null and false read as nil."
  (let ((value (alist-get key alist)))
    (if (memq value '(:null :false)) nil value)))

(defun lispm-comfyui-type-title (definition)
  "The name a node type of DEFINITION is shown by."
  (or (lispm-comfyui--field definition 'display_name)
      (lispm-comfyui--field definition 'name)))

(defun lispm-comfyui-spec-type (spec)
  "The type of an input of SPEC: a string, or a vector of choices."
  (aref spec 0))

(defun lispm-comfyui-spec-options (spec)
  "The options of an input of SPEC, an alist."
  (and (> (length spec) 1) (listp (aref spec 1)) (aref spec 1)))

(defun lispm-comfyui-spec-option (spec option)
  "The OPTION, a symbol, of an input of SPEC; nil if absent or false."
  (lispm-comfyui--field (lispm-comfyui-spec-options spec) option))

(defun lispm-comfyui--inputs-of (inputs order)
  "The inputs of INPUTS, an alist of sections, as (NAME SPEC SECTION).
ORDER is the type's input_order, which says the order of each section
when it is there."
  (cl-loop for section in '(required optional)
           for specs = (lispm-comfyui--field inputs section)
           for names = (or (and order (append (lispm-comfyui--field order section) nil))
                           (mapcar (lambda (entry) (symbol-name (car entry))) specs))
           append (cl-loop for name in names
                           for spec = (alist-get (intern name) specs)
                           when (vectorp spec) collect (list name spec section))))

(defun lispm-comfyui-type-inputs (definition)
  "The inputs of a node type of DEFINITION, as (NAME SPEC SECTION).
NAME is a string, SPEC the vector /object_info gives, its type and
options, and SECTION `required' or `optional'.  Hidden inputs are not
among them."
  (lispm-comfyui--inputs-of (lispm-comfyui--field definition 'input)
                            (lispm-comfyui--field definition 'input_order)))

(defun lispm-comfyui-type-outputs (definition)
  "The outputs of a node type of DEFINITION, as (NAME TYPE)."
  (let ((types (append (lispm-comfyui--field definition 'output) nil))
        (names (append (lispm-comfyui--field definition 'output_name) nil)))
    (cl-loop for type in types
             for index from 0
             for name = (or (nth index names) type)
             collect (list (if (stringp name) name (format "%s" name))
                           (if (stringp type) type "COMBO")))))

(defvar lispm-comfyui-widget-types
  '("COLOR" "COLORS" "BOUNDING_BOX" "BOUNDING_BOXES" "CURVE" "RANGE" "TEXTAREA" "PAINTER"
    "COMPOSITOR" "GALLERIA" "CHART" "VIDEO_EDIT" "LOAD_3D" "LOAD_3D_ADVANCED" "PREVIEW_3D"
    "CAMERA_INFO_STATE" "AUDIO_UI" "AUDIOUPLOAD" "AUDIO_RECORD" "WEBCAM"
    "VHSPATH" "VHSFLOAT" "VHSINT" "VHSTIMESTAMP" "ADEWARN" "ADEAUTOSIZE")
  "Types of inputs ComfyUI's frontend shows as widgets holding a value.
Besides numbers, texts, toggles and choices: those of the frontend and
of the custom nodes whose JavaScript makes widgets.")

(defvar lispm-comfyui-display-widget-types '("RESOLUTION_PREVIEW" "MARKDOWN")
  "Types of inputs the frontend shows as widgets that hold no value.")

(defvar lispm-comfyui-computed-widget-types '(("IMAGECOMPARE" . ["" ""]))
  "Types of inputs whose widgets the frontend saves nothing of, with the
value they give the prompt.")

(defun lispm-comfyui-widget-kind (spec)
  "The kind of widget an input of SPEC is, or nil for a socket.
One of `int', `float', `string', `boolean', `combo'; `dynamic', a
dynamic combo, whose choice brings inputs of its own; `other', one of
`lispm-comfyui-widget-types'; `display', one holding no value; and
`computed', one whose value the frontend makes.  An input of several
types is the widget its widgetType option names, if it does."
  (let* ((widget-type (lispm-comfyui-spec-option spec 'widgetType))
         (type (if (stringp widget-type) widget-type (lispm-comfyui-spec-type spec))))
    (cond ((lispm-comfyui-spec-option spec 'forceInput) nil)
          ((vectorp type) 'combo)
          ((equal type "INT") 'int)
          ((equal type "FLOAT") 'float)
          ((equal type "STRING") 'string)
          ((equal type "BOOLEAN") 'boolean)
          ((equal type "COMBO") 'combo)
          ((equal type "COMFY_DYNAMICCOMBO_V3") 'dynamic)
          ((member type lispm-comfyui-widget-types) 'other)
          ((member type lispm-comfyui-display-widget-types) 'display)
          ((assoc type lispm-comfyui-computed-widget-types) 'computed))))

(defun lispm-comfyui--saved-kind-p (kind)
  "Non-nil if a widget of KIND has a value saved among its node's."
  (memq kind '(int float string boolean combo dynamic other)))

(defun lispm-comfyui--control-p (name spec kind)
  "Non-nil if the widget NAME, of SPEC and KIND, changes after each run.
As its type says; without its saying, an integer named seed or
noise_seed does, as ComfyUI's frontend has it."
  (let ((option (assq 'control_after_generate (lispm-comfyui-spec-options spec))))
    (if option
        (not (memq (cdr option) '(nil :false :null)))
      (and (eq kind 'int) (member name '("seed" "noise_seed"))))))

(defun lispm-comfyui-socket-type (spec)
  "The type of the socket of an input of SPEC, a string.
Types that may be any of several are named together with commas, as
ComfyUI's frontend names them; \"*\" is any type."
  (let ((type (lispm-comfyui-spec-type spec)))
    (cond ((vectorp type) "COMBO")
          ((equal type "COMFY_MATCHTYPE_V3")
           (or (lispm-comfyui--field (lispm-comfyui-spec-option spec 'template) 'allowed_types)
               "*"))
          ((equal type "COMFY_AUTOGROW_V3") "*")
          ((equal type "COMFY_DYNAMICCOMBO_V3") "COMBO")
          (t type))))

(defun lispm-comfyui-types-match-p (output input)
  "Non-nil if an output of the type OUTPUT may feed an input of INPUT.
As LiteGraph says: either is any type, \"*\" or empty, or they are the
same, or, separated by commas, share one, case aside."
  (or (member output '("*" "" nil)) (member input '("*" "" nil))
      (equal output input)
      (let ((outputs (split-string (downcase output) "," t " "))
            (inputs (split-string (downcase input) "," t " ")))
        (seq-some (lambda (a) (seq-some (lambda (b) (or (equal a b) (equal a "*") (equal b "*")))
                                        inputs))
                  outputs))))

(defun lispm-comfyui-widget-choices (spec)
  "The choices a combo widget of SPEC offers, retaining their JSON types."
  (let ((type (lispm-comfyui-spec-type spec)))
    (cond ((vectorp type) (append type nil))
          ((equal type "COMFY_DYNAMICCOMBO_V3")
           (mapcar (lambda (option) (lispm-comfyui--field option 'key))
                   (lispm-comfyui-spec-option spec 'options)))
          (t (append (lispm-comfyui-spec-option spec 'options) nil)))))

(defun lispm-comfyui--dynamic-inputs (spec choice)
  "The inputs the CHOICE of a dynamic combo of SPEC brings."
  (when-let* ((option (seq-find (lambda (option)
                                  (equal (lispm-comfyui--field option 'key) choice))
                                (lispm-comfyui-spec-option spec 'options))))
    (lispm-comfyui--inputs-of (lispm-comfyui--field option 'inputs) nil)))

(defun lispm-comfyui-widget-default (spec)
  "The value a new widget of SPEC starts with."
  (let ((default (alist-get 'default (lispm-comfyui-spec-options spec))))
    (pcase (lispm-comfyui-widget-kind spec)
      ('boolean (if (memq default '(nil :null)) :false default))
      ((and kind (or 'int 'float))
       (cond ((numberp default) default)
             ((numberp (lispm-comfyui-spec-option spec 'min))
              (max 0 (lispm-comfyui-spec-option spec 'min)))
             ((eq kind 'int) 0)
             (t 0.0)))
      ('string (if (stringp default) default ""))
      ('other (if (memq default '(nil)) :null default))
      ('computed (cdr (assoc (lispm-comfyui-spec-type spec) lispm-comfyui-computed-widget-types)))
      (_ (if (stringp default) default
           (or (car (lispm-comfyui-widget-choices spec)) ""))))))

(defconst lispm-comfyui-controls '("fixed" "increment" "decrement" "randomize")
  "How a widget with a control changes after each run.")

(defun lispm-comfyui-widgets (definition values)
  "The widgets of a node of the type DEFINITION, whose values are VALUES.
VALUES is the list of the node's widgets' values as saved.  Returns a
list of plists, in the order of their values: :name, the input's name;
:spec, its specification; :kind, as `lispm-comfyui-widget-kind' says;
:index, where its value is in VALUES; and :control, for a widget whose
value changes after each run, where the value saying how is.  The
widgets a dynamic combo's choice brings follow it, named after it
with a dot between."
  (let ((index 0) widgets)
    (cl-labels
        ((walk (inputs prefix)
           (pcase-dolist (`(,name ,spec ,_section) inputs)
             (when-let* ((kind (lispm-comfyui-widget-kind spec))
                         ((not (eq kind 'display))))
               (let ((widget (list :name (concat prefix name) :spec spec :kind kind
                                   :index (and (lispm-comfyui--saved-kind-p kind) index))))
                 (when (lispm-comfyui--saved-kind-p kind)
                   (cl-incf index))
                 (when (lispm-comfyui--control-p (concat prefix name) spec kind)
                   (setq widget (plist-put widget :control index))
                   (cl-incf index))
                 (push widget widgets)
                 (when (eq kind 'dynamic)
                   (walk (lispm-comfyui--dynamic-inputs
                          spec (lispm-comfyui-widget-value widget values))
                         (concat prefix name ".")))
                 (dolist (extra (lispm-comfyui--format-inputs
                                 spec (lispm-comfyui-widget-value widget values)))
                   (push (list :name (car extra) :spec (cadr extra)
                               :kind (lispm-comfyui-widget-kind (cadr extra)) :index nil)
                         widgets)))))))
      (walk (lispm-comfyui-type-inputs definition) ""))
    (nreverse widgets)))

(defun lispm-comfyui--format-inputs (spec choice)
  "The widgets the CHOICE of a combo of SPEC brings, as Video Helper Suite's.
A combo whose options have `formats' brings, for each choice, widgets
of its own, which are not among the node's values as saved in a list:
they have no :index, and hold their defaults until the node's values
are saved by name.  Returns a list of (NAME SPEC)."
  (when-let* ((formats (lispm-comfyui-spec-option spec 'formats))
              ((stringp choice))
              (extras (alist-get (intern choice) formats)))
    (cl-loop for extra across extras
             when (and (vectorp extra) (> (length extra) 1))
             collect (let ((type (aref extra 1)))
                       (list (aref extra 0)
                             (cond ((and (vectorp type) (> (length type) 0)
                                         (stringp (aref type 0))
                                         (member (aref type 0) '("INT" "FLOAT" "STRING" "BOOLEAN"))
                                         (= (length type) 2))
                                    type)
                                   ((> (length extra) 2) (vector type (aref extra 2)))
                                   (t (vector type))))))))

(defun lispm-comfyui-widget-value (widget values)
  "The value WIDGET holds among VALUES, or its default if none is there."
  (let ((index (plist-get widget :index)))
    (if (and index (< index (length values)))
        (nth index values)
      (lispm-comfyui-widget-default (plist-get widget :spec)))))

(defun lispm-comfyui-widget-control (widget values)
  "How WIDGET's value changes after each run, among VALUES, or nil."
  (when-let* ((index (plist-get widget :control)))
    (let ((control (nth index values)))
      (if (member control lispm-comfyui-controls) control "randomize"))))

(defun lispm-comfyui-widget-alist (definition values)
  "VALUES of a node of the type DEFINITION as an alist by widget name.
A control, how a widget's value changes after each run, is under the
widget's name followed by \"/control\"."
  (cl-loop for widget in (lispm-comfyui-widgets definition values)
           collect (cons (plist-get widget :name) (lispm-comfyui-widget-value widget values))
           when (plist-get widget :control)
           collect (cons (concat (plist-get widget :name) "/control")
                         (lispm-comfyui-widget-control widget values))))

(defun lispm-comfyui-values-from-alist (definition alist &optional old)
  "The values of a node of the type DEFINITION whose widgets hold ALIST.
ALIST is as `lispm-comfyui-widget-alist' makes it.  A widget it does
not name gets its default.  OLD are the node's values before: those
after the last widget's, which this does not understand, are kept."
  (let ((values nil) (count 0))
    (cl-labels
        ((walk (inputs prefix)
           (pcase-dolist (`(,name ,spec ,_section) inputs)
             (when-let* ((kind (lispm-comfyui-widget-kind spec))
                         ((lispm-comfyui--saved-kind-p kind)))
               (let* ((full (concat prefix name))
                      (cell (assoc full alist))
                      (value (if cell (cdr cell) (lispm-comfyui-widget-default spec))))
                 (push value values)
                 (cl-incf count)
                 (when (lispm-comfyui--control-p full spec kind)
                   (push (or (cdr (assoc (concat full "/control") alist)) "randomize") values)
                   (cl-incf count))
                 (when (eq kind 'dynamic)
                   (walk (lispm-comfyui--dynamic-inputs spec value) (concat full "."))))))))
      (walk (lispm-comfyui-type-inputs definition) ""))
    (append (nreverse values)
            (nthcdr (lispm-comfyui--values-used (lispm-comfyui-widgets definition old)) old))))

(defun lispm-comfyui--values-used (widgets)
  "How many values WIDGETS, as `lispm-comfyui-widgets' makes them, hold."
  (or (cl-loop for widget in widgets
               maximize (1+ (max (or (plist-get widget :index) -1)
                                 (or (plist-get widget :control) -1))))
      0))

(defun lispm-comfyui-values-by-name-p (values)
  "Non-nil if VALUES, a node's widgets' values, are saved by name.
Some custom nodes save them as an object, which is read as
\=(:object . ALIST)."
  (eq (car-safe values) :object))

(provide 'lispm-comfyui-types)
;;; lispm-comfyui-types.el ends here
