;;; lispm-comfyui-edit.el --- Editing ComfyUI workflows and subgraphs  -*- lexical-binding: t; -*-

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

;; Interactive graph editing commands, undo/redo, node creation,
;; widget editing, socket linking, and subgraph manipulation.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'lispm-ui-ask)
(require 'lispm-ui-form)
(require 'lispm-ui-menu)
(require 'lispm-comfyui-graph)
(require 'lispm-comfyui-client)
(require 'lispm-comfyui-canvas)
(require 'lispm-comfyui-view)

;;;; Changing the graph

(defun lispm-comfyui--remember ()
  "Keep the workflow as it is now, to undo to."
  (push (list (lispm-comfyui-graph-copy lispm-comfyui--root) lispm-comfyui--path lispm-comfyui--selected)
        lispm-comfyui--undo)
  (when (> (length lispm-comfyui--undo) 200)
    (setq lispm-comfyui--undo (seq-take lispm-comfyui--undo 200)))
  (setq lispm-comfyui--redo nil)
  (cl-incf lispm-comfyui--tick))

(defmacro lispm-comfyui--change (&rest body)
  "Run BODY, which changes the workflow, as one step to undo; draw anew.
If BODY fails, the workflow is as it was.  The subgraphs' nodes are
made to have their subgraphs' inputs after."
  (declare (indent 0) (debug t))
  (let ((before (make-symbol "before"))
        (selected (make-symbol "selected"))
        (path (make-symbol "path")))
    `(let ((,before (lispm-comfyui-graph-copy lispm-comfyui--root))
           (,selected lispm-comfyui--selected)
           (,path lispm-comfyui--path))
       (condition-case err
           (prog1 (progn ,@body)
             (lispm-comfyui-align-instances lispm-comfyui--root (lispm-comfyui-cached-types))
             (push (list ,before ,path ,selected) lispm-comfyui--undo)
             (setq lispm-comfyui--redo nil
                   lispm-comfyui--modified t)
             (cl-incf lispm-comfyui--tick)
             (lispm-comfyui--relayout)
             (lispm-comfyui--draw))
         (error (lispm-comfyui--set-root ,before ,path)
                (signal (car err) (cdr err)))))))

(defun lispm-comfyui--restore (step)
  "Show the workflow of STEP, (WORKFLOW PATH SELECTED), as it was."
  (pcase-let ((`(,root ,path ,selected) step))
    (lispm-comfyui--set-root root path)
    (setq lispm-comfyui--modified t)
    (lispm-comfyui--select (and (lispm-comfyui-node lispm-comfyui--graph selected) selected))))

(defun lispm-comfyui-undo ()
  "Undo the last change to the workflow."
  (interactive)
  (let ((step (or (pop lispm-comfyui--undo) (user-error "Nothing to undo"))))
    (push (list lispm-comfyui--root lispm-comfyui--path lispm-comfyui--selected) lispm-comfyui--redo)
    (lispm-comfyui--restore step)))

(defun lispm-comfyui-redo ()
  "Do again the change last undone."
  (interactive)
  (let ((step (or (pop lispm-comfyui--redo) (user-error "Nothing to redo"))))
    (push (list lispm-comfyui--root lispm-comfyui--path lispm-comfyui--selected) lispm-comfyui--undo)
    (lispm-comfyui--restore step)))


(defun lispm-comfyui--type-candidates (types &optional predicate)
  "Completion candidates for the node types of TYPES PREDICATE accepts.
An alist from what is shown, the type's title and name, to the name."
  (let (candidates)
    (maphash (lambda (name definition)
               (when (or (null predicate) (funcall predicate definition))
                 (let ((title (lispm-comfyui-type-title definition)))
                   (push (cons (if (equal title name) name (format "%s  (%s)" title name)) name)
                         candidates))))
             types)
    (sort candidates (lambda (a b) (string< (car a) (car b))))))

(defun lispm-comfyui--type-matches-p (name definition words)
  "Non-nil if the node type NAME, of DEFINITION, matches all WORDS."
  (let* ((title (or (lispm-comfyui-type-title definition) ""))
         (category (or (lispm-comfyui--field definition 'category) ""))
         (description (or (lispm-comfyui--field definition 'description) ""))
         (aliases (let ((raw (lispm-comfyui--field definition 'search_aliases)))
                    (if (or (listp raw) (vectorp raw))
                        (mapconcat (lambda (x) (format "%s" x)) raw " ")
                      "")))
         (text (downcase (string-join (list name title category description aliases) " "))))
    (seq-every-p (lambda (word) (string-search word text)) words)))

(defun lispm-comfyui--type-menu-tree (types candidates)
  "A hierarchical menu of CANDIDATES, grouped by their category in TYPES."
  (if (<= (length candidates) 20)
      (mapcar (pcase-lambda (`(,label . ,name))
                (list :label label :value name))
              candidates)
    (let ((root nil))
      (cl-labels
          ((insert-path (tree parts item)
             (if (null parts)
                 (append tree (list item))
               (let* ((part (car parts))
                      (rest (cdr parts))
                      (entry (seq-find (lambda (node)
                                         (and (plist-get node :submenu)
                                              (equal (plist-get node :label) part)))
                                       tree)))
                 (if entry
                     (progn
                       (plist-put entry :submenu
                                  (insert-path (plist-get entry :submenu) rest item))
                       tree)
                   (append tree
                           (list (list :label part
                                       :submenu (insert-path nil rest item))))))))
           (sort-tree (tree)
             (let ((menus nil) (leaves nil))
               (dolist (node tree)
                 (if (plist-get node :submenu)
                     (progn
                       (plist-put node :submenu (sort-tree (plist-get node :submenu)))
                       (push node menus))
                   (push node leaves)))
               (append (sort menus (lambda (a b)
                                     (string< (downcase (plist-get a :label))
                                              (downcase (plist-get b :label)))))
                       (sort leaves (lambda (a b)
                                      (string< (downcase (plist-get a :label))
                                               (downcase (plist-get b :label)))))))))
        (pcase-dolist (`(,label . ,name) candidates)
          (let* ((definition (gethash name types))
                 (category (or (lispm-comfyui--field definition 'category) "other"))
                 (parts (or (split-string category "/" t "[ \t]+") '("other")))
                 (title (or (and definition (lispm-comfyui-type-title definition)) label)))
            (setq root (insert-path root parts (list :label title :value name)))))
        (sort-tree root)))))

(defun lispm-comfyui--search-type-ui (types prompt candidates)
  "Search CANDIDATES of TYPES in a modal prompt, then choose in a menu."
  (let* ((query (let ((lispm-ui-in-gui-action t))
                  (lispm-ui-form-prompt prompt)))
         (words (split-string (downcase (or query "")) "[ ,]+" t))
         (matches (if (null words)
                      candidates
                    (seq-filter (pcase-lambda (`(,_ . ,name))
                                  (when-let* ((def (gethash name types)))
                                    (lispm-comfyui--type-matches-p name def words)))
                                candidates))))
    (cond
     ((null matches)
      (user-error "No node type matches %s" query))
     ((null (cdr matches))
      (cdar matches))
     (t
      (let ((chosen (lispm-ui-menu-choose
                     (if (<= (length matches) 30)
                         (mapcar (pcase-lambda (`(,label . ,name))
                                   (list :label label :value name))
                                 matches)
                       (lispm-comfyui--type-menu-tree types matches)))))
        (or (plist-get chosen :value) (signal 'quit nil)))))))

(defun lispm-comfyui--read-type (types prompt &optional predicate)
  "Read the name of a node type of TYPES PREDICATE accepts, asking PROMPT."
  (let ((candidates (lispm-comfyui--type-candidates types predicate)))
    (unless candidates (user-error "No matching node types"))
    (if (lispm-ui-popup-available-p)
        (let* ((items (cons (list :label "Search…" :value :search)
                            (cons 'separator
                                  (lispm-comfyui--type-menu-tree types candidates))))
               (chosen (lispm-ui-menu-choose items))
               (value (plist-get chosen :value)))
          (cond ((null chosen) (signal 'quit nil))
                ((eq value :search) (lispm-comfyui--search-type-ui types prompt candidates))
                (t value)))
      (let* ((completion-extra-properties
              (list :annotation-function
                    (lambda (candidate)
                      (when-let* ((definition (gethash (cdr (assoc candidate candidates)) types))
                                  (category (lispm-comfyui--field definition 'category)))
                        (concat "  " (propertize category 'face 'completions-annotations))))))
             (choice (completing-read prompt candidates nil t)))
        (or (cdr (assoc choice candidates)) (user-error "No such node type"))))))

(defun lispm-comfyui--accepts (definition type)
  "Non-nil if a node of DEFINITION has an input taking TYPE."
  (seq-some (pcase-lambda (`(,_ ,spec ,_))
              (lispm-comfyui-types-match-p type (lispm-comfyui-socket-type spec)))
            (lispm-comfyui-type-inputs definition)))

(defun lispm-comfyui--gives (definition type)
  "Non-nil if a node of DEFINITION has an output of TYPE."
  (seq-some (pcase-lambda (`(,_ ,output)) (lispm-comfyui-types-match-p output type))
            (lispm-comfyui-type-outputs definition)))

(defun lispm-comfyui-add-node ()
  "Add a node of a type asked for.
On an output chosen, the node is one taking what it gives, linked to
it; on an input, one giving what it takes, linked from it."
  (interactive)
  (let* ((types (lispm-comfyui--need-types))
         (item (lispm-comfyui--item))
         (from (lispm-comfyui--node))
         (slot (plist-get item :slot))
         (kind (and slot (plist-get item :kind)))
         (type (and slot (if (eq kind 'input)
                             (lispm-comfyui-input-type from types (plist-get item :index))
                           (lispm-comfyui-slot-type slot))))
         (around (lispm-comfyui--ancestors))
         (name (lispm-comfyui--read-type
                types
                (pcase kind
                  ('output (format "Add a node taking %s: " type))
                  ('input (format "Add a node giving %s: " type))
                  (_ "Add a node: "))
                ;; Not a node of a subgraph it would be inside.
                (lambda (definition)
                  (and (not (member (alist-get 'name definition) around))
                       (pcase kind
                         ('output (lispm-comfyui--accepts definition type))
                         ('input (lispm-comfyui--gives definition type))
                         (_ t)))))))
    (lispm-comfyui--change
      (let ((node (lispm-comfyui-graph-add-node lispm-comfyui--graph types name)))
        (pcase kind
          ('output
           (let ((input (car (seq-find (pcase-lambda (`(,_ ,spec ,_))
                                         (lispm-comfyui-types-match-p
                                          type (lispm-comfyui-socket-type spec)))
                                       (lispm-comfyui-type-inputs (gethash name types))))))
             (lispm-comfyui-graph-connect lispm-comfyui--graph types from (plist-get item :index)
                                    node input)))
          ('input
           (let ((output (seq-position (lispm-comfyui-node-outputs node) type
                                       (lambda (slot type)
                                         (lispm-comfyui-types-match-p
                                          (lispm-comfyui-slot-type slot) type)))))
             (lispm-comfyui-graph-connect lispm-comfyui--graph types node output from
                                    (lispm-comfyui-slot-name slot)))))
        (if (eq kind 'input)
            (progn (setf (lispm-comfyui-node-x node) (- (lispm-comfyui-node-x from) 300)
                         (lispm-comfyui-node-y node) (lispm-comfyui-node-y from))
                   (lispm-comfyui--clear-place node))
          (lispm-comfyui-place lispm-comfyui--graph node from)
          (lispm-comfyui--clear-place node))
        (setq lispm-comfyui--selected (lispm-comfyui-node-id node)
              lispm-comfyui--focus 0)))
    (lispm-comfyui--select lispm-comfyui--selected)))

(defun lispm-comfyui--ancestors ()
  "The types of the subgraphs' nodes entered: those the graph shown is inside."
  (let ((graph lispm-comfyui--root) (types nil))
    (dolist (id lispm-comfyui--path (nreverse types))
      (let ((node (and graph (lispm-comfyui-node graph id))))
        (when node
          (push (lispm-comfyui-node-type node) types)
          (setq graph (when-let* ((subgraph (lispm-comfyui-node-subgraph lispm-comfyui--root node)))
                        (lispm-comfyui-subgraph-graph subgraph))))))))

(defun lispm-comfyui--clear-place (node)
  "Move NODE down until it overlaps no other node, as each is drawn."
  (cl-loop repeat 200
           do (lispm-comfyui--relayout)
           for box = (lispm-comfyui-canvas-box
                      (lispm-comfyui-canvas-place lispm-comfyui--layout (lispm-comfyui-node-id node)))
           while (seq-find (lambda (place)
                             (and (not (eq (plist-get place :node) node))
                                  (pcase-let ((`(,x1 ,y1 ,x2 ,y2) (lispm-comfyui-canvas-box place)))
                                    (and (< (nth 0 box) (+ x2 20)) (< x1 (+ (nth 2 box) 20))
                                         (< (nth 1 box) (+ y2 30)) (< y1 (+ (nth 3 box) 30))))))
                           lispm-comfyui--layout)
           do (cl-incf (lispm-comfyui-node-y node) 40)))

(cl-defun lispm-comfyui-delete-node ()
  "Delete the node chosen, and its links.
On an input or output of the subgraph shown, that input or output goes."
  (interactive)
  (when (lispm-comfyui--io-p (lispm-comfyui--need-node))
    (cl-return-from lispm-comfyui-delete-node (lispm-comfyui--remove-io-slot)))
  (let* ((node (lispm-comfyui--need-node))
         (place (lispm-comfyui-canvas-place lispm-comfyui--layout (lispm-comfyui-node-id node)))
         (origin (lispm-comfyui--centre place))
         (next (car (sort (seq-remove (lambda (other) (eq other place)) (copy-sequence lispm-comfyui--layout))
                          (lambda (a b)
                            (let ((ca (lispm-comfyui--centre a)) (cb (lispm-comfyui--centre b)))
                              (< (+ (abs (- (car ca) (car origin))) (abs (- (cdr ca) (cdr origin))))
                                 (+ (abs (- (car cb) (car origin))) (abs (- (cdr cb) (cdr origin)))))))))))
    (lispm-comfyui--change
      (lispm-comfyui-remove-node lispm-comfyui--graph node)
      (setq lispm-comfyui--selected (and next (lispm-comfyui-node-id (plist-get next :node)))
            lispm-comfyui--focus 0))))

(defun lispm-comfyui-duplicate-node ()
  "Add a copy of the node chosen, without its links, beside it."
  (interactive)
  (let* ((node (lispm-comfyui--need-node))
         (types (lispm-comfyui--need-types)))
    (when (lispm-comfyui--io-p node) (user-error "A subgraph's inputs and outputs are not copied"))
    (lispm-comfyui--change
      (let ((copy (lispm-comfyui-graph-add-node lispm-comfyui--graph types (lispm-comfyui-node-type node))))
        (setf (lispm-comfyui-node-values copy) (copy-tree (lispm-comfyui-node-values node) t)
              (lispm-comfyui-node-title copy) (lispm-comfyui-node-title node)
              (lispm-comfyui-node-width copy) (lispm-comfyui-node-width node)
              (lispm-comfyui-node-x copy) (+ (lispm-comfyui-node-x node) 30)
              (lispm-comfyui-node-y copy) (+ (lispm-comfyui-node-y node) 30))
        (lispm-comfyui--clear-place copy)
        (setq lispm-comfyui--selected (lispm-comfyui-node-id copy))))
    (lispm-comfyui--select lispm-comfyui--selected)))

(defun lispm-comfyui--set (node name value)
  "Set NODE's widget NAME to VALUE, as one change."
  (lispm-comfyui--change
    (lispm-comfyui-set-widget node (lispm-comfyui--types) name value)))

(defvar-local lispm-comfyui--text-target nil
  "Where the text of this buffer goes: (BUFFER NODE-ID WIDGET).")

(define-minor-mode lispm-comfyui-text-mode
  "Editing the text of a widget of a ComfyUI workflow.
\\<lispm-comfyui-text-mode-map>\\[lispm-comfyui-text-done] sets it, \\[lispm-comfyui-text-cancel] leaves it as it was."
  :keymap (define-keymap
            "C-c C-c" #'lispm-comfyui-text-done
            "C-c C-k" #'lispm-comfyui-text-cancel)
  (setq-local header-line-format
              (substitute-command-keys
               " \\<lispm-comfyui-text-mode-map>\\[lispm-comfyui-text-done] sets the text, \\[lispm-comfyui-text-cancel] leaves it")))

(defun lispm-comfyui-text-done ()
  "Set the widget to this buffer's text."
  (interactive)
  (pcase-let ((`(,buffer ,id ,name) lispm-comfyui--text-target)
              (text (buffer-substring-no-properties (point-min) (point-max))))
    (quit-window t)
    (when (buffer-live-p buffer)
      (pop-to-buffer buffer)
      (with-current-buffer buffer
        (when-let* ((node (lispm-comfyui-node lispm-comfyui--graph id)))
          (lispm-comfyui--set node name text))))))

(defun lispm-comfyui-text-cancel ()
  "Leave the widget's text as it was."
  (interactive)
  (let ((buffer (car lispm-comfyui--text-target)))
    (quit-window t)
    (when (buffer-live-p buffer) (pop-to-buffer buffer))))

(defun lispm-comfyui--edit-text (node name value)
  "Edit VALUE, the text of NODE's widget NAME, in a buffer of its own."
  (let ((buffer (current-buffer))
        (edit (generate-new-buffer (format "*ComfyUI: %s %s*" (lispm-comfyui-node-name node) name))))
    (with-current-buffer edit
      (text-mode)
      (insert value)
      (goto-char (point-min))
      (setq-local lispm-comfyui--text-target (list buffer (lispm-comfyui-node-id node) name))
      (lispm-comfyui-text-mode))
    (pop-to-buffer edit '((display-buffer-below-selected) (window-height . 12)))))

(defconst lispm-comfyui--upload-extensions '("png" "jpg" "jpeg" "webp")
  "The ends of the names of the pictures an image is uploaded from: PNG,
JPEG and WebP, as ComfyUI's frontend takes them.")

(defun lispm-comfyui--image-file-p (file)
  "Non-nil if FILE is a picture an image is uploaded from, by its name."
  (member (downcase (or (file-name-extension file) "")) lispm-comfyui--upload-extensions))

(defun lispm-comfyui--upload (node name)
  "Upload an image chosen in LispM UI's file dialog, which shows the
pictures ComfyUI takes, and make it the image NODE's widget NAME loads.
Nothing is uploaded when none is chosen."
  (when-let* ((file (lispm-ui-choose-file :title "Upload an Image"
                                          :predicate #'lispm-comfyui--image-file-p
                                          :preview t))
              (buffer (current-buffer))
              (id (lispm-comfyui-node-id node)))
    (setq lispm-comfyui--status (format "Uploading %s…" (file-name-nondirectory file)))
    (lispm-comfyui--draw-soon)
    (lispm-comfyui-upload-image
     file
     (lambda (answer error)
       (with-current-buffer buffer
         (if error
             (progn (setq lispm-comfyui--status nil) (message "Cannot upload: %s" error))
           (let ((uploaded (concat (let ((folder (alist-get 'subfolder answer)))
                                     (if (and (stringp folder) (not (string-empty-p folder)))
                                         (concat folder "/") ""))
                                   (alist-get 'name answer))))
             (lispm-comfyui-types-of-server
              (lambda (_types _error)
                (with-current-buffer buffer
                  (setq lispm-comfyui--status nil)
                  (when-let* ((node (lispm-comfyui-node lispm-comfyui--graph id)))
                    (condition-case err (lispm-comfyui--set node name uploaded)
                      (lispm-comfyui-error (message "%s" (cadr err)))))))
              t))))))))

(defun lispm-comfyui--edit-widget (node widget &optional control)
  "Ask for a new value of NODE's WIDGET, or of its CONTROL, and set it."
  (let* ((name (plist-get widget :name))
         (spec (plist-get widget :spec))
         (values (lispm-comfyui-node-values node))
         (value (lispm-comfyui-widget-value widget values)))
    (if control
        (lispm-comfyui--set node (concat name "/control")
                            (lispm-comfyui--choose (format "%s after each run: " name)
                                                   lispm-comfyui-controls
                                                   (lispm-comfyui-widget-control widget values)))
      (pcase (plist-get widget :kind)
        ('boolean (lispm-comfyui--set node name (if (memq value '(nil :false)) t :false)))
        ((or 'int 'float)
         (let ((min (lispm-comfyui-spec-option spec 'min))
               (max (lispm-comfyui-spec-option spec 'max)))
           (lispm-comfyui--set
            node name
            (lispm-comfyui--read-number
             (format "%s%s: " name
                     (if (or (numberp min) (numberp max))
                         (format " (%s to %s)" (or min "") (or max "")) ""))
             value))))
        ('string
         (if (lispm-comfyui-spec-option spec 'multiline)
             (lispm-comfyui--edit-text node name value)
           (lispm-comfyui--set node name (lispm-comfyui--read-string (format "%s: " name) value))))
        (_
         (let* ((upload (lispm-comfyui-spec-option spec 'image_upload))
                (choices (lispm-comfyui-widget-choices spec))
                (choice (lispm-comfyui--choose
                         (format "%s: " name)
                         (if upload (cons "Upload a file…" choices) choices)
                         value)))
           (if (and upload (equal choice "Upload a file…"))
               (lispm-comfyui--upload node name)
             (lispm-comfyui--set node name choice))))))))

(defun lispm-comfyui-edit-value ()
  "Set the value of a widget of the node chosen, asked for by name."
  (interactive)
  (let* ((node (lispm-comfyui--need-node))
         (widgets (lispm-comfyui-node-widgets node (lispm-comfyui--need-types)))
         (item (lispm-comfyui--item))
         (name (if (memq (plist-get item :kind) '(widget control))
                   (plist-get item :name)
                 (lispm-comfyui--choose "Set: "
                                        (mapcar (lambda (widget) (plist-get widget :name)) widgets))))
         (widget (seq-find (lambda (widget) (equal (plist-get widget :name) name)) widgets)))
    (unless widget (user-error "The node has no widget %s" name))
    (lispm-comfyui--edit-widget node widget (eq (plist-get item :kind) 'control))))

(defun lispm-comfyui--sources (types type exclude)
  "Candidates for linking into an input of TYPE: (TEXT NODE OUTPUT).
Every output of TYPE of a node but EXCLUDE; inside a subgraph, its
inputs too, and a new one, NODE then being :new."
  (append
   (cl-loop for node in (append (lispm-comfyui--io-nodes) (lispm-comfyui-graph-nodes lispm-comfyui--graph))
           unless (eq node exclude)
           append (cl-loop for slot in (lispm-comfyui-node-outputs node)
                           for index from 0
                           when (lispm-comfyui-types-match-p (lispm-comfyui-slot-type slot) type)
                           collect (list (if (lispm-comfyui--io-p node)
                                             (format "Subgraph input › %s" (lispm-comfyui-slot-name slot))
                                           (format "#%s %s › %s" (lispm-comfyui-node-id node)
                                                   (lispm-comfyui-node-name node types)
                                                   (lispm-comfyui-slot-name slot)))
                                         node index)))
   (when (and lispm-comfyui--path (not (lispm-comfyui--io-p exclude)))
     (list (list "New input of the subgraph" :new nil)))))

(defun lispm-comfyui--targets (types type exclude)
  "Candidates for linking an output of TYPE to: (TEXT NODE INPUT).
Every input taking TYPE, a widget's too, of a node but EXCLUDE; inside a
subgraph, its outputs too, and a new one, NODE then being :new."
  (append
   (cl-loop for node in (append (lispm-comfyui--io-nodes) (lispm-comfyui-graph-nodes lispm-comfyui--graph))
           unless (eq node exclude)
           append
           (let ((names nil))
             (append
              (cl-loop for slot in (lispm-comfyui-node-inputs node)
                       for index from 0
                       do (push (lispm-comfyui-slot-name slot) names)
                       when (lispm-comfyui-types-match-p type (lispm-comfyui-input-type node types index))
                       collect (list (format "%s › %s%s"
                                             (if (lispm-comfyui--io-p node) "Subgraph output"
                                               (format "#%s %s" (lispm-comfyui-node-id node)
                                                       (lispm-comfyui-node-name node types)))
                                             (lispm-comfyui-slot-name slot)
                                             (if (lispm-comfyui-input-link lispm-comfyui--graph node index)
                                                 "  (linked already)" ""))
                                     node (lispm-comfyui-slot-name slot)))
              (cl-loop for widget in (lispm-comfyui-node-widgets node types)
                       for spec = (plist-get widget :spec)
                       unless (member (plist-get widget :name) names)
                       when (and (member (lispm-comfyui-socket-type spec) '("INT" "FLOAT" "STRING" "BOOLEAN"))
                                 (lispm-comfyui-types-match-p type (lispm-comfyui-socket-type spec)))
                       collect (list (format "#%s %s › %s" (lispm-comfyui-node-id node)
                                             (lispm-comfyui-node-name node types)
                                             (plist-get widget :name))
                                     node (plist-get widget :name))))))
   (when (and lispm-comfyui--path (not (lispm-comfyui--io-p exclude)))
     (list (list "New output of the subgraph" :new nil)))))

(defun lispm-comfyui-connect ()
  "Link the item chosen: an input from an output, an output to an input.
On a widget, an output is linked to feed it instead of its value."
  (interactive)
  (let* ((types (lispm-comfyui--need-types))
         (node (lispm-comfyui--need-node))
         (item (lispm-comfyui--item)))
    (pcase (plist-get item :kind)
      ((and kind (or 'input 'widget))
       (let* ((index (plist-get item :index))
              (name (if (eq kind 'input) (lispm-comfyui-slot-name (plist-get item :slot))
                      (plist-get item :name)))
              (type (if (eq kind 'input) (lispm-comfyui-input-type node types index)
                      (lispm-comfyui-socket-type (plist-get (plist-get item :widget) :spec))))
              (candidates (or (lispm-comfyui--sources types type node)
                              (user-error "No output gives %s; a adds a node that does" type)))
              (choice (assoc (lispm-comfyui--choose (format "Link %s from: " name) candidates)
                             candidates)))
         (lispm-comfyui--change
           (if (eq (nth 1 choice) :new)
               (let* ((subgraph (lispm-comfyui--subgraph-shown))
                      (index (lispm-comfyui-subgraph-add-slot lispm-comfyui--root subgraph 'input name type)))
                 (lispm-comfyui-graph-connect lispm-comfyui--graph types
                                              (lispm-comfyui-subgraph-io-node subgraph 'input) index node name))
             (lispm-comfyui-graph-connect lispm-comfyui--graph types (nth 1 choice) (nth 2 choice) node name)))))
      ('output
       (let* ((type (lispm-comfyui-slot-type (plist-get item :slot)))
              (candidates (or (lispm-comfyui--targets types type node)
                              (user-error "No input takes %s; a adds a node that does" type)))
              (choice (assoc (lispm-comfyui--choose
                              (format "Link %s to: " (lispm-comfyui-slot-name (plist-get item :slot)))
                              candidates)
                             candidates)))
         (lispm-comfyui--change
           (if (eq (nth 1 choice) :new)
               (let* ((subgraph (lispm-comfyui--subgraph-shown))
                      (index (lispm-comfyui-subgraph-add-slot
                              lispm-comfyui--root subgraph 'output
                              (lispm-comfyui-slot-name (plist-get item :slot)) type))
                      (io (lispm-comfyui-subgraph-io-node subgraph 'output)))
                 (lispm-comfyui-graph-connect lispm-comfyui--graph types node (plist-get item :index)
                                              io (lispm-comfyui-slot-name (nth index (lispm-comfyui-node-inputs io)))))
             (lispm-comfyui-graph-connect lispm-comfyui--graph types node (plist-get item :index)
                                          (nth 1 choice) (nth 2 choice))))))
      (_ (user-error "Choose an input, an output or a widget to link (n and p)")))))

(defun lispm-comfyui-disconnect ()
  "Remove the links of the item chosen: into an input, or out of an output."
  (interactive)
  (let* ((node (lispm-comfyui--need-node))
         (item (lispm-comfyui--item)))
    (pcase (plist-get item :kind)
      ('input
       (unless (lispm-comfyui-input-link lispm-comfyui--graph node (plist-get item :index))
         (user-error "The input is not linked"))
       (lispm-comfyui--change
         (lispm-comfyui-graph-disconnect lispm-comfyui--graph node (plist-get item :index))))
      ('output
       (let ((links (lispm-comfyui-output-links lispm-comfyui--graph node (plist-get item :index))))
         (unless links (user-error "The output is not linked"))
         (lispm-comfyui--change
           (dolist (link links)
             (let ((to (lispm-comfyui-node lispm-comfyui--graph (lispm-comfyui-link-to link))))
               (lispm-comfyui-graph-disconnect lispm-comfyui--graph to (lispm-comfyui-link-to-slot link)))))))
      (_ (user-error "Choose an input or an output to unlink (n and p)")))))

(defun lispm-comfyui--remove-io-slot ()
  "Take from the subgraph shown the input or output chosen on its node."
  (let* ((item (lispm-comfyui--item))
         (subgraph (lispm-comfyui--subgraph-shown)))
    (pcase (plist-get item :kind)
      ('output (lispm-comfyui--change
                 (lispm-comfyui-subgraph-remove-slot lispm-comfyui--root subgraph 'input
                                                     (plist-get item :index))))
      ('input (lispm-comfyui--change
                (lispm-comfyui-subgraph-remove-slot lispm-comfyui--root subgraph 'output
                                                    (plist-get item :index))))
      (_ (user-error "Choose one of the subgraph's inputs or outputs to take away (n and p)")))))

(defun lispm-comfyui-act ()
  "Do what the item chosen calls for.
Set a widget's value; link an input or an output; rename the node on
its title."
  (interactive)
  (pcase (plist-get (lispm-comfyui--item) :kind)
    ((or 'widget 'control) (lispm-comfyui-edit-value))
    ((or 'input 'output) (lispm-comfyui-connect))
    ('title (lispm-comfyui-rename-node))
    (_ (lispm-comfyui--select-first))))

(defun lispm-comfyui-rename-node (&optional subgraph)
  "Give the node chosen a title; an empty one gives back its type's name.
On a subgraph's input or output, name that.  With SUBGRAPH, the prefix
argument, on a subgraph's node, name the subgraph, all its nodes'."
  (interactive "P")
  (let* ((node (lispm-comfyui--need-node))
         (item (lispm-comfyui--item))
         (definition (lispm-comfyui-node-subgraph lispm-comfyui--root node)))
    (cond
     ((lispm-comfyui--io-p node)
      (let ((which (pcase (plist-get item :kind)
                     ('output 'input) ('input 'output)
                     (_ (user-error "Choose one of the subgraph's inputs or outputs to name (n and p)")))))
        (let ((name (lispm-comfyui--read-string "Name: " (lispm-comfyui-slot-name (plist-get item :slot)))))
          (when (string-blank-p name) (user-error "A name is needed"))
          (lispm-comfyui--change
            (lispm-comfyui-subgraph-rename-slot lispm-comfyui--root (lispm-comfyui--subgraph-shown)
                                                which (plist-get item :index) name)))))
     ((and subgraph definition)
      (let ((name (lispm-comfyui--read-string "Name of the subgraph: "
                                              (lispm-comfyui-subgraph-name definition))))
        (when (string-blank-p name) (user-error "A name is needed"))
        (lispm-comfyui--change (setf (lispm-comfyui-subgraph-name definition) name))))
     (t
      (let ((title (lispm-comfyui--read-string "Title: "
                                               (lispm-comfyui-node-name node (lispm-comfyui--types)))))
        (lispm-comfyui--change
          (setf (lispm-comfyui-node-title node) (if (string-blank-p title) nil title))))))))

(defun lispm-comfyui--place-io (node x y)
  "Put NODE, a subgraph's inputs' or outputs', at X Y, its body's top left."
  (let* ((subgraph (lispm-comfyui--subgraph-shown))
         (input (eql (lispm-comfyui-node-id node) lispm-comfyui-input-node))
         (saved (if input (lispm-comfyui-subgraph-input-node subgraph)
                  (lispm-comfyui-subgraph-output-node subgraph)))
         (bounding (copy-sequence (or (alist-get 'bounding saved) (vector 0 0 160 60)))))
    (aset bounding 0 x)
    (aset bounding 1 (- y 30))
    (setf (alist-get 'bounding saved) bounding)
    (if input (setf (lispm-comfyui-subgraph-input-node subgraph) saved)
      (setf (lispm-comfyui-subgraph-output-node subgraph) saved))
    (setf (lispm-comfyui-node-x node) x (lispm-comfyui-node-y node) y)))

(defun lispm-comfyui--toggle-mode (mode)
  "Make the node chosen of MODE, or run again if it is already."
  (let ((node (lispm-comfyui--need-node)))
    (when (lispm-comfyui--io-p node) (user-error "A subgraph's inputs and outputs always run"))
    (lispm-comfyui--change
      (setf (lispm-comfyui-node-mode node) (if (eql (lispm-comfyui-node-mode node) mode) 0 mode)))))

(defun lispm-comfyui-bypass ()
  "Bypass the node chosen, or no longer: its inputs pass to its outputs."
  (interactive)
  (lispm-comfyui--toggle-mode 4))

(defun lispm-comfyui-mute ()
  "Mute the node chosen, or no longer: it does not run."
  (interactive)
  (lispm-comfyui--toggle-mode 2))

(defun lispm-comfyui--move (dx dy)
  "Move the node chosen by DX DY on the canvas."
  (let ((node (lispm-comfyui--need-node)))
    (if (and lispm-comfyui--undo (eq last-command this-command))
        (setq lispm-comfyui--modified t)
      (lispm-comfyui--remember)
      (setq lispm-comfyui--modified t))
    (if (lispm-comfyui--io-p node)
        (lispm-comfyui--place-io node (+ (lispm-comfyui-node-x node) dx) (+ (lispm-comfyui-node-y node) dy))
      (cl-incf (lispm-comfyui-node-x node) dx)
      (cl-incf (lispm-comfyui-node-y node) dy))
    (lispm-comfyui--relayout-node node)
    (lispm-comfyui--show-selected)
    (lispm-comfyui--draw)))

(defun lispm-comfyui-move-left () "Move the node chosen left." (interactive) (lispm-comfyui--move -20 0))
(defun lispm-comfyui-move-right () "Move the node chosen right." (interactive) (lispm-comfyui--move 20 0))
(defun lispm-comfyui-move-up () "Move the node chosen up." (interactive) (lispm-comfyui--move 0 -20))
(defun lispm-comfyui-move-down () "Move the node chosen down." (interactive) (lispm-comfyui--move 0 20))


;;;; Subgraphs

(defun lispm-comfyui-enter-subgraph ()
  "Show the inside of the subgraph of the node chosen, to change it.
What changes there changes in all its subgraph's nodes."
  (interactive)
  (let ((node (lispm-comfyui--need-node)))
    (unless (lispm-comfyui-node-subgraph lispm-comfyui--root node)
      (user-error "Not a subgraph's node"))
    (setq lispm-comfyui--path (append lispm-comfyui--path (list (lispm-comfyui-node-id node)))
          lispm-comfyui--graph (lispm-comfyui--graph-at lispm-comfyui--root lispm-comfyui--path)
          lispm-comfyui--marked nil
          lispm-comfyui--selected nil
          lispm-comfyui--focus 0)
    (lispm-comfyui--fit)
    (lispm-comfyui--draw)))

(defun lispm-comfyui-leave-subgraph ()
  "Show what the subgraph shown is inside, its node chosen."
  (interactive)
  (unless lispm-comfyui--path (user-error "Not inside a subgraph"))
  (let ((id (car (last lispm-comfyui--path))))
    (setq lispm-comfyui--path (butlast lispm-comfyui--path)
          lispm-comfyui--graph (lispm-comfyui--graph-at lispm-comfyui--root lispm-comfyui--path)
          lispm-comfyui--marked nil)
    (lispm-comfyui--fit)
    (lispm-comfyui--select id)))

(defun lispm-comfyui-mark ()
  "Mark the node chosen, or no longer, to make a subgraph of the nodes marked."
  (interactive)
  (let ((node (lispm-comfyui--need-node)))
    (when (lispm-comfyui--io-p node) (user-error "A subgraph's inputs and outputs are not marked"))
    (let ((id (lispm-comfyui-node-id node)))
      (setq lispm-comfyui--marked (if (member id lispm-comfyui--marked)
                                      (delete id lispm-comfyui--marked)
                                    (cons id lispm-comfyui--marked))))
    (lispm-comfyui--draw)))

(defun lispm-comfyui-unmark-all ()
  "Mark no node."
  (interactive)
  (setq lispm-comfyui--marked nil)
  (lispm-comfyui--draw))

(defun lispm-comfyui-make-subgraph (name)
  "Make a subgraph, NAME, of the nodes marked, or of the node chosen.
A node of it takes their place, linked as they were."
  (interactive (list (lispm-comfyui--read-string "Name of the subgraph: " nil "New Subgraph")))
  (let* ((types (lispm-comfyui--need-types))
         (nodes (or (delq nil (mapcar (lambda (id) (lispm-comfyui-node lispm-comfyui--graph id))
                                      lispm-comfyui--marked))
                    (let ((node (lispm-comfyui--need-node)))
                      (when (lispm-comfyui--io-p node) (user-error "Choose or mark the nodes"))
                      (list node)))))
    (ignore types)
    (lispm-comfyui--change
      (let ((node (lispm-comfyui-graph-convert-to-subgraph
                   lispm-comfyui--graph (lispm-comfyui-cached-types) nodes name)))
        (setq lispm-comfyui--marked nil
              lispm-comfyui--selected (lispm-comfyui-node-id node)
              lispm-comfyui--focus 0)))
    (lispm-comfyui--select lispm-comfyui--selected)))

(defun lispm-comfyui-unpack-subgraph ()
  "Put the nodes inside the subgraph's node chosen in its place."
  (interactive)
  (let ((node (lispm-comfyui--need-node)))
    (unless (lispm-comfyui-node-subgraph lispm-comfyui--root node)
      (user-error "Not a subgraph's node"))
    (lispm-comfyui--need-types)
    (lispm-comfyui--change
      (let ((nodes (lispm-comfyui-graph-unpack lispm-comfyui--graph (lispm-comfyui-cached-types) node)))
        (setq lispm-comfyui--selected (and nodes (lispm-comfyui-node-id (car nodes)))
              lispm-comfyui--focus 0)))
    (lispm-comfyui--select lispm-comfyui--selected)))

(defun lispm-comfyui--subgraph-node-p ()
  "Non-nil if the node chosen is a subgraph's."
  (when-let* ((node (lispm-comfyui--node)))
    (lispm-comfyui-node-subgraph lispm-comfyui--root node)))
(defun lispm-comfyui--running-p ()
  "Non-nil while a run of this workflow is queued or running."
  (seq-find (lambda (run) (memq (plist-get run :status) '(queued running))) lispm-comfyui--runs))
(defun lispm-comfyui--chosen-p () "Non-nil if a node is chosen." (lispm-comfyui--node))

(provide 'lispm-comfyui-edit)
;;; lispm-comfyui-edit.el ends here
