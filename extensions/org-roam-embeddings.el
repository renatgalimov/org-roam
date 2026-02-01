;;; org-roam-embeddings.el --- Embeddings for Org-roam -*- coding: utf-8; lexical-binding: t; -*-
;;;
;; Copyright © 2026
;;
;; Author: Org-roam contributors
;; URL: https://github.com/org-roam/org-roam
;; Keywords: org-mode, roam, convenience
;; Package-Requires: ((emacs "26.1") (org-roam "2.3.1") (llm "0.5.0"))
;;
;; This file is NOT part of GNU Emacs.
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs; see the file COPYING.  If not, write to the
;; Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
;; Boston, MA 02110-1301, USA.

;;; Commentary:
;;
;; This extension adds storage and similarity search for node embeddings using
;; a SQLite vector extension. If the extension cannot be loaded, the feature
;; refuses to enable.
;;

;;; Change Log:
;;

;;; Code:
(require 'cl-lib)
(require 'org-roam)
(require 'org-roam-db)
(require 'org-roam-node)
(require 'org-roam-mode)
(require 'json)
(require 'llm)


;; --------------------------------------------------------------------------- ;;
;;                                   Options                                   ;;
;; --------------------------------------------------------------------------- ;;

(defcustom org-roam-embeddings-max-results 20
  "Maximum number of similar entries to show per node."
  :group 'org-roam
  :type 'integer)

(defcustom org-roam-embeddings-similarity-min-score 0.7
  "Minimum cosine similarity score to include in results."
  :group 'org-roam
  :type 'number)

(defcustom org-roam-embeddings-section-heading "Similar entries:"
  "Heading for the embeddings section in the Org-roam buffer."
  :group 'org-roam
  :type 'string)

(defcustom org-roam-embeddings-provider nil
  "LLM provider for generating embeddings.
Use `org-roam-embeddings-setup-provider' for interactive configuration,
or set directly to an llm provider object with embedding capability.
Example: (make-llm-openai :key \"your-key\" :embedding-model \"text-embedding-3-small\")"
  :group 'org-roam
  :type 'sexp)

;;; Provider setup
(defconst org-roam-embeddings--provider-options
  '(("OpenAI" . (:require llm-openai
                          :constructor make-llm-openai
                          :models ("text-embedding-3-small" "text-embedding-3-large" "text-embedding-ada-002")))
    ("Ollama (local)" . (:require llm-ollama
                                  :constructor make-llm-ollama
                                  :models ("nomic-embed-text" "mxbai-embed-large" "all-minilm" "snowflake-arctic-embed")))
    ("Gemini" . (:require llm-gemini
                          :constructor make-llm-gemini
                          :models ("text-embedding-004" "embedding-001")))
    ("OpenAI Compatible" . (:require llm-openai
                                     :constructor make-llm-openai-compatible
                                     :url-prompt "API base URL: "
                                     :models ("text-embedding-3-small"))))
  "Provider options for interactive setup.")

;;;###autoload
(defun org-roam-embeddings-setup-provider ()
  "Interactively configure the LLM provider for embeddings.
After successful configuration, displays elisp code to add to your init file."
  (interactive)
  (let* ((provider-names (mapcar #'car org-roam-embeddings--provider-options))
         (choice (completing-read "Select embedding provider: " provider-names nil t))
         (config (cdr (assoc choice org-roam-embeddings--provider-options)))
         (require-lib (plist-get config :require))
         (constructor (plist-get config :constructor))
         (models (plist-get config :models))
         (url-prompt (plist-get config :url-prompt))
         (model (completing-read "Select embedding model: " models nil nil (car models)))
         (args (list :embedding-model model))
         (url-value nil))
    (require require-lib)
    (when url-prompt
      (let ((url (read-string url-prompt)))
        (when (and url (not (string-empty-p url)))
          (setq args (plist-put args :url url))
          (setq url-value url))))
    (setq org-roam-embeddings-provider (apply constructor args))
    (if (member 'embeddings (llm-capabilities org-roam-embeddings-provider))
        (org-roam-embeddings--show-init-code require-lib constructor model url-value)
      (setq org-roam-embeddings-provider nil)
      (user-error "Selected provider/model does not support embeddings"))))

(defun org-roam-embeddings--show-init-code (require-lib constructor model url-value)
  "Display init file code in a buffer.
REQUIRE-LIB is the library to require, CONSTRUCTOR is the provider constructor,
MODEL is the embedding model, URL-VALUE is the API URL if applicable."
  (let* ((buf (get-buffer-create "*org-roam-embeddings init*"))
         (needs-key (not (eq constructor 'make-llm-ollama)))
         (key-code (if needs-key
                       "\n        :key \"YOUR-API-KEY\"  ; TODO: Replace with your key"
                     ""))
         (url-code (if url-value
                       (format "\n        :url %S" url-value)
                     "")))
    (with-current-buffer buf
      (erase-buffer)
      (emacs-lisp-mode)
      (insert ";; Add this to your init file to persist the embedding provider configuration.\n\n")
      (insert (format "(require '%s)\n" require-lib))
      (insert (format "(setq org-roam-embeddings-provider\n      (%s\n        :embedding-model %S%s%s))\n"
                      constructor model key-code url-code))
      (goto-char (point-min)))
    (display-buffer buf)
    (message "See buffer for init file code.")))

;;; SQLite vector extension
(defconst org-roam-embeddings--cosine-function "vec_distance_cosine")
(defconst org-roam-embeddings--sqlite-vec-install-dir
  (expand-file-name "sqlite-vec" user-emacs-directory))
(defconst org-roam-embeddings--sqlite-vec-library
  (expand-file-name "vec0.dylib" org-roam-embeddings--sqlite-vec-install-dir))
(defconst org-roam-embeddings--sqlite-vec-install-script
  "https://gist.githubusercontent.com/renatgalimov/9760726f2c13f0f47d1b02ca79baa999/raw/7f6c2673449725553fac9aef13398d1f57c26652/sqlite-vec-0.1.6-install.sh")
(defconst org-roam-embeddings--sqlite3-binary
  "/opt/homebrew/opt/sqlite/bin/sqlite3")

;;; Schema
(defconst org-roam-embeddings--table-schemata
  '((embeddings
     ([(id integer :primary-key :autoincrement)
       (node-id :not-null)
       (rel-pos :not-null)
       model
       dimensions
       vector
       created-at
       content-hash]
      (:foreign-key [node-id] :references nodes [id] :on-delete :cascade)))))

(defconst org-roam-embeddings--table-indices
  '((embeddings-node-id embeddings [node-id])
    (embeddings-model embeddings [model])))

(defun org-roam-embeddings--extension-loaded-p ()
  "Return non-nil if the vector extension is loaded in the current database."
  (condition-case nil
      (progn
        (org-roam-db-query
         (format "SELECT %s('[1.0,0.0]','[0.0,1.0]')"
                 org-roam-embeddings--cosine-function))
        t)
    (error nil)))

(defun org-roam-embeddings--show-error (context err)
  "Show ERR from CONTEXT in a dedicated buffer."
  (let ((buf (get-buffer-create "*org-roam-embeddings errors*")))
    (with-current-buffer buf
      (goto-char (point-max))
      (insert (format "[%s] %s: %s\n"
                      (format-time-string "%Y-%m-%d %H:%M:%S")
                      context
                      (error-message-string err))))
    (display-buffer buf)))

(defun org-roam-embeddings--load-extension ()
  "Load the SQLite vector extension for the current database connection."
  (unless (file-exists-p org-roam-embeddings--sqlite-vec-library)
    (when (y-or-n-p "sqlite-vec not installed. Install now? ")
      (org-roam-embeddings-install-sqlite-vec)))
  (unless (file-exists-p org-roam-embeddings--sqlite-vec-library)
    (user-error "org-roam-embeddings: sqlite-vec not installed"))
  (condition-case err
      (let* ((conn (org-roam-db))
             (conn-class (eieio-object-class-name conn))
             (is-builtin (eq conn-class 'emacsql-sqlite-builtin-connection))
             (is-module (eq conn-class 'emacsql-sqlite-module-connection))
             (has-enable-fn (fboundp 'sqlite3-enable-load-extension)))
        ;; For built-in backend, use sqlite-load-extension (Emacs 29.1+)
        ;; For module backend, use SQL load_extension after enabling it
        (cond
         ;; Built-in Emacs SQLite
         ((and is-builtin (fboundp 'sqlite-load-extension))
          (sqlite-load-extension (oref conn handle)
                                 org-roam-embeddings--sqlite-vec-library))
         ;; External sqlite3 module
         ((and is-module has-enable-fn (slot-boundp conn 'handle))
          (sqlite3-enable-load-extension (oref conn handle) 1)
          (emacsql conn (format "SELECT load_extension('%s')"
                                org-roam-embeddings--sqlite-vec-library)))
         ;; Fallback to SQL load_extension
         (t
          (emacsql conn (format "SELECT load_extension('%s')"
                                org-roam-embeddings--sqlite-vec-library))))
        ;; Verify the extension loaded by testing the cosine function
        (emacsql conn (format "SELECT %s('[1.0,0.0]','[0.0,1.0]')"
                              org-roam-embeddings--cosine-function))
        t)
    (error
     (org-roam-embeddings--show-error "load sqlite-vec" err)
     nil)))

(defun org-roam-embeddings--ensure-extension ()
  "Ensure the SQLite vector extension is loaded in the current database."
  (unless (org-roam-embeddings--extension-loaded-p)
    (org-roam-embeddings--load-extension)))

;;;###autoload
(defun org-roam-embeddings-install-sqlite-vec ()
  "Download sqlite-vec for macOS into ~/.emacs.d/sqlite-vec/.
Sets up the default loadable library path on success."
  (interactive)
  (unless (eq system-type 'darwin)
    (user-error "org-roam-embeddings: installer currently supports macOS only"))
  (let* ((dir org-roam-embeddings--sqlite-vec-install-dir)
         (script (expand-file-name "install.sh" dir)))
    (make-directory dir t)
    (condition-case err
        (url-copy-file org-roam-embeddings--sqlite-vec-install-script script t)
      (error
       (org-roam-embeddings--show-error "download sqlite-vec" err)
       (user-error "org-roam-embeddings: sqlite-vec download failed")))
    (let ((default-directory dir)
          (buf (get-buffer-create "*org-roam-embeddings install*")))
      (with-current-buffer buf
        (erase-buffer))
      (let ((status (call-process "sh" nil buf t script)))
        (unless (and (integerp status) (zerop status))
          (display-buffer buf)
          (user-error "org-roam-embeddings: sqlite-vec install script failed"))))
    (let ((lib (expand-file-name "vec0.dylib" dir)))
      (unless (file-exists-p lib)
        (user-error "org-roam-embeddings: vec0.dylib not found after install"))
      (message "org-roam-embeddings: installed sqlite-vec to %s" lib))))

(defun org-roam-embeddings--ensure-db ()
  "Ensure embeddings tables exist in the current Org-roam database."
  (org-roam-db)
  (pcase-dolist (`(,table ,schema) org-roam-embeddings--table-schemata)
    (org-roam-db-query [:create-table :if-not-exists $i1 $S2] table schema))
  (pcase-dolist (`(,index-name ,table ,columns) org-roam-embeddings--table-indices)
    (org-roam-db-query [:create-index :if-not-exists $i1 :on $i2 $S3]
                       index-name table columns)))

;;; Encoding helpers
(defun org-roam-embeddings--encode-vector (vector)
  "Encode VECTOR as a JSON string for database storage.
VECTOR must be a list of numbers.  Signals an error for any other type."
  (unless (listp vector)
    (error "org-roam-embeddings--encode-vector: expected list, got %S" (type-of vector)))
  (unless (cl-every #'numberp vector)
    (error "org-roam-embeddings--encode-vector: list must contain only numbers"))
  (json-encode vector))

(defun org-roam-embeddings--normalize-vector (vector)
  "Convert VECTOR to a list of numbers.
Accepts: list of numbers, Emacs vector of numbers, or JSON string.
Returns a list of numbers suitable for `org-roam-embeddings--encode-vector'."
  (cond
   ;; Already a list - validate and return
   ((listp vector)
    (unless (cl-every #'numberp vector)
      (error "org-roam-embeddings--normalize-vector: list must contain only numbers"))
    vector)
   ;; Emacs vector - convert to list
   ((vectorp vector)
    (append vector nil))
   ;; JSON string - parse it
   ((stringp vector)
    (let* ((trimmed (if (string-prefix-p "\"" vector)
                        (substring vector 1 -1)  ; Remove outer quotes if double-encoded
                      vector))
           (parsed (json-parse-string trimmed :array-type 'list)))
      (unless (and (listp parsed) (cl-every #'numberp parsed))
        (error "org-roam-embeddings--normalize-vector: parsed JSON is not a list of numbers"))
      parsed))
   (t
    (error "org-roam-embeddings--normalize-vector: unsupported type %S" (type-of vector)))))

;;; Inserts
(cl-defun org-roam-embeddings-insert (&key node-id rel-pos vector model dimensions created-at content-hash)
  "Insert an embedding row into the database."
  (let* ((vec (org-roam-embeddings--encode-vector vector))
         (dimensions (or dimensions (length vector))))
    (org-roam-db-query
     [:insert :into embeddings
              :values [$s1 $s2 $s3 $s4 $s5 $s6 $s7 $s8]]
     nil node-id rel-pos model dimensions vec created-at content-hash)))

;;; Queries
(defun org-roam-embeddings--similar-rows (node-id)
  "Compute similar embeddings for NODE-ID.
Returns rows with cosine similarity scores (1.0 = identical, 0.0 = orthogonal).
Note: vec_distance_cosine returns distance, so we compute 1 - distance for similarity."
  (org-roam-embeddings--ensure-extension)
  (let* ((sql (concat
               "SELECT (1 - " org-roam-embeddings--cosine-function "(source.vector, target.vector)) AS score, "
               "target.id, target.node_id, target.rel_pos, target.model "
               "FROM embeddings source "
               "JOIN embeddings target "
               "WHERE source.node_id = $s1 "
               "AND target.id != source.id "
               "AND target.node_id != source.node_id "
               "AND ((source.model IS NULL AND target.model IS NULL) OR source.model = target.model) "
               "AND ((source.dimensions IS NULL AND target.dimensions IS NULL) OR source.dimensions = target.dimensions) "
               "AND (1 - " org-roam-embeddings--cosine-function "(source.vector, target.vector)) >= $s2 "
               "ORDER BY score DESC "
               "LIMIT $s3")))
    (org-roam-db-query
     sql
     node-id
     org-roam-embeddings-similarity-min-score
     org-roam-embeddings-max-results)))

;;; Section
(defun org-roam-embeddings--node-abs-pos (node rel-pos)
  "Return absolute position for NODE at REL-POS."
  (+ (org-roam-node-point node) rel-pos))

(cl-defun org-roam-embeddings--insert-similar-section (&key source-node point similarity)
  "Insert section for a similar node SOURCE-NODE with SIMILARITY score.
POINT is the character position in SOURCE-NODE's file."
  (magit-insert-section section (org-roam-node-section)
                        (insert (concat (propertize (format "[%.2f] " similarity)
                                                    'font-lock-face 'org-roam-dim)
                                        (propertize (org-roam-node-title source-node)
                                                    'font-lock-face 'org-roam-title)
                                        (format " (%s)"
                                                (propertize "Top" 'font-lock-face 'org-roam-olp))))
                        (magit-insert-heading)
                        (oset section node source-node)
                        (magit-insert-section section (org-roam-preview-section)
                                              (insert (org-roam-fontify-like-in-org-mode
                                                       (string-trim
                                                        (org-roam-preview-get-contents (org-roam-node-file source-node) point)))
                                                      "\n")
                                              (oset section file (org-roam-node-file source-node))
                                              (oset section point point)
                                              (insert ?\n))))

(defun org-roam-embeddings-similar-section (node)
  "Insert similar embeddings section for NODE."
  (let* ((node-id (org-roam-node-id node))
         (rows (org-roam-embeddings--similar-rows node-id)))
    (message "Rows: %s" rows)
    (when rows
      (magit-insert-section (org-roam-embeddings)
        (magit-insert-heading org-roam-embeddings-section-heading)
        (dolist (row rows)
          (pcase-let ((`(,score ,_tid ,tnode-id ,rel-pos ,_model) row))
            (let ((t-node (org-roam-populate (org-roam-node-create :id tnode-id))))
              (org-roam-embeddings--insert-similar-section
               :source-node t-node
               :point (org-roam-embeddings--node-abs-pos t-node rel-pos)
               :similarity score)))))
      (insert ?\n))))

(defun org-roam-embeddings--insert-section-after-backlinks ()
  "Insert embeddings section after backlinks in `org-roam-mode-sections'."
  (unless (memq #'org-roam-embeddings-similar-section org-roam-mode-sections)
    (let* ((sections org-roam-mode-sections)
           (idx (cl-position #'org-roam-backlinks-section sections)))
      (setq org-roam-mode-sections
            (if idx
                (append (cl-subseq sections 0 (1+ idx))
                        (list #'org-roam-embeddings-similar-section)
                        (cl-subseq sections (1+ idx)))
              (append sections (list #'org-roam-embeddings-similar-section)))))))

;;;###autoload
(defun org-roam-embeddings-enable ()
  "Enable Org-roam embeddings integration."
  (interactive)
  (org-roam-embeddings--ensure-db)
  (org-roam-embeddings--ensure-extension)
  (org-roam-embeddings--insert-section-after-backlinks)
  (advice-add 'org-roam-db-sync :after #'org-roam-embeddings--ensure-db))

;;;###autoload
(defun org-roam-embeddings-disable ()
  "Disable Org-roam embeddings integration."
  (interactive)
  (setq org-roam-mode-sections
        (remove #'org-roam-embeddings-similar-section org-roam-mode-sections))
  (advice-remove 'org-roam-db-sync #'org-roam-embeddings--ensure-db))

;;; Node content extraction
(defun org-roam-embeddings--node-content (node)
  "Extract text content from NODE for embedding.
Returns the node title followed by the body text."
  (let* ((file (org-roam-node-file node))
         (point (org-roam-node-point node))
         (level (org-roam-node-level node))
         (title (org-roam-node-title node)))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char point)
      (let* ((end (if (= level 0)
                      (point-max)
                    (save-excursion
                      (org-mode)
                      (org-end-of-subtree t t)
                      (point))))
             (body (buffer-substring-no-properties point end)))
        (concat title "\n\n" body)))))

(defun org-roam-embeddings--content-hash (content)
  "Compute a hash of CONTENT for change detection."
  (secure-hash 'sha256 content))

;;; Database operations for update
(defun org-roam-embeddings--get-embedding (node-id)
  "Get existing embedding row for NODE-ID, or nil if none."
  (car (org-roam-db-query
        [:select [id content-hash model] :from embeddings
                 :where (= node-id $s1)
                 :limit 1]
        node-id)))

(defun org-roam-embeddings--delete-node-embeddings (node-id)
  "Delete all embeddings for NODE-ID."
  (org-roam-db-query [:delete :from embeddings :where (= node-id $s1)] node-id))

(defun org-roam-embeddings--model-name ()
  "Get the model name from the current provider."
  (when org-roam-embeddings-provider
    (ignore-errors
      (llm-name org-roam-embeddings-provider))))

;;; Update command
(cl-defun org-roam-embeddings-update-node-1 (node &key on-success on-error on-skip)
  "Update or create embedding for NODE.
Calls ON-SUCCESS with (node vector) on success.
Calls ON-ERROR with (node err-type err-msg) on error.
Calls ON-SKIP with (node) if embedding is already up to date.
Returns :skipped if skipped synchronously, :pending if async operation started."
  (let* ((node-id (org-roam-node-id node))
         (content (org-roam-embeddings--node-content node))
         (content-hash (org-roam-embeddings--content-hash content))
         (existing (org-roam-embeddings--get-embedding node-id))
         (model-name (org-roam-embeddings--model-name)))
    (if (and existing
             (equal (nth 1 existing) content-hash)
             (equal (nth 2 existing) model-name))
        (progn
          (when on-skip (funcall on-skip node))
          :skipped)
      (llm-embedding-async
       org-roam-embeddings-provider
       content
       (lambda (vector)
         (let ((normalized (org-roam-embeddings--normalize-vector vector)))
           (org-roam-embeddings--delete-node-embeddings node-id)
           (org-roam-embeddings-insert
            :node-id node-id
            :rel-pos 0
            :vector normalized
            :model model-name
            :dimensions (length normalized)
            :created-at (format-time-string "%Y-%m-%dT%H:%M:%S")
            :content-hash content-hash)
           (when on-success (funcall on-success node normalized))))
       (lambda (err-type err-msg)
         (when on-error (funcall on-error node err-type err-msg))))
      :pending)))

;;;###autoload
(defun org-roam-embeddings-update-node (&optional node)
  "Update or create embedding for NODE.
If NODE is nil, use the node at point.
Ensures the database table exists before operating."
  (interactive)
  (unless org-roam-embeddings-provider
    (if (y-or-n-p "No embedding provider configured. Set up now? ")
        (call-interactively #'org-roam-embeddings-setup-provider)
      (user-error "No embedding provider configured")))
  (unless org-roam-embeddings-provider
    (user-error "Provider setup cancelled"))
  (let ((node (or node (org-roam-node-at-point t))))
    (message "Generating embedding for '%s'..." (org-roam-node-title node))
    (org-roam-embeddings-update-node-1
     node
     :on-success (lambda (node vector)
                   (message "Embedding for '%s' updated (%d dimensions)"
                            (org-roam-node-title node) (length vector)))
     :on-error (lambda (node err-type err-msg)
                 (let ((buf (get-buffer-create "*org-roam-embeddings errors*")))
                   (with-current-buffer buf
                     (goto-char (point-max))
                     (insert (format "[%s] Failed to generate embedding for '%s': %s - %s\n"
                                     (format-time-string "%Y-%m-%d %H:%M:%S")
                                     (org-roam-node-title node)
                                     err-type err-msg)))
                   (display-buffer buf)))
     :on-skip (lambda (node)
                (message "Embedding for '%s' is up to date" (org-roam-node-title node))))))

;;; Batch update
(defvar org-roam-embeddings--update-queue nil
  "Queue of nodes pending embedding update.")

(defvar org-roam-embeddings--update-stats nil
  "Plist tracking update statistics: :total :processed :skipped :failed.")

(defun org-roam-embeddings--update-next ()
  "Process the next node in the update queue."
  (if (null org-roam-embeddings--update-queue)
      (let ((total (plist-get org-roam-embeddings--update-stats :total))
            (processed (plist-get org-roam-embeddings--update-stats :processed))
            (skipped (plist-get org-roam-embeddings--update-stats :skipped))
            (failed (plist-get org-roam-embeddings--update-stats :failed)))
        (message "Embedding update complete: %d processed, %d skipped, %d failed (of %d total)"
                 processed skipped failed total))
    (let* ((node (pop org-roam-embeddings--update-queue))
           (title (org-roam-node-title node))
           (total (plist-get org-roam-embeddings--update-stats :total))
           (remaining (1+ (length org-roam-embeddings--update-queue)))
           (progress (format "[%d/%d]" (- total remaining) total)))
      (condition-case err
          (progn
            (message "%s Generating embedding for '%s'..." progress title)
            (org-roam-embeddings-update-node-1
             node
             :on-success (lambda (_node _vector)
                           (cl-incf (cl-getf org-roam-embeddings--update-stats :processed))
                           (org-roam-embeddings--update-next))
             :on-error (lambda (_node err-type err-msg)
                         (message "%s Failed '%s': %s - %s" progress title err-type err-msg)
                         (cl-incf (cl-getf org-roam-embeddings--update-stats :failed))
                         (org-roam-embeddings--update-next))
             :on-skip (lambda (_node)
                        (cl-incf (cl-getf org-roam-embeddings--update-stats :skipped))
                        (message "%s Skipped '%s' (up to date)" progress title)
                        (org-roam-embeddings--update-next))))
        (error
         (message "%s Error processing '%s': %s" progress title (error-message-string err))
         (cl-incf (cl-getf org-roam-embeddings--update-stats :failed))
         (org-roam-embeddings--update-next))))))

;;;###autoload
(defun org-roam-embeddings-update-all ()
  "Update embeddings for all org-roam nodes.
Processes nodes sequentially to avoid overwhelming the API.
Skips nodes whose embeddings are already up to date."
  (interactive)
  (unless org-roam-embeddings-provider
    (if (y-or-n-p "No embedding provider configured. Set up now? ")
        (call-interactively #'org-roam-embeddings-setup-provider)
      (user-error "No embedding provider configured")))
  (unless org-roam-embeddings-provider
    (user-error "Provider setup cancelled"))
  (org-roam-db-sync)
  (let ((nodes (org-roam-node-list)))
    (if (null nodes)
        (message "No org-roam nodes found")
      (when (y-or-n-p (format "Update embeddings for %d nodes? " (length nodes)))
        (setq org-roam-embeddings--update-queue nodes)
        (setq org-roam-embeddings--update-stats
              (list :total (length nodes) :processed 0 :skipped 0 :failed 0))
        (message "Starting embedding update for %d nodes..." (length nodes))
        (org-roam-embeddings--update-next)))))

(provide 'org-roam-embeddings)
;;; org-roam-embeddings.el ends here
