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
;;; Code:
(require 'cl-lib)
(require 'org-roam)
(require 'org-roam-db)
(require 'org-roam-node)
(require 'org-roam-mode)
(require 'json)
(require 'llm)

;;; Options
(defcustom org-roam-embeddings-max-results 20
  "Maximum number of similar entries to show per node."
  :group 'org-roam
  :type 'integer)

(defcustom org-roam-embeddings-similarity-min-score 0.2
  "Minimum cosine similarity score to include in results."
  :group 'org-roam
  :type 'number)

(defcustom org-roam-embeddings-section-heading "Similar entries:"
  "Heading for the embeddings section in the Org-roam buffer."
  :group 'org-roam
  :type 'string)

(defcustom org-roam-embeddings-include-same-node nil
  "When non-nil, include embeddings from the same node in similarity results."
  :group 'org-roam
  :type 'boolean)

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
                          :key-prompt "OpenAI API key: "
                          :models ("text-embedding-3-small" "text-embedding-3-large" "text-embedding-ada-002")))
    ("Ollama (local)" . (:require llm-ollama
                                  :constructor make-llm-ollama
                                  :models ("nomic-embed-text" "mxbai-embed-large" "all-minilm" "snowflake-arctic-embed")))
    ("Gemini" . (:require llm-gemini
                          :constructor make-llm-gemini
                          :key-prompt "Google AI API key: "
                          :models ("text-embedding-004" "embedding-001")))
    ("OpenAI Compatible" . (:require llm-openai
                                     :constructor make-llm-openai-compatible
                                     :key-prompt "API key (or leave empty): "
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
         (key-prompt (plist-get config :key-prompt))
         (url-prompt (plist-get config :url-prompt))
         (model (completing-read "Select embedding model: " models nil nil (car models)))
         (args (list :embedding-model model))
         (has-key nil)
         (url-value nil))
    (require require-lib)
    (when key-prompt
      (let ((key (read-passwd key-prompt)))
        (when (and key (not (string-empty-p key)))
          (setq args (plist-put args :key key))
          (setq has-key t))))
    (when url-prompt
      (let ((url (read-string url-prompt)))
        (when (and url (not (string-empty-p url)))
          (setq args (plist-put args :url url))
          (setq url-value url))))
    (setq org-roam-embeddings-provider (apply constructor args))
    (if (member 'embeddings (llm-capabilities org-roam-embeddings-provider))
        (org-roam-embeddings--show-init-code require-lib constructor model has-key url-value)
      (setq org-roam-embeddings-provider nil)
      (user-error "Selected provider/model does not support embeddings"))))

(defun org-roam-embeddings--show-init-code (require-lib constructor model has-key url-value)
  "Display init file code in a buffer.
REQUIRE-LIB is the library to require, CONSTRUCTOR is the provider constructor,
MODEL is the embedding model, HAS-KEY indicates if a key is needed,
URL-VALUE is the API URL if applicable."
  (let ((buf (get-buffer-create "*org-roam-embeddings init*"))
        (key-code (if has-key
                      "\n        :key my-api-key  ; TODO: Replace with your key or use auth-source"
                    ""))
        (url-code (if url-value
                      (format "\n        :url %S" url-value)
                    "")))
    (with-current-buffer buf
      (erase-buffer)
      (emacs-lisp-mode)
      (insert ";; Add this to your init file to persist the embedding provider configuration.\n")
      (insert ";; Provider configured and active for this session.\n\n")
      (insert (format "(require '%s)\n" require-lib))
      (insert (format "(setq org-roam-embeddings-provider\n      (%s\n        :embedding-model %S%s%s))\n"
                      constructor model key-code url-code))
      (when has-key
        (insert "\n;; For better security, consider using auth-source:\n")
        (insert ";; 1. Add to ~/.authinfo.gpg:\n")
        (insert (format ";;    machine %s password YOUR-API-KEY\n"
                        (pcase constructor
                          ('make-llm-openai "api.openai.com")
                          ('make-llm-gemini "generativelanguage.googleapis.com")
                          ('make-llm-openai-compatible "your-api-host")
                          (_ "your-api-host"))))
        (insert ";;\n;; 2. Then use:\n")
        (insert (format ";;    :key (auth-source-pick-first-password :host %S)\n"
                        (pcase constructor
                          ('make-llm-openai "api.openai.com")
                          ('make-llm-gemini "generativelanguage.googleapis.com")
                          ('make-llm-openai-compatible "your-api-host")
                          (_ "your-api-host")))))
      (goto-char (point-min)))
    (display-buffer buf)
    (message "Provider configured. See buffer for init file code.")))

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

(defvar org-roam-embeddings--extension-loaded (make-hash-table :test #'equal)
  "Cache of which Org-roam directories have loaded the vector extension.")

(defun org-roam-embeddings--extension-key ()
  "Return the cache key for the current Org-roam directory."
  (expand-file-name (file-name-as-directory org-roam-directory)))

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
  "Ensure the SQLite vector extension is loaded once per Org-roam directory."
  (let ((key (org-roam-embeddings--extension-key)))
    (unless (gethash key org-roam-embeddings--extension-loaded)
      (when (org-roam-embeddings--load-extension)
        (puthash key t org-roam-embeddings--extension-loaded)))))

;;;###autoload
(defun org-roam-embeddings-diagnose-sqlite-vec ()
  "Diagnose sqlite-vec load support for EmacSQL backends.
Reports support for built-in Emacs SQLite and the external sqlite3 module."
  (interactive)
  (require 'emacsql-sqlite)
  (let ((buf (get-buffer-create "*org-roam-embeddings diagnostics*")))
    (with-current-buffer buf
      (erase-buffer)
      (insert "Org-roam Embeddings SQLite Diagnostics\n")
      (insert "======================================\n\n")
      (insert (format "sqlite-vec library: %s\n" org-roam-embeddings--sqlite-vec-library))
      (insert (format "library exists: %s\n\n"
                      (if (file-exists-p org-roam-embeddings--sqlite-vec-library) "yes" "no"))))
    (org-roam-embeddings--diagnose-backend buf "Built-in Emacs SQLite" nil)
    (org-roam-embeddings--diagnose-backend buf "External sqlite3 module" t)
    (display-buffer buf)))

(defun org-roam-embeddings--diagnose-backend (buf label use-module)
  "Write backend diagnostics to BUF for LABEL.
USE-MODULE controls whether to use the external sqlite3 module."
  (with-current-buffer buf
    (insert (format "%s:\n" label))
    (let ((available (if use-module
                         (and (boundp 'module-file-suffix) module-file-suffix)
                       (and (fboundp 'sqlite-available-p) (sqlite-available-p)))))
      (if (not available)
          (insert "  status: unavailable\n\n")
        ;; Try to open a connection and run diagnostics
        (condition-case err
            (progn
              ;; For module backend, ensure sqlite3 is loaded first
              (when use-module
                (require 'sqlite3 nil t))
              (let ((conn (emacsql-sqlite-open nil nil nil use-module)))
                (unwind-protect
                    (let* ((class-name (if (fboundp 'eieio-object-class-name)
                                           (eieio-object-class-name conn)
                                         (object-class-name conn)))
                           (compile-options (emacsql conn [:pragma compile-options]))
                           (has-omit (cl-some (lambda (opt)
                                                (let* ((val (if (listp opt) (car opt) opt))
                                                       (val-str (cond ((stringp val) val)
                                                                      ((symbolp val) (symbol-name val))
                                                                      (t (format "%s" val)))))
                                                  (string-match-p "OMIT_LOAD_EXTENSION" val-str)))
                                              compile-options))
                           (has-enable-fn (and use-module
                                               (fboundp 'sqlite3-enable-load-extension))))
                      (insert (format "  connection class: %S\n" class-name))
                      (insert (format "  OMIT_LOAD_EXTENSION: %s\n"
                                      (if has-omit "YES (bad)" "no (good)")))
                      (when use-module
                        (insert (format "  sqlite3-enable-load-extension: %s\n"
                                        (if has-enable-fn "available" "missing (patch sqlite3 module)"))))
                      (when (not use-module)
                        (insert (format "  sqlite-load-extension: %s\n"
                                        (if (fboundp 'sqlite-load-extension)
                                            "available" "missing"))))
                      ;; Try to load extension
                      (let ((load-result (org-roam-embeddings--diagnose-load-extension
                                          conn use-module has-enable-fn)))
                        (insert (format "  load_extension test: %s\n\n" load-result))))
                  (when (emacsql-live-p conn)
                    (emacsql-close conn)))))
          (error
           (insert (format "  status: error - %s\n\n" (error-message-string err)))))))))

(defun org-roam-embeddings--diagnose-load-extension (conn use-module has-enable-fn)
  "Attempt to load sqlite-vec using CONN.
USE-MODULE indicates if using external module.
HAS-ENABLE-FN indicates if sqlite3-enable-load-extension is available.
Return a status string."
  (if (not (file-exists-p org-roam-embeddings--sqlite-vec-library))
      "FAILED (library missing)"
    (condition-case err
        (progn
          ;; For built-in backend, use sqlite-load-extension (Emacs 29.1+)
          ;; For module backend, use SQL load_extension after enabling it
          (if (and (not use-module) (fboundp 'sqlite-load-extension))
              (sqlite-load-extension (oref conn handle)
                                     org-roam-embeddings--sqlite-vec-library)
            ;; Module backend: enable load_extension first
            (when (and use-module has-enable-fn (slot-boundp conn 'handle))
              (sqlite3-enable-load-extension (oref conn handle) 1))
            (emacsql conn (format "SELECT load_extension('%s')"
                                  org-roam-embeddings--sqlite-vec-library)))
          (emacsql conn (format "SELECT %s('[1.0,0.0]','[0.0,1.0]')"
                                org-roam-embeddings--cosine-function))
          "SUCCESS")
      (error (format "FAILED (%s)" (error-message-string err))))))

;;;###autoload
(defun org-roam-embeddings-check-load-extension-support ()
  "Check if SQLite supports load_extension and print diagnostics to stdout.
Designed to be run in batch mode:
  emacs --batch -Q -L ~/.emacs.d/elpa/emacsql-* -L ~/.emacs.d/elpa/sqlite3-* \\
        -l org-roam-embeddings.el -f org-roam-embeddings-check-load-extension-support"
  (interactive)
  (require 'emacsql)
  (require 'emacsql-sqlite)
  ;; Load sqlite3 to make sqlite3-enable-load-extension available
  (require 'sqlite3 nil t)
  (let ((conn nil)
        (use-module (and (boundp 'module-file-suffix) module-file-suffix)))
    (condition-case err
        (progn
          (setq conn (emacsql-sqlite-open nil nil nil use-module))
          (let* ((compile-options (emacsql conn [:pragma compile-options]))
                 (has-omit-load-ext (cl-some
                                     (lambda (opt)
                                       (let* ((val (if (listp opt) (car opt) opt))
                                              (val-str (cond ((stringp val) val)
                                                             ((symbolp val) (symbol-name val))
                                                             (t (format "%s" val)))))
                                         (string-match-p "OMIT_LOAD_EXTENSION" val-str)))
                                     compile-options))
                 (has-load-ext (not has-omit-load-ext))
                 (has-enable-fn (fboundp 'sqlite3-enable-load-extension))
                 (class-name (if (fboundp 'eieio-object-class-name)
                                 (eieio-object-class-name conn)
                               (object-class-name conn))))
            (princ "SQLite load_extension support check\n")
            (princ "===================================\n\n")
            (princ (format "Connection class: %S\n" class-name))
            (princ (format "Module support: %s\n" (if use-module "yes" "no")))
            (princ (format "module-file-suffix: %s\n\n" (or module-file-suffix "nil")))
            (princ (format "load_extension: %s\n"
                           (if has-load-ext "SUPPORTED" "DISABLED (OMIT_LOAD_EXTENSION)")))
            (princ (format "OMIT_LOAD_EXTENSION: %s\n"
                           (if has-omit-load-ext "YES (bad)" "NO (good)")))
            (princ (format "sqlite3-enable-load-extension: %s\n\n"
                           (if has-enable-fn "available" "missing")))
            (princ "Compile options:\n")
            (dolist (opt compile-options)
              (princ (format "  %s\n" (if (listp opt) (car opt) opt))))
            (princ (format "\nsqlite-vec library: %s\n"
                           org-roam-embeddings--sqlite-vec-library))
            (princ (format "sqlite-vec exists: %s\n"
                           (if (file-exists-p org-roam-embeddings--sqlite-vec-library)
                               "yes" "no")))
            (when (and has-load-ext
                       (file-exists-p org-roam-embeddings--sqlite-vec-library))
              (princ "\nAttempting to load sqlite-vec...\n")
              ;; Enable load_extension if function is available
              (when (and has-enable-fn use-module (slot-boundp conn 'handle))
                (sqlite3-enable-load-extension (oref conn handle) 1)
                (princ "  sqlite3-enable-load-extension called\n"))
              (condition-case load-err
                  (progn
                    (emacsql conn (format "SELECT load_extension('%s')"
                                          org-roam-embeddings--sqlite-vec-library))
                    (princ "  load_extension: SUCCESS\n")
                    ;; Test the cosine function
                    (let ((result (emacsql conn (format "SELECT %s('[1.0,0.0]','[0.0,1.0]')"
                                                        org-roam-embeddings--cosine-function))))
                      (princ (format "  %s test: %S\n"
                                     org-roam-embeddings--cosine-function result))))
                (error
                 (princ (format "  load_extension: FAILED (%s)\n"
                                (error-message-string load-err))))))))
      (error
       (princ (format "Error: %s\n" (error-message-string err)))))
    (when (and conn (emacsql-live-p conn))
      (emacsql-close conn))))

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
  "Encode VECTOR as a string for database storage.
VECTOR can be a list/vector of numbers or an already-encoded JSON string."
  (if (stringp vector)
      vector  ; Already a JSON string
    (json-encode vector)))

;;; Inserts
(cl-defun org-roam-embeddings-insert (&key node-id rel-pos vector model dimensions created-at content-hash)
  "Insert an embedding row into the database."
  (org-roam-embeddings--ensure-db)
  (let* ((vec (org-roam-embeddings--encode-vector vector))
         (dimensions (or dimensions (length vector))))
    (org-roam-db-query
     [:insert :into embeddings
              :values [$s1 $s2 $s3 $s4 $s5 $s6 $s7 $s8]]
     nil node-id rel-pos model dimensions vec created-at content-hash)))

;;;###autoload
(defun org-roam-embeddings-fix-vectors ()
  "Fix double-encoded vectors in the database.
Earlier versions incorrectly stored vectors as '\"[...]\"' instead of '[...]'.
This function strips the extra quotes."
  (interactive)
  (org-roam-embeddings--ensure-db)
  (let ((broken (org-roam-db-query
                 "SELECT id FROM embeddings WHERE vector LIKE '\"%'")))
    (if (null broken)
        (message "No broken vectors found.")
      (when (y-or-n-p (format "Found %d vectors with extra quotes. Fix them? "
                              (length broken)))
        (org-roam-db-query
         "UPDATE embeddings SET vector = TRIM(vector, '\"') WHERE vector LIKE '\"%'")
        (message "Fixed %d vectors." (length broken))))))

;;; Queries
(defun org-roam-embeddings--similar-rows (node-id)
  "Compute similar embeddings for NODE-ID."
  (org-roam-embeddings--ensure-db)
  (org-roam-embeddings--ensure-extension)
  (when (gethash (org-roam-embeddings--extension-key)
                 org-roam-embeddings--extension-loaded)
    (let* ((same-node-clause (if org-roam-embeddings-include-same-node
                                 ""
                               "AND e2.node_id != e1.node_id"))
           (sql (concat
                 "SELECT " org-roam-embeddings--cosine-function " (e1.vector, e2.vector) AS score, "
                 "e2.id, e2.node_id, e2.rel_pos, e2.model "
                 "FROM embeddings e1 "
                 "JOIN embeddings e2 "
                 "WHERE e1.node_id = $s1 "
                 "AND e2.id != e1.id "
                 same-node-clause " "
                 "AND ((e1.model IS NULL AND e2.model IS NULL) OR e1.model = e2.model) "
                 "AND ((e1.dimensions IS NULL AND e2.dimensions IS NULL) OR e1.dimensions = e2.dimensions) "
                 "AND " org-roam-embeddings--cosine-function " (e1.vector, e2.vector) >= $s2 "
                 "ORDER BY score DESC "
                 "LIMIT $s3")))
      (org-roam-db-query
       sql
       node-id
       org-roam-embeddings-similarity-min-score
       org-roam-embeddings-max-results))))

;;; Section
(defun org-roam-embeddings--node-abs-pos (node rel-pos)
  "Return absolute position for NODE at REL-POS."
  (+ (org-roam-node-point node) rel-pos))

(defun org-roam-embeddings-similar-section (node)
  "Insert similar embeddings section for NODE."
  (let* ((node-id (org-roam-node-id node))
         (rows (org-roam-embeddings--similar-rows node-id)))
    (when rows
      (magit-insert-section (org-roam-embeddings)
        (magit-insert-heading org-roam-embeddings-section-heading)
        (dolist (row rows)
          (pcase-let ((`(,score ,_tid ,tnode-id ,rel-pos ,_model) row))
            (let ((t-node (org-roam-populate (org-roam-node-create :id tnode-id))))
              (org-roam-node-insert-section
               :source-node t-node
               :point (org-roam-embeddings--node-abs-pos t-node rel-pos)
               :properties (list :similarity score)))))
        (insert ?\n)))))

(defun org-roam-embeddings--insert-section-after-backlinks ()
  "Insert embeddings section after backlinks in `org-roam-mode-sections'."
  (let* ((sections org-roam-mode-sections)
         (idx (cl-position #'org-roam-backlinks-section sections)))
    (setq org-roam-mode-sections
          (if idx
              (append (cl-subseq sections 0 (1+ idx))
                      (list #'org-roam-embeddings-similar-section)
                      (cl-subseq sections (1+ idx)))
            (append sections (list #'org-roam-embeddings-similar-section))))))

;;;###autoload
(defun org-roam-embeddings-diagnose-similar (&optional node)
  "Display similar nodes for NODE in a diagnostic buffer.
If NODE is nil, use the node at point.
Shows all similar nodes regardless of `org-roam-embeddings-similarity-min-score'."
  (interactive)
  ;; Ensure extension is loaded first
  (org-roam-embeddings--ensure-extension)
  (let* ((node (or node (org-roam-node-at-point t)))
         (node-id (org-roam-node-id node))
         (node-title (org-roam-node-title node))
         (buf (get-buffer-create "*org-roam-embeddings similar*"))
         ;; Override settings for diagnostic - show all matches
         (org-roam-embeddings-similarity-min-score 0)
         (org-roam-embeddings-max-results 100)
         (extension-key (org-roam-embeddings--extension-key))
         (extension-loaded (gethash extension-key org-roam-embeddings--extension-loaded)))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Similar Nodes for: %s\n" node-title))
        (insert (format "Node ID: %s\n" node-id))
        (insert (make-string 60 ?=) "\n\n")
        ;; Show extension status
        (insert (format "sqlite-vec extension loaded: %s\n" (if extension-loaded "yes" "NO")))
        ;; Show total embeddings count
        (let ((total-embeddings (caar (org-roam-db-query
                                       [:select (funcall count *) :from embeddings]))))
          (insert (format "Total embeddings in database: %d\n" (or total-embeddings 0))))
        ;; Show model/dimensions breakdown
        (let ((breakdown (org-roam-db-query
                          "SELECT model, dimensions, COUNT(*) as count FROM embeddings GROUP BY model, dimensions ORDER BY count DESC")))
          (insert "\nEmbeddings by model/dimensions:\n")
          (if (not breakdown)
              (insert "  (none)\n")
            (dolist (row breakdown)
              (pcase-let ((`(,model ,dims ,count) row))
                (insert (format "  %s (%s dims): %d\n"
                                (or model "NULL") (or dims "NULL") count)))))
          (insert "\n"))
        ;; Check if node has an embedding
        (let ((embedding (org-roam-embeddings--get-embedding node-id)))
          (if (not embedding)
              (insert "No embedding found for this node.\n"
                      "Run M-x org-roam-embeddings-update-node to generate one.\n")
            (let* ((emb-id (nth 0 embedding))
                   (emb-model (nth 2 embedding))
                   ;; Get dimensions of this embedding
                   (emb-details (car (org-roam-db-query
                                      [:select [dimensions model] :from embeddings
                                               :where (= id $s1)]
                                      emb-id)))
                   (emb-dims (nth 0 emb-details))
                   ;; Count embeddings with same model/dimensions using parameterized query
                   (compatible-count (caar (org-roam-db-query
                                            [:select (funcall count *) :from embeddings
                                                     :where (and (= dimensions $s1)
                                                                 (= model $s2))]
                                            emb-dims emb-model))))
              (insert (format "Embedding: id=%s, model=%s, dimensions=%s\n"
                              emb-id (or emb-model "unknown") (or emb-dims "unknown")))
              (insert (format "Compatible embeddings (same model/dims): %d\n\n"
                              (or compatible-count 0)))
              ;; Check vector format
              (insert "Vector format check:\n")
              (let* ((vec-sample (caar (org-roam-db-query
                                        [:select vector :from embeddings :where (= id $s1)]
                                        emb-id)))
                     (vec-preview (if vec-sample
                                      (substring vec-sample 0 (min 100 (length vec-sample)))
                                    "NULL")))
                (insert (format "  Vector preview: %s...\n" vec-preview))
                (insert (format "  Vector length: %d chars\n\n" (length (or vec-sample "")))))
              ;; Simple join test (without cosine)
              (insert "Simple JOIN test:\n")
              (condition-case err
                  (let* ((join-sql (format "SELECT e1.id, e2.id FROM embeddings e1 JOIN embeddings e2 ON e1.id != e2.id WHERE e1.id = %d LIMIT 3" emb-id))
                         (join-result (org-roam-db-query join-sql)))
                    (insert (format "  Result: %S\n\n" join-result)))
                (error
                 (insert (format "  ERROR: %s\n\n" (error-message-string err)))))
              ;; Direct cosine test with literal vectors
              (insert "Cosine function test:\n")
              (condition-case err
                  (let* ((cosine-test (org-roam-db-query
                                       (format "SELECT %s('[1.0,0.0]','[0.0,1.0]')"
                                               org-roam-embeddings--cosine-function))))
                    (insert (format "  Literal test: %S\n" cosine-test)))
                (error
                 (insert (format "  Literal ERROR: %s\n" (error-message-string err)))))
              ;; Direct SQL test with actual vectors
              (insert "\nDirect SQL test with vectors:\n")
              (condition-case err
                  (let* ((test-sql (format "SELECT %s(e1.vector, e2.vector) AS score, e2.node_id FROM embeddings e1 JOIN embeddings e2 ON e1.id != e2.id WHERE e1.id = %d LIMIT 3"
                                           org-roam-embeddings--cosine-function emb-id))
                         (test-result (org-roam-db-query test-sql)))
                    (insert (format "  Query: %s\n" test-sql))
                    (insert (format "  Result: %S\n\n" test-result)))
                (error
                 (insert (format "  ERROR: %s\n\n" (error-message-string err))))))
            ;; Query similar nodes
            (let ((rows (org-roam-embeddings--similar-rows node-id)))
              (if (not rows)
                  (insert "No similar nodes found.\n\n"
                      (format "Settings:\n  org-roam-embeddings-max-results: %d\n  org-roam-embeddings-similarity-min-score: %s\n  org-roam-embeddings-include-same-node: %s\n"
                              org-roam-embeddings-max-results
                              org-roam-embeddings-similarity-min-score
                              org-roam-embeddings-include-same-node))
                (insert (format "Found %d similar nodes:\n\n" (length rows)))
                (let ((rank 1))
                  (dolist (row rows)
                    (pcase-let ((`(,score ,emb-id ,tnode-id ,rel-pos ,model) row))
                      (let* ((t-node (org-roam-populate (org-roam-node-create :id tnode-id)))
                             (t-title (org-roam-node-title t-node))
                             (t-file (org-roam-node-file t-node)))
                        (insert (format "%2d. [%.4f] %s\n" rank score t-title))
                        (insert (format "    ID: %s\n" tnode-id))
                        (insert (format "    File: %s\n" (abbreviate-file-name t-file)))
                        (insert (format "    Embedding: id=%s, rel-pos=%s, model=%s\n\n"
                                        emb-id rel-pos (or model "unknown")))
                        (cl-incf rank)))))))))
        (goto-char (point-min))
        (special-mode)))
    (display-buffer buf)))

;;;###autoload
(defun org-roam-embeddings-enable ()
  "Enable Org-roam embeddings integration."
  (interactive)
  (org-roam-embeddings--ensure-extension)
  (if (gethash (org-roam-embeddings--extension-key)
               org-roam-embeddings--extension-loaded)
      (progn
        (org-roam-embeddings--ensure-db)
        (org-roam-embeddings--insert-section-after-backlinks)
        (advice-add 'org-roam-db-sync :after #'org-roam-embeddings--ensure-db))
    (message "org-roam-embeddings: sqlite-vec not available; not enabling")))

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
  (org-roam-embeddings--ensure-db)
  (car (org-roam-db-query
        [:select [id content-hash model] :from embeddings
                 :where (= node-id $s1)
                 :limit 1]
        node-id)))

(defun org-roam-embeddings--delete-node-embeddings (node-id)
  "Delete all embeddings for NODE-ID."
  (org-roam-embeddings--ensure-db)
  (org-roam-db-query [:delete :from embeddings :where (= node-id $s1)] node-id))

(defun org-roam-embeddings--model-name ()
  "Get the model name from the current provider."
  (when org-roam-embeddings-provider
    (ignore-errors
      (llm-name org-roam-embeddings-provider))))

;;; Update command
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
  (let* ((node (or node (org-roam-node-at-point t)))
         (node-id (org-roam-node-id node))
         (content (org-roam-embeddings--node-content node))
         (content-hash (org-roam-embeddings--content-hash content))
         (existing (org-roam-embeddings--get-embedding node-id))
         (model-name (org-roam-embeddings--model-name)))
    (if (and existing
             (equal (nth 1 existing) content-hash)
             (equal (nth 2 existing) model-name))
        (message "Embedding for '%s' is up to date" (org-roam-node-title node))
      (message "Generating embedding for '%s'..." (org-roam-node-title node))
      (llm-embedding-async
       org-roam-embeddings-provider
       content
       (lambda (vector)
         (org-roam-embeddings--delete-node-embeddings node-id)
         (org-roam-embeddings-insert
          :node-id node-id
          :rel-pos 0
          :vector vector
          :model model-name
          :dimensions (length vector)
          :created-at (format-time-string "%Y-%m-%dT%H:%M:%S")
          :content-hash content-hash)
         (message "Embedding for '%s' updated (%d dimensions)"
                  (org-roam-node-title node) (length vector)))
       (lambda (err-type err-msg)
         (let ((buf (get-buffer-create "*org-roam-embeddings errors*")))
           (with-current-buffer buf
             (goto-char (point-max))
             (insert (format "[%s] Failed to generate embedding for '%s': %s - %s\n"
                             (format-time-string "%Y-%m-%d %H:%M:%S")
                             (org-roam-node-title node)
                             err-type err-msg)))
           (display-buffer buf)))))))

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
           (node-id (org-roam-node-id node))
           (title (org-roam-node-title node))
           (total (plist-get org-roam-embeddings--update-stats :total))
           (remaining (1+ (length org-roam-embeddings--update-queue))))
      (condition-case err
          (let* ((content (org-roam-embeddings--node-content node))
                 (content-hash (org-roam-embeddings--content-hash content))
                 (existing (org-roam-embeddings--get-embedding node-id))
                 (model-name (org-roam-embeddings--model-name)))
            (if (and existing
                     (equal (nth 1 existing) content-hash)
                     (equal (nth 2 existing) model-name))
                (progn
                  (cl-incf (cl-getf org-roam-embeddings--update-stats :skipped))
                  (message "[%d/%d] Skipped '%s' (up to date)" (- total remaining) total title)
                  (org-roam-embeddings--update-next))
              (message "[%d/%d] Generating embedding for '%s'..." (- total remaining) total title)
              (llm-embedding-async
               org-roam-embeddings-provider
               content
               (lambda (vector)
                 (org-roam-embeddings--delete-node-embeddings node-id)
                 (org-roam-embeddings-insert
                  :node-id node-id
                  :rel-pos 0
                  :vector vector
                  :model model-name
                  :dimensions (length vector)
                  :created-at (format-time-string "%Y-%m-%dT%H:%M:%S")
                  :content-hash content-hash)
                 (cl-incf (cl-getf org-roam-embeddings--update-stats :processed))
                 (org-roam-embeddings--update-next))
               (lambda (err-type err-msg)
                 (message "[%d/%d] Failed '%s': %s - %s" (- total remaining) total title err-type err-msg)
                 (cl-incf (cl-getf org-roam-embeddings--update-stats :failed))
                 (org-roam-embeddings--update-next)))))
        (error
         (message "[%d/%d] Error processing '%s': %s" (- total remaining) total title (error-message-string err))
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
  (org-roam-embeddings--ensure-db)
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
