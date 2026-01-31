;;; org-roam-embeddings-diagnose.el --- Diagnostic tools for Org-roam embeddings -*- coding: utf-8; lexical-binding: t; -*-
;;;
;; Copyright © 2026
;;
;; Author: Org-roam contributors
;; URL: https://github.com/org-roam/org-roam
;; Keywords: org-mode, roam, convenience
;; Package-Requires: ((emacs "26.1") (org-roam "2.3.1"))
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
;; Diagnostic tools for org-roam-embeddings.
;;
;;; Code:
(require 'cl-lib)
(require 'org-roam-embeddings)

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
                      (format "Settings:\n  org-roam-embeddings-max-results: %d\n  org-roam-embeddings-similarity-min-score: %s\n"
                              org-roam-embeddings-max-results
                              org-roam-embeddings-similarity-min-score))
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

(provide 'org-roam-embeddings-diagnose)
;;; org-roam-embeddings-diagnose.el ends here
