;;; org-roam-embeddings-check.el --- Check SQLite load_extension support -*- lexical-binding: t; -*-
;;
;; Standalone script to check if SQLite supports load_extension.
;;
;; Usage:
;;   emacs --batch -Q \
;;     -L ~/.emacs.d/elpa/emacsql-* \
;;     -L ~/.emacs.d/elpa/sqlite3-* \
;;     -l org-roam-embeddings-check.el
;;
;;; Code:

(require 'emacsql)
(require 'emacsql-sqlite)

;; Advice to enable load_extension on emacsql module connections
(declare-function sqlite3-enable-load-extension "ext:module:sqlite3-api")
(declare-function sqlite-load-extension "sqlite.c")

(defun org-roam-embeddings-check--enable-load-extension-advice (orig-fun &rest args)
  "Around advice to enable load_extension after emacsql-sqlite-module opens a connection."
  (let ((conn (apply orig-fun args)))
    ;; Only apply to module connections (not built-in)
    (when (and conn
               (fboundp 'sqlite3-enable-load-extension)
               (eq (type-of conn) 'emacsql-sqlite-module-connection)
               (slot-boundp conn 'handle)
               (oref conn handle))
      (sqlite3-enable-load-extension (oref conn handle) 1))
    conn))

(defconst org-roam-embeddings-check--sqlite-vec-library
  (expand-file-name "sqlite-vec/vec0.dylib" user-emacs-directory)
  "Expected location of sqlite-vec library.")

(defconst org-roam-embeddings-check--cosine-function "vec_distance_cosine"
  "Name of the cosine distance function in sqlite-vec.")

(defun org-roam-embeddings-check--test-backend (label use-module)
  "Test a single backend identified by LABEL.
USE-MODULE controls whether to use external sqlite3 module."
  (princ (format "\n%s:\n" label))
  (princ (make-string (+ 1 (length label)) ?-))
  (princ "\n")
  (let ((available (if use-module
                       (and (boundp 'module-file-suffix) module-file-suffix)
                     (and (fboundp 'sqlite-available-p) (sqlite-available-p)))))
    (if (not available)
        (princ "  status: unavailable\n")
      (condition-case err
          (let ((conn (emacsql-sqlite-open nil nil nil use-module)))
            (unwind-protect
                (let* ((compile-options (emacsql conn [:pragma compile-options]))
                       (has-omit (cl-some (lambda (opt)
                                            (let* ((val (if (listp opt) (car opt) opt))
                                                   (val-str (cond ((stringp val) val)
                                                                  ((symbolp val) (symbol-name val))
                                                                  (t (format "%s" val)))))
                                              (string-match-p "OMIT_LOAD_EXTENSION" val-str)))
                                          compile-options))
                       (class-name (if (fboundp 'eieio-object-class-name)
                                       (eieio-object-class-name conn)
                                     (object-class-name conn))))
                  (princ (format "  connection class: %S\n" class-name))
                  (princ (format "  OMIT_LOAD_EXTENSION: %s\n"
                                 (if has-omit "YES (bad)" "no (good)")))
                  (when use-module
                    (princ (format "  sqlite3-enable-load-extension: %s\n"
                                   (if (fboundp 'sqlite3-enable-load-extension)
                                       "available" "missing"))))
                  (when (not use-module)
                    (princ (format "  sqlite-load-extension: %s\n"
                                   (if (fboundp 'sqlite-load-extension)
                                       "available" "missing"))))
                  ;; Test load_extension
                  (if has-omit
                      (princ "  load_extension test: SKIPPED (OMIT_LOAD_EXTENSION)\n")
                    (if (not (file-exists-p org-roam-embeddings-check--sqlite-vec-library))
                        (princ "  load_extension test: SKIPPED (library missing)\n")
                      (condition-case load-err
                          (progn
                            ;; For built-in backend, use sqlite-load-extension
                            ;; For module backend, use SQL load_extension (requires sqlite3-enable-load-extension)
                            (if (and (not use-module) (fboundp 'sqlite-load-extension))
                                (sqlite-load-extension (oref conn handle)
                                                       org-roam-embeddings-check--sqlite-vec-library)
                              (emacsql conn (format "SELECT load_extension('%s')"
                                                    org-roam-embeddings-check--sqlite-vec-library)))
                            (let ((result (emacsql conn (format "SELECT %s('[1.0,0.0]','[0.0,1.0]')"
                                                                org-roam-embeddings-check--cosine-function))))
                              (princ (format "  load_extension test: SUCCESS\n"))
                              (princ (format "  %s result: %S\n"
                                             org-roam-embeddings-check--cosine-function result))))
                        (error
                         (princ (format "  load_extension test: FAILED (%s)\n"
                                        (error-message-string load-err))))))))
              (when (emacsql-live-p conn)
                (emacsql-close conn))))
        (error
         (princ (format "  status: error - %s\n" (error-message-string err))))))))

(defun org-roam-embeddings-check--run ()
  "Check SQLite load_extension support and print results to stdout."
  ;; Load sqlite3 first to make sqlite3-enable-load-extension available
  (require 'sqlite3 nil t)
  ;; Add advice to enable load_extension on module connections
  (when (fboundp 'sqlite3-enable-load-extension)
    (advice-add 'emacsql-sqlite-open :around
                #'org-roam-embeddings-check--enable-load-extension-advice))

  (princ "SQLite load_extension support check\n")
  (princ "===================================\n")
  (princ (format "\nsqlite-vec library: %s\n" org-roam-embeddings-check--sqlite-vec-library))
  (princ (format "library exists: %s\n"
                 (if (file-exists-p org-roam-embeddings-check--sqlite-vec-library) "yes" "no")))

  ;; Test built-in SQLite
  (org-roam-embeddings-check--test-backend "Built-in Emacs SQLite" nil)

  ;; Test external sqlite3 module
  (org-roam-embeddings-check--test-backend "External sqlite3 module" t))

;; Run when loaded in batch mode
(when noninteractive
  (org-roam-embeddings-check--run))

(provide 'org-roam-embeddings-check)
;;; org-roam-embeddings-check.el ends here
