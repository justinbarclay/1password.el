;;; 1password-lib.el --- 1password functions for interacting with the item subcommand -*- lexical-binding: t; -*-

;;; Commentary:

;;; Code:

(require 'aio)
(require 'cl-lib)
(require 'json)

;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helper methods
;;;;;;;;;;;;;;;;;;;;;;;;;
(cl-defun 1password--execute-in-buffer (args &optional
                                             (buffer-reader-fn #'json-parse-buffer)
                                             buffer-name
                                             error-reader-fn)
  "Run the 1password executable with `ARGS' in a buffer.

`ARGS' is a list of string arguments passed to the 1Password CLI.

`BUFFER-READER-FN' is called at `point-min' on exit 0 to parse the
output of the 1Password CLI.  By default, this is `json-parse-buffer'.

`BUFFER-NAME', when non-nil, names the buffer to receive output
\(otherwise a temporary buffer is used and discarded).

`ERROR-READER-FN', when non-nil, is called with the exit status at
`point-min' if the CLI exits non-zero; otherwise an error is signaled."
  (let* ((qualified-executable (executable-find 1password-executable))
         (run-fn (lambda ()
                   (let ((exit-code (apply #'call-process
                                           qualified-executable
                                           nil t nil
                                           (cons "--no-color" args))))
                     (when buffer-name
                       (special-mode))
                     (goto-char (point-min))
                     (cond
                      ((eql exit-code 0) (funcall buffer-reader-fn))
                      (error-reader-fn (funcall error-reader-fn exit-code))
                      (t (error "1Password CLI failed (exit status %s)" exit-code)))))))
    (unless qualified-executable
      (error "Unable to find 1Password CLI '%s'" 1password-executable))
    (if buffer-name
        (with-current-buffer (get-buffer-create buffer-name)
          (read-only-mode -1)
          (erase-buffer)
          (funcall run-fn))
      (with-temp-buffer
        (funcall run-fn)))))

(cl-defun 1password--execute-async (args
                                    &optional
                                    (process-parse-fn #'json-parse-string)
                                    (buffer-name "*1password*"))
  "Run the 1password executable with `ARGS' and return a promise.

The promise will resolve with non nil if the process exits successfully
and nil otherwise.

`BUFFER-READER-FN' is a function that will be used to process the
output of the call to the 1Password CLI.  By default, this is
`json-parse-buffer'.

`BUFFER-NAME' is the name of the buffer that will house the
1Password process and that 1Password will dump its output to"
  (let* ((qualifed-executable (executable-find 1password-executable))
         (promise (aio-promise))
         (op-response nil)
         (filter-fn (lambda (_process string)
                      (setq op-response (concat op-response string))))
         (sentinel-fn (lambda (process event)
                        (let ((status (process-status process)))
                          (when (memq status '(exit signal)) ;; Check if process terminated normally or via signal
                            (aio-resolve
                             promise
                             (lambda ()
                               (if (and (eq status 'exit)
                                        (zerop (process-exit-status process)))
                                   (funcall process-parse-fn (or op-response ""))
                                 (error "1Password process failed: %s" event)))))))))
    (unless qualifed-executable
      (error (format "Unable to find 1Password CLI '%s'" qualifed-executable)))
    (make-process :name "1password"
                  :command (append (list qualifed-executable "--no-color") args)
                  :filter filter-fn
                  :sentinel sentinel-fn)
    promise))

;; Local Variables:
;; End:
(provide '1password-lib)
;;; 1password-lib.el ends here
