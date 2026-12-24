;;; dap-config.el --- DAP mode configuration -*- lexical-binding: t; -*-

;; This file contains all dap-mode (Debug Adapter Protocol) configurations
;; and debug templates for various languages.

;;; Code:

(use-package! dap-mode
  :after lsp-mode
  :config
  ;; Don't use dap-auto-configure-mode - we'll configure manually
  (setq dap-auto-configure-features '(sessions locals breakpoints expressions tooltip))
  
  ;; Enable mouse hover support
  (dap-tooltip-mode 1)
  (dap-ui-mode 1)
  (dap-ui-controls-mode 1))

;;; Python DAP configuration
(after! (:and dap-mode python)
  (require 'dap-python)
  (setq dap-python-debugger 'debugpy)
  
  ;; Register Python debug templates
  (dap-register-debug-template "Python :: Run Configuration"
                               (list :type "python"
                                     :args ""
                                     :cwd nil
                                     :program nil
                                     :request "launch"
                                     :name "Python :: Run Configuration"))
  
  (dap-register-debug-template "Python :: Run pytest"
                               (list :type "python"
                                     :args ""
                                     :cwd nil
                                     :module "pytest"
                                     :request "launch"
                                     :name "Python :: Run pytest"))

  (defun my/dap-python-test-at-point ()
    "Run unittest for the test under the cursor."
    (interactive)
    (let ((test-method (python-info-current-defun))
          (file-name (buffer-file-name)))
      (cond
       ((not file-name)
        (message "Buffer is not visiting a file!"))
       ((not test-method)
        (message "No test method found at point!"))
       (t
        (let ((test-path (replace-regexp-in-string "\\." "::" test-method)))
          (dap-debug
           (list :type "python"
                 :args (format "--color=yes %s::%s" file-name test-path)
                 :cwd nil
                 :module "pytest"
                 :request "launch"
                 :debugger 'debugpy
                 :name (format "Python :: Test %s" test-method)))))))))

;;; Node.js DAP configuration
(after! (:and dap-mode js2-mode)
  (require 'dap-node)
  (dap-node-setup)
  
  ;; Register Node debug templates
  (dap-register-debug-template "Node :: Run"
                               (list :type "node"
                                     :request "launch"
                                     :program nil
                                     :name "Node :: Run"))
  
  (dap-register-debug-template "Node :: Attach to Remote"
                               (list :type "node"
                                     :request "attach"
                                     :address "localhost"
                                     :port 9229
                                     :name "Node :: Attach to Remote")))

;;; Chrome/JavaScript DAP configuration
(after! (:and dap-mode rjsx-mode)
  (require 'dap-chrome)
  
  (dap-register-debug-template "Chrome :: Launch"
                               (list :type "chrome"
                                     :request "launch"
                                     :url "http://localhost:3000"
                                     :webRoot "${workspaceFolder}"
                                     :name "Chrome :: Launch")))

;;; Ruby DAP configuration
(after! (:and dap-mode ruby-mode)
  (require 'dap-ruby)
  
  (dap-register-debug-template "Ruby :: Run Configuration"
                               (list :type "Ruby"
                                     :request "launch"
                                     :program nil
                                     :name "Ruby :: Run Configuration")))

;;; DAP keybindings
(map! :map dap-mode-map
      :leader
      :prefix ("d" . "dap")
      ;; basics
      :desc "dap next"          "n" #'dap-next
      :desc "dap step in"       "i" #'dap-step-in
      :desc "dap step out"      "o" #'dap-step-out
      :desc "dap continue"      "c" #'dap-continue
      :desc "dap hydra"         "h" #'dap-hydra
      :desc "dap debug restart" "r" #'dap-debug-restart
      :desc "dap debug"         "d" #'dap-debug
      :desc "dap repl"          "p" #'dap-ui-repl
      :desc "dap debug last"    "l" #'dap-debug-last
      :desc "dap debug recent"  "R" #'dap-debug-recent
      :desc "dap disconnect"    "q" #'dap-disconnect
      :desc "dap debug test"    "s" #'my/dap-python-test-at-point

      ;; eval
      :prefix ("de" . "Eval")
      :desc "eval"                "e" #'dap-eval
      :desc "eval region"         "r" #'dap-eval-region
      :desc "eval thing at point" "s" #'dap-eval-thing-at-point
      :desc "add expression"      "a" #'dap-ui-expressions-add
      :desc "remove expression"   "d" #'dap-ui-expressions-remove

      :prefix ("db" . "Breakpoint")
      :desc "dap breakpoint toggle"      "b" #'dap-breakpoint-toggle
      :desc "dap breakpoint condition"   "c" #'dap-breakpoint-condition
      :desc "dap breakpoint hit count"   "h" #'dap-breakpoint-hit-condition
      :desc "dap breakpoint log message" "l" #'dap-breakpoint-log-message)

(provide 'dap-config)
;;; dap-config.el ends here
