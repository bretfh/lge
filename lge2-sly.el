;;; lge2-sly.el --- SLY against both of the engine's images  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The engine runs two lisps at once: SBCL holding the world, and JSCL in the
;; browser drawing it.  This routes a C-c C-c to whichever one the file belongs
;; to, so a client function is redefined in the page you are looking at.
;;
;; Load it once, then:
;;
;;   M-x lge2-sly-start            SBCL, inside the guix profile
;;   (lge2/serve/relay:start)      from that REPL
;;   M-x lge2-sly-connect-browser  the second connection, to the running page
;;
;; SLY will offer to load contribs into the browser image and fail.  Say no.
;; The browser side answers connection-info, create-mrepl, interactive-eval,
;; interactive-eval-region, eval-and-grab-output, set-package and ping, and
;; nothing else: no completion, no arglist, no M-., no C-c C-k, no inspector,
;; and no debugger with restarts.  Everything else returns nil and fails quietly
;; rather than dropping the connection.

;;; Code:

(require 'sly)
(require 'cl-lib)

(defvar lge2-sly-relay-host "127.0.0.1"
  "Host the engine's Slynk relay listens on.")

(defvar lge2-sly-relay-port 4010
  "TCP port of the relay.  Matches *PORT* in src/serve/relay.lisp.")

(defvar lge2-sly-browser-connection nil
  "The SLY connection to the JSCL image, or nil.")

(define-obsolete-variable-alias
  'lge2-sly-client-path 'lge2-sly-client-paths "lge2 P6")

(defvar lge2-sly-client-paths (list "/lisp-game-engine-v2/src/client/")
  "Files under any of these paths are the browser's; everything else is the
server's.

A list and not one string, because a game has client files of its own and this
routing is what decides which image `C-c C-c' reaches.  With a single literal, a
game living anywhere else had its client code sent to SBCL, where JSCL forms do
not compile and the error names neither the file nor the reason.  Add your
game's path:

  (add-to-list \='lge2-sly-client-paths \"/mygame/client/\")")

(defun lge2-sly-connect-browser ()
  "Connect SLY to the JSCL image in the browser, through the relay."
  (interactive)
  (setq lge2-sly-browser-connection
        (sly-connect lge2-sly-relay-host lge2-sly-relay-port))
  (message "lge2: SLY connected to the browser on %s:%d"
           lge2-sly-relay-host lge2-sly-relay-port))

(defun lge2-sly--client-buffer-p ()
  "Whether this buffer's file is compiled into the browser."
  (when buffer-file-name
    (cl-some (lambda (path) (string-match-p path buffer-file-name))
             lge2-sly-client-paths)))

(defun lge2-sly--browser-live-p ()
  (and (lge2-sly--client-buffer-p)
       lge2-sly-browser-connection
       (sly-connected-p)))

(defun lge2-sly-eval-defun-dwim ()
  "Eval the defun at point in whichever image the file belongs to."
  (interactive)
  (if (lge2-sly--browser-live-p)
      (let ((sly-default-connection lge2-sly-browser-connection))
        (sly-eval-defun))
    (sly-eval-defun)))

(defun lge2-sly-eval-last-expression-dwim ()
  "Eval the expression before point in whichever image the file belongs to."
  (interactive)
  (if (lge2-sly--browser-live-p)
      (let ((sly-default-connection lge2-sly-browser-connection))
        (sly-eval-last-expression))
    (sly-eval-last-expression)))

(define-minor-mode lge2-client-mode
  "Minor mode for the engine's client sources.  Routes eval to JSCL."
  :lighter " JSCL"
  :keymap (let ((m (make-sparse-keymap)))
            (define-key m (kbd "C-c C-c") #'lge2-sly-eval-defun-dwim)
            (define-key m (kbd "C-x C-e") #'lge2-sly-eval-last-expression-dwim)
            (define-key m (kbd "C-c C-b") #'lge2-sly-connect-browser)
            m))

(defun lge2-client-mode-maybe ()
  (when (lge2-sly--client-buffer-p)
    (lge2-client-mode 1)))

(add-hook 'lisp-mode-hook #'lge2-client-mode-maybe)

(defvar lge2-root
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory holding lge2-sbcl.")

(defun lge2-sly-register-implementation ()
  "Register `lge2': SBCL inside the engine's guix profile."
  (add-to-list 'sly-lisp-implementations
               (list 'lge2 (list (expand-file-name "lge2-sbcl" lge2-root))))
  (setq sly-default-lisp 'lge2))

(with-eval-after-load 'sly
  (lge2-sly-register-implementation))

(defun lge2-sly-start ()
  "Start SLY on the engine's SBCL, inside the guix profile."
  (interactive)
  (lge2-sly-register-implementation)
  (sly-start :program (expand-file-name "lge2-sbcl" lge2-root)))

(provide 'lge2-sly)
;;; lge2-sly.el ends here
