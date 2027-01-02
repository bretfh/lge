;;; lisp-graphics-sly.el --- SLY against both of the engine's images  -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The engine runs two lisps at once: SBCL holding the world, and JSCL in the
;; browser drawing it.  This routes a C-c C-c to whichever one the file belongs
;; to, so a client function is redefined in the page you are looking at.
;;
;; Load it once, then:
;;
;;   M-x lisp-graphics-sly-start            SBCL, inside the guix profile
;;   (lisp-graphics/serve/relay:start)      from that REPL
;;   M-x lisp-graphics-sly-connect-browser  the second connection, to the running page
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

(defvar lisp-graphics-sly-relay-host "127.0.0.1"
  "Host the engine's Slynk relay listens on.")

(defvar lisp-graphics-sly-relay-port 4010
  "TCP port of the relay.  Matches *PORT* in src/serve/relay.lisp.")

(defvar lisp-graphics-sly-browser-connection nil
  "The SLY connection to the JSCL image, or nil.")

(define-obsolete-variable-alias
  'lisp-graphics-sly-client-path 'lisp-graphics-sly-client-paths "lisp-graphics P6")

(defvar lisp-graphics-sly-client-paths nil
  "Additional path patterns for browser files outside LGE's src/client/.

A list and not one string, because a game has client files of its own and this
routing is what decides which image `C-c C-c' reaches.  With a single literal, a
game living anywhere else had its client code sent to SBCL, where JSCL forms do
not compile and the error names neither the file nor the reason.  Add your
game's path:

  (add-to-list \='lisp-graphics-sly-client-paths \"/mygame/client/\")")

(defun lisp-graphics-sly-connect-browser ()
  "Connect SLY to the JSCL image in the browser, through the relay."
  (interactive)
  (setq lisp-graphics-sly-browser-connection
        (sly-connect lisp-graphics-sly-relay-host lisp-graphics-sly-relay-port))
  (message "lisp-graphics: SLY connected to the browser on %s:%d"
           lisp-graphics-sly-relay-host lisp-graphics-sly-relay-port))

(defun lisp-graphics-sly--client-buffer-p ()
  "Whether this buffer's file is compiled into the browser."
  (when buffer-file-name
    (or (cl-some (lambda (path) (string-match-p path buffer-file-name))
                 lisp-graphics-sly-client-paths)
        (let ((root (locate-dominating-file buffer-file-name "lisp-graphics.asd")))
          (and root (file-in-directory-p buffer-file-name
                                         (expand-file-name "src/client/" root)))))))

(defun lisp-graphics-sly--browser-live-p ()
  (and (lisp-graphics-sly--client-buffer-p)
       lisp-graphics-sly-browser-connection
       (sly-connected-p)))

(defun lisp-graphics-sly-eval-defun-dwim ()
  "Eval the defun at point in whichever image the file belongs to."
  (interactive)
  (if (lisp-graphics-sly--browser-live-p)
      (let ((sly-default-connection lisp-graphics-sly-browser-connection))
        (sly-eval-defun))
    (sly-eval-defun)))

(defun lisp-graphics-sly-eval-last-expression-dwim ()
  "Eval the expression before point in whichever image the file belongs to."
  (interactive)
  (if (lisp-graphics-sly--browser-live-p)
      (let ((sly-default-connection lisp-graphics-sly-browser-connection))
        (sly-eval-last-expression))
    (sly-eval-last-expression)))

(define-minor-mode lisp-graphics-client-mode
  "Minor mode for the engine's client sources.  Routes eval to JSCL."
  :lighter " JSCL"
  :keymap (let ((m (make-sparse-keymap)))
            (define-key m (kbd "C-c C-c") #'lisp-graphics-sly-eval-defun-dwim)
            (define-key m (kbd "C-x C-e") #'lisp-graphics-sly-eval-last-expression-dwim)
            (define-key m (kbd "C-c C-b") #'lisp-graphics-sly-connect-browser)
            m))

(defun lisp-graphics-client-mode-maybe ()
  (when (lisp-graphics-sly--client-buffer-p)
    (lisp-graphics-client-mode 1)))

(add-hook 'lisp-mode-hook #'lisp-graphics-client-mode-maybe)

(defvar lisp-graphics-root
  (file-name-directory (or load-file-name buffer-file-name))
  "The directory holding lisp-graphics-sbcl.")

(defun lisp-graphics-sly-register-implementation ()
  "Register `lisp-graphics': SBCL inside the engine's guix profile."
  (add-to-list 'sly-lisp-implementations
               (list 'lisp-graphics (list (expand-file-name "lisp-graphics-sbcl" lisp-graphics-root))))
  (setq sly-default-lisp 'lisp-graphics))

(with-eval-after-load 'sly
  (lisp-graphics-sly-register-implementation))

(defun lisp-graphics-sly-start ()
  "Start SLY on the engine's SBCL, inside the guix profile."
  (interactive)
  (lisp-graphics-sly-register-implementation)
  (sly-start :program (expand-file-name "lisp-graphics-sbcl" lisp-graphics-root)))

(provide 'lisp-graphics-sly)
;;; lisp-graphics-sly.el ends here
