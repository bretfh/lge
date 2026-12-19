;;; Optional local JACK test. No connections to hardware or existing servers.
(asdf:load-system :cl-collider)
(in-package #:sc-user)
(defun local-port ()
  (let ((socket (usocket:socket-connect nil nil :protocol :datagram
                                        :local-host "127.0.0.1" :local-port 0)))
    (unwind-protect (usocket:get-local-port socket) (usocket:socket-close socket))))

(setf *s* (make-external-server
           "Studio probe" :host "127.0.0.1" :port (local-port)
           :server-options (make-server-options :num-input-bus 0 :num-output-bus 2
                                                :load-synthdefs-p 0 :publish-to-rendezvous-p 0)))
(unwind-protect
     (progn
       (server-boot *s*)
       ;; Meter a private sine on a control bus. No Out to the speakers.
       (defsynth lge-meter ((gain 0.1))
         (out.kr 9 (amplitude.kr (sin-osc.ar 375 0 gain))))
       (let ((node (synth 'lge-meter :gain 0.12)))
         (sleep 0.6)
         (let ((before (control-get 9)))
           (ctrl node :gain 0.025)
           (sleep 0.6)
           (let ((after (control-get 9)))
             (free node)
             (sync)
             (format t "~&Live control ~S -> ~S~%" before after)
             (assert (> before (* 3 after) 0))))
         (format t "~&PASS live SynthDef upload, node, control, meter and release~%")))
  (when (boot-p *s*) (server-quit *s*)))
