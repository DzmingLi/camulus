;;; ecaml-smoke.el --- Exercise the native module in batch Emacs -*- lexical-binding: t; -*-

(require 'ert)
(require 'camulus)

(ert-deftest camulus-native-session ()
  (let* ((dir (make-temp-file "camulus-test-" t))
         (camulus-state-file (expand-file-name "state.sqlite3" dir))
         (camulus-home-views '((:name "Local" :inbox t :key "i")))
         (finished nil)
         (camulus-probe-event-hook
          (list (lambda (event)
                  (when (eq (car-safe event) 'finished)
                    (push (nth 2 event) finished))))))
    (unwind-protect
        (dotimes (_ 2)
          (setq finished nil)
          (should (equal (camulus-probe-status) "idle"))
          (call-interactively #'camulus)
          (should (derived-mode-p 'camulus-home-mode))
          (should (process-live-p camulus-probe--process))
          (call-interactively (key-binding (kbd "i")))
          (should (equal camulus-reader--inbox "Local"))
          (let* ((map (get-text-property 0 'local-map (car header-line-format)))
                 (last-input-event (list 'mouse-1 (list (selected-window) 'header-line '(0 . 0) 0))))
            (call-interactively (lookup-key map [header-line mouse-1])))
          (should (derived-mode-p 'camulus-home-mode))
          ;; The local database request must wake Emacs through the module pipe.
          (let ((deadline (+ (float-time) 5)))
            (while (and (null finished) (< (float-time) deadline))
              (accept-process-output nil 0.05)))
          (should (memq 'completed finished))
          (should (equal (camulus-probe-status) "running"))
          (camulus-probe-session-stop)
          (should-not camulus-probe--process)
          (should (equal (camulus-probe-status) "idle")))
      (camulus-probe-session-stop)
      (delete-directory dir t))))

;;; ecaml-smoke.el ends here
