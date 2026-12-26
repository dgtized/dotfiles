;; Teach projectile about platformio subprojects rooted with platformio.ini
(with-eval-after-load 'projectile
  (projectile-register-project-type 'platformio '("platformio.ini")
                                    :project-file "platformio.ini"
                                    :compile "pio run"
                                    :test "pio test"
                                    :run "pio run --target upload")

  (add-to-list 'projectile-project-root-files-bottom-up "platformio.ini"))

(defun clgc-pio-compile-env-advice (orig-fun &rest args)
  "Add PlatformIO path to `compilation-environment' when in a PIO project."
  (if (locate-dominating-file default-directory "platformio.ini")
      (let* ((pio-path (expand-file-name "~/.platformio/penv/bin"))
             (new-path (concat "PATH=" pio-path ":" (getenv "PATH")))
             (compilation-environment (cons new-path compilation-environment)))
        (apply orig-fun args))
    (apply orig-fun args)))

(advice-add 'compile :around #'clgc-pio-compile-env-advice)

(provide 'clgc-esp32)
