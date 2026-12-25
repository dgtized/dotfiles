;; Teach projectile about platformio subprojects rooted with platformio.ini
(with-eval-after-load 'projectile
  (projectile-register-project-type 'platformio '("platformio.ini")
                                    :project-file "platformio.ini"
                                    :compile "pio run"
                                    :test "pio test"
                                    :run "pio run --target upload")

  (add-to-list 'projectile-project-root-files-bottom-up "platformio.ini"))

(provide 'clgc-esp32)
