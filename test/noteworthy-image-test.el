;;; noteworthy-image-test.el --- Tests for noteworthy-image  -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'noteworthy-image)

(ert-deftest noteworthy-image-test-format-by-mode ()
  (with-temp-buffer
    (should (equal (noteworthy-image--format-call "images/a.png")
                   "#image(\"images/a.png\")"))
    (setq-local noteworthy-latex-mode t)
    (should (equal (noteworthy-image--format-call "images/a.png")
                   "\\includegraphics[width=\\linewidth]{images/a.png}"))))

(ert-deftest noteworthy-image-test-paste-latex ()
  (let* ((dir (make-temp-file "nwimg" t))
         (file (expand-file-name "main.tex" dir))
         (data (concat "\x89PNG\r\n\x1a\n\0\1\377"))
         (data (encode-coding-string data 'binary))
         (synced nil))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name file)
          (setq-local noteworthy-latex-mode t)
          (cl-letf (((symbol-function 'noteworthy-image-grab)
                     (lambda () (cons data "png")))
                    ((symbol-function 'emacs-collab-sync-file)
                     (lambda (f) (push f synced))))
            (let ((path (noteworthy-image-paste)))
              (should (string-match-p
                       "\\`\\\\includegraphics\\[width=\\\\linewidth\\]{images/[0-9a-f]\\{12\\}\\.png}\\'"
                       (buffer-string)))
              (should (equal (list path) synced))
              (should (equal (with-temp-buffer
                               (set-buffer-multibyte nil)
                               (insert-file-contents-literally path)
                               (buffer-string))
                             data)))))
      (delete-directory dir t))))

(ert-deftest noteworthy-image-test-paste-typst-unchanged ()
  (let* ((dir (make-temp-file "nwimg" t))
         (file (expand-file-name "p.typ" dir)))
    (unwind-protect
        (with-temp-buffer
          (setq buffer-file-name file)
          (cl-letf (((symbol-function 'noteworthy-image-grab)
                     (lambda () (cons "x" "png"))))
            (noteworthy-image-paste)
            (should (string-match-p "\\`#image(\"images/[0-9a-f]+\\.png\")\\'"
                                    (buffer-string)))))
      (delete-directory dir t))))

(provide 'noteworthy-image-test)
;;; noteworthy-image-test.el ends here
