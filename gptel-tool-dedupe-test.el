;;; gptel-tool-dedupe-test.el --- Tool-name collision tests  -*- lexical-binding: t; -*-

(require 'ert)
(require 'gptel)
(require 'gptel-request)
(require 'gptel-test-backends)

;;; Code:

(defun gptel-tool-dedupe-test--dummy-tool (name category result)
  "Create a test tool named NAME in CATEGORY returning RESULT."
  (gptel--make-tool-internal
   :name name
   :category category
   :function (lambda () result)))

(defun gptel-tool-dedupe-test--request-tools (tools)
  "Return TOOLS captured in a dry-run request."
  (let* ((backend (alist-get 'openai gptel-test-backends))
         (fsm (let ((gptel-backend backend)
                    (gptel-model 'gpt-4o-mini)
                    (gptel-track-response nil)
                    (gptel-use-tools t)
                    (gptel-tools tools))
                (gptel-request "hello" :dry-run t))))
    (plist-get (gptel-fsm-info fsm) :tools)))

(ert-deftest gptel-test-request-disambiguates-colliding-tool-names ()
  (let* ((filesystem
          (gptel-tool-dedupe-test--dummy-tool
           "list_files" "filesystem" :filesystem))
         (memory
          (gptel-tool-dedupe-test--dummy-tool
           "list_files" "memory" :memory))
         (ordinary
          (gptel-tool-dedupe-test--dummy-tool
           "read_file" "filesystem" :read))
         (original (list filesystem memory ordinary))
         (prepared (gptel-tool-dedupe-test--request-tools original)))
    (should (equal (mapcar #'gptel-tool-name prepared)
                   '("filesystem_list_files" "memory_list_files" "read_file")))
    (should (eq (funcall (gptel-tool-function (nth 0 prepared))) :filesystem))
    (should (eq (funcall (gptel-tool-function (nth 1 prepared))) :memory))
    (should (equal (mapcar #'gptel-tool-name original)
                   '("list_files" "list_files" "read_file")))))

(ert-deftest gptel-test-request-avoids-secondary-name-collisions ()
  (let ((prepared
         (gptel-tool-dedupe-test--request-tools
          (list
           (gptel-tool-dedupe-test--dummy-tool
            "list_files" "filesystem" :filesystem)
           (gptel-tool-dedupe-test--dummy-tool
            "list_files" "memory" :memory)
           (gptel-tool-dedupe-test--dummy-tool
            "filesystem_list_files" "legacy" :legacy)))))
    (should (equal (mapcar #'gptel-tool-name prepared)
                   '("filesystem_list_files_2"
                     "memory_list_files"
                     "filesystem_list_files")))))

(ert-deftest gptel-test-request-leaves-unique-tool-names-alone ()
  (let ((prepared
         (gptel-tool-dedupe-test--request-tools
          (list
           (gptel-tool-dedupe-test--dummy-tool
            "list_files" "filesystem" :list)
           (gptel-tool-dedupe-test--dummy-tool
            "read_file" "filesystem" :read)))))
    (should (equal (mapcar #'gptel-tool-name prepared)
                   '("list_files" "read_file")))))

(ert-deftest gptel-test-request-handles-underscores-without-parsing-names ()
  (let ((prepared
         (gptel-tool-dedupe-test--request-tools
          (list
           (gptel-tool-dedupe-test--dummy-tool
            "search_stuff" "web_search" :web)
           (gptel-tool-dedupe-test--dummy-tool
            "search_stuff" "memory_cache" :memory)))))
    (should (equal (mapcar #'gptel-tool-name prepared)
                   '("web_search_search_stuff"
                     "memory_cache_search_stuff")))
    (should (eq (funcall (gptel-tool-function (nth 0 prepared))) :web))
    (should (eq (funcall (gptel-tool-function (nth 1 prepared))) :memory))))

(ert-deftest gptel-test-preset-resolves-canonical-tool-paths ()
  (let* ((filesystem
          (gptel-tool-dedupe-test--dummy-tool
           "list_files" "filesystem" :filesystem))
         (memory
          (gptel-tool-dedupe-test--dummy-tool
           "list_files" "memory" :memory))
         (gptel--known-tools
          `(("filesystem" . (("list_files" . ,filesystem)))
            ("memory" . (("list_files" . ,memory)))))
         (gptel-tools nil))
    (gptel--apply-preset
     '(:tools (("filesystem" "list_files")
               ("memory" "list_files"))))
    (should (equal gptel-tools (list filesystem memory)))))

(provide 'gptel-tool-dedupe-test)

;;; gptel-tool-dedupe-test.el ends here
