;;; test-tailscale.el --- Tests for tailscale integration -*- lexical-binding: t; no-byte-compile: t; -*-

;;; Commentary:
;; ERT unit tests for tailscale.el.

;;; Code:

(require 'ert)
(require 'cl-lib)

(add-to-list 'load-path
             (expand-file-name
              ".." (file-name-directory (or load-file-name buffer-file-name))))

(require 'tailscale)

(defvar test-tailscale-mock-json
  "{\n  \"MagicDNSSuffix\": \"tuna-ionian.ts.net\",\n  \"CurrentTailnet\": {\"Name\": \"user@example.com\"},\n  \"Self\": {\"HostName\": \"laptop\", \"TailscaleIPs\": [\"100.93.226.33\"]},\n  \"Peer\": {\n    \"node1\": {\"HostName\": \"server1\", \"Online\": true, \"OS\": \"linux\", \"TailscaleIPs\": [\"100.80.39.36\"]},\n    \"node2\": {\"HostName\": \"phone\", \"Online\": false, \"OS\": \"android\", \"TailscaleIPs\": [\"100.106.219.33\"]}\n  }\n}"
  "Sample JSON status output for tests.")

(ert-deftest test-tailscale-status-json-parsing ()
  "Test parsing of `tailscale status --json' output."
  (cl-letf (((symbol-function 'tailscale--exec)
             (lambda (&rest args)
               (should (equal args '("status" "--json")))
               test-tailscale-mock-json)))
    (let ((data (tailscale-status-json)))
      (should (equal "tuna-ionian.ts.net" (map-elt data 'MagicDNSSuffix)))
      (should (equal "user@example.com" (map-elt (map-elt data 'CurrentTailnet) 'Name)))
      (should (equal "laptop" (map-elt (map-elt data 'Self) 'HostName))))))

(ert-deftest test-tailscale-nodes-extraction ()
  "Test extraction of self and peer node list."
  (cl-letf (((symbol-function 'tailscale--exec)
             (lambda (&rest _) test-tailscale-mock-json)))
    (let ((nodes (tailscale-nodes)))
      (should (= 3 (length nodes)))
      (should (equal "laptop" (map-elt (car nodes) 'HostName)))
      (should (equal "server1" (map-elt (nth 1 nodes) 'HostName)))
      (should (equal "phone" (map-elt (nth 2 nodes) 'HostName))))))

(ert-deftest test-tailscale-status-buffer-creation ()
  "Test `tailscale-status' populates status buffer."
  (cl-letf (((symbol-function 'tailscale--exec)
             (lambda (&rest _) test-tailscale-mock-json)))
    (tailscale-status)
    (let ((buf (get-buffer "*Tailscale Status*")))
      (should buf)
      (with-current-buffer buf
        (goto-char (point-min))
        (should (search-forward "Tailnet:      user@example.com" nil t))
        (should (search-forward "MagicDNS:     tuna-ionian.ts.net" nil t))
        (should (search-forward "server1" nil t))
        (should (eq major-mode 'tailscale-mode))))))

(ert-deftest test-tailscale-connect-and-disconnect ()
  "Test connect and disconnect trigger CLI commands."
  (let (executed-args)
    (cl-letf (((symbol-function 'tailscale--exec)
               (lambda (&rest args) (setq executed-args args) "")))
      (tailscale-connect)
      (should (equal '("up") executed-args))
      (tailscale-disconnect)
      (should (equal '("down") executed-args)))))

(ert-deftest test-tailscale-copy-ip ()
  "Test selecting node IP copies IP to kill ring."
  (cl-letf (((symbol-function 'tailscale--exec)
             (lambda (&rest _) test-tailscale-mock-json))
            ((symbol-function 'completing-read)
             (lambda (_prompt choices &rest _) (car (car choices)))))
    (tailscale-copy-ip)
    (should (equal "100.93.226.33" (current-kill 0)))))

(ert-deftest test-tailscale-exec-missing-binary ()
  "Signaling error when tailscale binary is missing."
  (let ((tailscale-cli-executable "nonexistent-tailscale-binary"))
    (should-error (tailscale--exec "status") :type 'user-error)))

(defmacro test-tailscale-with-exec (output &rest body)
  "Run BODY with `tailscale--exec' mocked to return OUTPUT.
The arguments of the last call are bound to `test-tailscale-args'."
  (declare (indent 1))
  `(let (test-tailscale-args)
     (ignore test-tailscale-args)
     (cl-letf (((symbol-function 'tailscale--exec)
                (lambda (&rest args)
                  (setq test-tailscale-args args)
                  ,output)))
       ,@body)))

(ert-deftest test-tailscale-self-ipv4 ()
  "Return the first IPv4 address from Self.TailscaleIPs."
  (test-tailscale-with-exec
      "{\"Self\": {\"TailscaleIPs\": [\"fd7a:115c:a1e0::1\", \"100.93.226.33\"]}}"
    (should (equal "100.93.226.33" (tailscale-self-ipv4)))))

(ert-deftest test-tailscale-self-ipv4-none ()
  "Return nil when no IPv4 address or no Self node exists."
  (test-tailscale-with-exec
      "{\"Self\": {\"TailscaleIPs\": [\"fd7a:115c:a1e0::1\"]}}"
    (should-not (tailscale-self-ipv4)))
  (test-tailscale-with-exec "{}"
    (should-not (tailscale-self-ipv4)))
  (test-tailscale-with-exec ""
    (should-not (tailscale-self-ipv4))))

(ert-deftest test-tailscale-self-ipv4-unavailable ()
  "Return nil when the tailscale CLI is unavailable."
  (let ((tailscale-cli-executable "nonexistent-tailscale-binary"))
    (should-not (tailscale-self-ipv4))
    (should-not (tailscale-magicdns-name))))

(ert-deftest test-tailscale-magicdns-name ()
  "Strip the trailing dot from Self.DNSName."
  (test-tailscale-with-exec
      "{\"Self\": {\"DNSName\": \"laptop.tuna-ionian.ts.net.\"}}"
    (should (equal "laptop.tuna-ionian.ts.net" (tailscale-magicdns-name))))
  (test-tailscale-with-exec
      "{\"Self\": {\"DNSName\": \"laptop.tuna-ionian.ts.net\"}}"
    (should (equal "laptop.tuna-ionian.ts.net" (tailscale-magicdns-name))))
  (test-tailscale-with-exec "{\"Self\": {\"DNSName\": \"\"}}"
    (should-not (tailscale-magicdns-name)))
  (test-tailscale-with-exec "{\"Self\": {}}"
    (should-not (tailscale-magicdns-name))))

(ert-deftest test-tailscale-cgnat-address-p-strings ()
  "Classify dotted IPv4 strings against 100.64.0.0/10."
  (should (tailscale-cgnat-address-p "100.64.0.0"))
  (should (tailscale-cgnat-address-p "100.93.226.33"))
  (should (tailscale-cgnat-address-p "100.127.255.255"))
  (should-not (tailscale-cgnat-address-p "100.63.255.255"))
  (should-not (tailscale-cgnat-address-p "100.128.0.0"))
  (should-not (tailscale-cgnat-address-p "127.0.0.1"))
  (should-not (tailscale-cgnat-address-p "192.168.1.10")))

(ert-deftest test-tailscale-cgnat-address-p-vectors ()
  "Classify `process-contact' style vectors, ignoring the port."
  (should (tailscale-cgnat-address-p [100 80 39 36]))
  (should (tailscale-cgnat-address-p [100 80 39 36 54321]))
  (should-not (tailscale-cgnat-address-p [127 0 0 1 8080]))
  (should-not (tailscale-cgnat-address-p [100 128 0 0 80])))

(ert-deftest test-tailscale-cgnat-address-p-malformed ()
  "Reject malformed input with nil."
  (should-not (tailscale-cgnat-address-p nil))
  (should-not (tailscale-cgnat-address-p ""))
  (should-not (tailscale-cgnat-address-p "100.64.0"))
  (should-not (tailscale-cgnat-address-p "100.64.0.0.1"))
  (should-not (tailscale-cgnat-address-p "100.64.0.256"))
  (should-not (tailscale-cgnat-address-p "100.64.x.1"))
  (should-not (tailscale-cgnat-address-p "100.64.0.-1"))
  (should-not (tailscale-cgnat-address-p " 100.64.0.1"))
  (should-not (tailscale-cgnat-address-p 100))
  (should-not (tailscale-cgnat-address-p [100 64 0]))
  (should-not (tailscale-cgnat-address-p [100 64 0 1 2 3]))
  (should-not (tailscale-cgnat-address-p [100 300 0 1]))
  (should-not (tailscale-cgnat-address-p ["100" 64 0 1]))
  ;; IPv6 vectors from `process-contact' have 8 or 9 elements.
  (should-not (tailscale-cgnat-address-p [0 0 0 0 0 0 0 1 80])))

(ert-deftest test-tailscale-serve-start-args ()
  "Build `tailscale serve' arguments with and without a path."
  (test-tailscale-with-exec ""
    (should (equal "" (tailscale-serve-start 8080)))
    (should (equal '("serve" "--bg" "http://127.0.0.1:8080")
                   test-tailscale-args))
    (tailscale-serve-start 3000 "/app")
    (should (equal '("serve" "--bg" "--set-path" "/app"
                     "http://127.0.0.1:3000")
                   test-tailscale-args))
    (tailscale-serve-start 3000 "")
    (should (equal '("serve" "--bg" "http://127.0.0.1:3000")
                   test-tailscale-args))))

(ert-deftest test-tailscale-serve-start-returns-output ()
  "Return the CLI output from `tailscale-serve-start'."
  (test-tailscale-with-exec "Available within your tailnet\n"
    (should (equal "Available within your tailnet\n"
                   (tailscale-serve-start 8080)))))

(ert-deftest test-tailscale-serve-start-invalid-port ()
  "Reject invalid ports without calling the CLI."
  (test-tailscale-with-exec ""
    (should-error (tailscale-serve-start 0) :type 'user-error)
    (should-error (tailscale-serve-start 70000) :type 'user-error)
    (should-error (tailscale-serve-start "8080") :type 'user-error)
    (should-not test-tailscale-args)))

(ert-deftest test-tailscale-serve-reset ()
  "Invoke `tailscale serve reset'."
  (test-tailscale-with-exec ""
    (tailscale-serve-reset)
    (should (equal '("serve" "reset") test-tailscale-args))))

(ert-deftest test-tailscale-serve-status ()
  "Parse `tailscale serve status --json' output into an alist."
  (test-tailscale-with-exec
      "{\"TCP\": {\"443\": {\"HTTPS\": true}},
        \"Web\": {\"laptop.tuna-ionian.ts.net:443\":
                  {\"Handlers\": {\"/\": {\"Proxy\": \"http://127.0.0.1:8080\"}}}}}"
    (let* ((data (tailscale-serve-status))
           (web (map-elt data 'Web)))
      (should (equal '("serve" "status" "--json") test-tailscale-args))
      (should (equal 'laptop.tuna-ionian.ts.net:443 (caar web)))
      (should (equal "http://127.0.0.1:8080"
                     (map-elt (cdar (map-elt (cdar web) 'Handlers))
                              'Proxy)))
      (should (string-match-p "laptop.tuna-ionian.ts.net:443"
                              (tailscale--serve-status-summary data))))))

(ert-deftest test-tailscale-serve-status-empty ()
  "Return nil for empty or unparseable serve status output."
  (test-tailscale-with-exec ""
    (should-not (tailscale-serve-status)))
  (test-tailscale-with-exec "{}\n"
    (should-not (tailscale-serve-status))
    (should (equal "No serve configuration"
                   (tailscale--serve-status-summary nil))))
  (test-tailscale-with-exec "not json"
    (should-not (tailscale-serve-status))))

(ert-deftest test-tailscale-connect-disconnect-logx ()
  "Emit structured logx events and echo-only messages for connect/disconnect."
  (let ((logx-default-level 'info)
        (logx-category-levels nil)
        (logx-echo-enabled t)
        (logx-echo-log-to-messages nil)
        (message-log-max 1000)
        events echoed)
    (cl-letf (((symbol-function 'tailscale--exec)
               (lambda (&rest args)
                 (if (equal args '("up")) "Up\n" "")))
              ((symbol-function 'logx--emit-event)
               (lambda (level category msg _src data)
                 (push (list :level level :category category :msg msg :data data)
                       events)))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (should-not message-log-max)
                 (push (apply #'format fmt args) echoed))))
      (tailscale-connect)
      (tailscale-disconnect))
    (setq events (nreverse events)
          echoed (nreverse echoed))
    (should (= (length events) 2))
    (should (eq (plist-get (nth 0 events) :level) 'info))
    (should (eq (plist-get (nth 0 events) :category) 'tailscale))
    (should (equal (plist-get (nth 0 events) :msg) "Up"))
    (should (eq (plist-get (nth 1 events) :level) 'info))
    (should (eq (plist-get (nth 1 events) :category) 'tailscale))
    (should (equal (plist-get (nth 1 events) :msg) "Disconnected"))
    (should (equal echoed '("tailscale: Connecting..."
                            "Up"
                            "tailscale: Disconnecting..."
                            "Disconnected")))))

(ert-deftest test-tailscale-copy-ip-logx ()
  "Log copied IP with structured context without writing to `*Messages*'."
  (let ((logx-default-level 'info)
        (logx-category-levels nil)
        (logx-echo-enabled t)
        (logx-echo-log-to-messages nil)
        (message-log-max 1000)
        events echoed)
    (cl-letf (((symbol-function 'tailscale--exec)
               (lambda (&rest _) test-tailscale-mock-json))
              ((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _) (car (car choices))))
              ((symbol-function 'logx--emit-event)
               (lambda (level category msg _src data)
                 (push (list :level level :category category :msg msg :data data)
                       events)))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (should-not message-log-max)
                 (push (apply #'format fmt args) echoed))))
      (tailscale-copy-ip))
    (should (= (length events) 1))
    (should (eq (plist-get (car events) :level) 'info))
    (should (eq (plist-get (car events) :category) 'tailscale))
    (should (equal (plist-get (plist-get (car events) :data) :ip)
                   "100.93.226.33"))
    (should (equal echoed '("Copied IP 100.93.226.33 to kill ring")))))

(ert-deftest test-tailscale-file-send-logx ()
  "Log Taildrop progress and sentinel outcomes through logx."
  (let ((temp-file (make-temp-file "tailscale-send-"))
        (logx-default-level 'info)
        (logx-category-levels nil)
        (logx-echo-enabled t)
        (logx-echo-log-to-messages nil)
        (message-log-max 1000)
        captured-sentinel events echoed)
    (unwind-protect
        (cl-letf (((symbol-function 'make-process)
                   (lambda (&rest plist)
                     (setq captured-sentinel (plist-get plist :sentinel))
                     'fake-proc))
                  ((symbol-function 'process-status) (lambda (_) 'exit))
                  ((symbol-function 'process-exit-status)
                   (let ((statuses '(0 1)))
                     (lambda (_) (pop statuses))))
                  ((symbol-function 'logx--emit-event)
                   (lambda (level category msg _src data)
                     (push (list :level level :category category
                                 :msg msg :data data)
                           events)))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (should-not message-log-max)
                     (push (apply #'format fmt args) echoed))))
          (tailscale-file-send temp-file "server1")
          (funcall captured-sentinel 'fake-proc "finished\n")
          (funcall captured-sentinel 'fake-proc "exited abnormally\n"))
      (delete-file temp-file))
    (setq events (nreverse events)
          echoed (nreverse echoed))
    (should (= (length events) 2))
    (should (eq (plist-get (nth 0 events) :level) 'info))
    (should (eq (plist-get (nth 0 events) :category) 'tailscale.taildrop))
    (should (equal (plist-get (plist-get (nth 0 events) :data) :target)
                   "server1"))
    (should (eq (plist-get (nth 1 events) :level) 'error))
    (should (eq (plist-get (nth 1 events) :category) 'tailscale.taildrop))
    (should (= (plist-get (plist-get (nth 1 events) :data) :exit-status) 1))
    (should (string-prefix-p "tailscale: Sending " (car echoed)))))

(ert-deftest test-tailscale-serve-logx ()
  "Log serve mutations under `tailscale.serve' and echo status interactively."
  (let ((logx-default-level 'info)
        (logx-category-levels nil)
        (logx-echo-enabled t)
        (logx-echo-log-to-messages nil)
        (message-log-max 1000)
        events echoed)
    (cl-letf (((symbol-function 'tailscale--exec)
               (lambda (&rest args)
                 (if (equal args '("serve" "status" "--json")) "{}" "")))
              ((symbol-function 'logx--emit-event)
               (lambda (level category msg _src data)
                 (push (list :level level :category category :msg msg :data data)
                       events)))
              ((symbol-function 'called-interactively-p)
               (lambda (_kind) t))
              ((symbol-function 'message)
               (lambda (fmt &rest args)
                 (should-not message-log-max)
                 (push (apply #'format fmt args) echoed))))
      (tailscale-serve-start 8080 "/app")
      (tailscale-serve-reset)
      (tailscale-serve-status))
    (setq events (nreverse events)
          echoed (nreverse echoed))
    (should (= (length events) 2))
    (should (eq (plist-get (nth 0 events) :category) 'tailscale.serve))
    (should (equal (plist-get (nth 0 events) :msg)
                   "Serving http://127.0.0.1:8080"))
    (should (= (plist-get (plist-get (nth 0 events) :data) :port) 8080))
    (should (equal (plist-get (plist-get (nth 0 events) :data) :path) "/app"))
    (should (eq (plist-get (nth 1 events) :category) 'tailscale.serve))
    (should (equal (plist-get (nth 1 events) :msg)
                   "Serve configuration reset"))
    (should (equal echoed '("Serving http://127.0.0.1:8080"
                            "Serve configuration reset"
                            "tailscale: No serve configuration")))))

(provide 'test-tailscale)
;;; test-tailscale.el ends here
