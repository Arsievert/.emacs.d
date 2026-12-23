;;; yc-test.el --- Tests for yocto-companion  -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for the parts that do not need a remote: the parsers, the
;; debug-path rewriting, the frame matcher, and the handling of a
;; recipe's environment and an image's index.  The fixtures were
;; captured from a real build (raspberrypi0-2w-64, kernel 6.12, Yocto
;; "wrynose") and trimmed.
;;
;;   emacs --batch -Q -L . -l test/yc-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'yocto-companion)
(require 'yc-disasm)
(require 'yc-nm)
(require 'yc-oops)
(require 'yc-nav)
(require 'yc-menu)
(require 'yc-recipe)
(require 'yc-image)
(require 'yc-bb)

(defconst yc-test--dir
  (expand-file-name "fixtures/" (file-name-directory
                                 (or load-file-name buffer-file-name))))

(defun yc-test--fixture (name)
  (with-temp-buffer
    (insert-file-contents (expand-file-name name yc-test--dir))
    (buffer-string)))

(defmacro yc-test--with-project (&rest body)
  "Run BODY with a project \"t\" whose discovery comes from the fixture."
  (declare (indent 0))
  `(let* ((yc-projects '(("t" :root "/tmp/yc-test-root/")))
          (yc--memory (make-hash-table :test #'equal))
          (yc-cache-directory (make-temp-file "yc-test" t)))
     (unwind-protect
         (progn
           (puthash '("/tmp/yc-test-root/" . vars)
                    (yc--parse-discovery (yc-test--fixture "bitbake-e.txt"))
                    yc--memory)
           (puthash '("/tmp/yc-test-root/" . stamp-checked) t yc--memory)
           (puthash '("/tmp/yc-test-root/" . layers-checked) t yc--memory)
           ,@body)
       (delete-directory yc-cache-directory t))))

(defconst yc-test--ksrc
  "/workdir/builds/bitbake-builds/rpi02w/build/tmp/work-shared/raspberrypi0-2w-64/kernel-source")

(ert-deftest yc-test-parse-variables ()
  (let ((vars (yc--parse-variables (yc-test--fixture "bitbake-e.txt"))))
    (should (equal (cdr (assoc "TARGET_PREFIX" vars)) "aarch64-oe-linux-"))
    (should (equal (cdr (assoc "MACHINE" vars)) "raspberrypi0-2w-64"))
    (should (equal (cdr (assoc "ARCH" vars)) "arm64"))   ; "export ARCH=" line
    (should (equal (cdr (assoc "STAGING_KERNEL_DIR" vars)) yc-test--ksrc))
    (should (string-suffix-p "-standard-build" (cdr (assoc "B" vars))))
    ;; Leading whitespace inside the quotes is trimmed.
    (should (string-prefix-p "broadcom/" (cdr (assoc "KERNEL_DEVICETREE" vars))))))

(ert-deftest yc-test-parse-discovery-markers ()
  (let ((data (yc--parse-discovery
               "B=\"/b\"\n@@yc-source fallback\n@@yc-tool objdump /x/a-objdump\n\
@@yc-tool dtc /b/scripts/dtc/dtc\n@@yc-stamp 1700000000\n")))
    (should (equal (plist-get data :source) "fallback"))
    (should (equal (plist-get data :stamp) "1700000000"))
    (should (equal (cdr (assoc "objdump" (plist-get data :tools)))
                   "/x/a-objdump"))))

(ert-deftest yc-test-overrides-win ()
  (yc-test--with-project
    (should (equal (yc-var "t" "TARGET_PREFIX") "aarch64-oe-linux-"))
    (let ((yc-projects '(("t" :root "/tmp/yc-test-root/"
                          :vars (("TARGET_PREFIX" . "arm-none-eabi-")
                                 ("OBJDUMP" . "/opt/sdk/objdump"))))))
      (should (equal (yc-var "t" "TARGET_PREFIX") "arm-none-eabi-"))
      (should (equal (yc-tool "t" "objdump") "/opt/sdk/objdump")))))

(ert-deftest yc-test-prefix-maps ()
  (yc-test--with-project
    (let ((maps (yc--prefix-maps "t")))
      (should (member (cons "/usr/src/debug/linux-raspberrypi/6.12.85+git"
                            yc-test--ksrc)
                      maps))
      (should (member (cons "/usr/src/kernel" yc-test--ksrc) maps))
      ;; Sysroot rewrites map to the empty string and are not usable.
      (should-not (cl-find "" maps :key #'car :test #'equal)))))

(ert-deftest yc-test-source-candidates ()
  (yc-test--with-project
    (should (equal (car (yc--source-candidates
                         "t" "/usr/src/kernel/drivers/usb/dwc2/core.c"))
                   (concat yc-test--ksrc "/drivers/usb/dwc2/core.c")))
    (should (equal (car (yc--source-candidates "t" "drivers/usb/dwc2/core.c"))
                   (concat yc-test--ksrc "/drivers/usb/dwc2/core.c")))
    ;; An out-of-tree module's own /usr/src/debug/PN/PV prefix.
    (let* ((module '(:name "yk_hello" :origin out-of-tree
                     :path "/b/tmp/work/mach-oe-linux/yk-hello/1.0/sources/yk-hello-1.0/yk_hello.ko"))
           (cands (yc--source-candidates
                   "t" "/usr/src/debug/yk-hello/1.0/yk_hello.c" module)))
      (should (equal (car cands)
                     "/b/tmp/work/mach-oe-linux/yk-hello/1.0/sources/yk-hello-1.0/yk_hello.c"))
      ;; objdump --prefix glued the module directory onto a kernel header.
      (should (member (concat yc-test--ksrc "/include/linux/slab.h")
                      (yc--source-candidates
                       "t"
                       "/b/tmp/work/mach-oe-linux/yk-hello/1.0/sources/yk-hello-1.0/include/linux/slab.h"
                       module))))))

(ert-deftest yc-test-parse-modules ()
  (let* ((kb "/workdir/builds/bitbake-builds/rpi02w/build/tmp/work/raspberrypi0_2w_64-oe-linux/linux-raspberrypi/6.12.85+git/linux-raspberrypi0_2w_64-standard-build")
         (modules (yc--parse-modules (yc-test--fixture "find-ko.txt") kb))
         (get (lambda (n) (cl-find n modules :test #'equal
                                   :key (lambda (e) (plist-get e :name))))))
    (should (= (length modules) 4))
    (should (eq (plist-get (funcall get "dwc2") :origin) 'in-tree))
    (should (equal (plist-get (funcall get "dwc2") :recipe) "linux-raspberrypi"))
    ;; The build-tree copy wins over the -dbg package copy.
    (should-not (string-match-p "packages-split"
                                (plist-get (funcall get "dwc2") :path)))
    ;; cdc-ether.ko is known to the kernel as cdc_ether.
    (should (funcall get "cdc_ether"))
    (should (eq (plist-get (funcall get "yk_hello") :origin) 'out-of-tree))
    (should (equal (plist-get (funcall get "yk_hello") :recipe) "yk-hello"))
    (should (eq (plist-get (funcall get "onlydbg") :origin) 'dbg-package))))

(ert-deftest yc-test-parse-config ()
  (let ((config (yc--parse-config (yc-test--fixture "config.txt"))))
    (should (equal (cdr (assoc "CONFIG_USB_DWC2" config)) "m"))
    (should (equal (cdr (assoc "CONFIG_DEBUG_INFO_NONE" config)) "y"))
    (should (equal (cdr (assoc "CONFIG_DEBUG_INFO_DWARF5" config)) "n"))
    (should (equal (cdr (assoc "CONFIG_LOCALVERSION" config)) "\"-v8\""))
    (should-not (assoc "CONFIG_NOPE" config))))

(ert-deftest yc-test-parse-symvers ()
  (let ((symvers (yc--parse-symvers (yc-test--fixture "symvers.txt"))))
    (should (equal (assoc "usb_add_hcd" symvers)
                   '("usb_add_hcd" "vmlinux" "EXPORT_SYMBOL_GPL")))
    (should (equal (nth 1 (assoc "dwc2_pci_ids" symvers))
                   "drivers/usb/dwc2/dwc2"))))

(ert-deftest yc-test-parse-aliases ()
  (let ((aliases (yc--parse-aliases (yc-test--fixture "aliases.txt"))))
    (should (equal (cdr (assoc "of:N*T*Cbrcm,bcm2835-usb" aliases)) "dwc2"))
    (should (equal (cdr (assoc "i2c:mcp23008" aliases)) "pinctrl_mcp23s08_i2c")))
  (should (equal (yc--parse-modules-alias
                  "# Aliases extracted from modules themselves.\n\
alias of:N*T*Cbrcm,bcm2835-usb dwc2\nalias usb:v0525pA4A2d*dc*dsc*dp*ic*isc*ip*in* cdc-subset\n")
                 '(("of:N*T*Cbrcm,bcm2835-usb" . "dwc2")
                   ("usb:v0525pA4A2d*dc*dsc*dp*ic*isc*ip*in*" . "cdc_subset")))))

(ert-deftest yc-test-parse-recipes ()
  (let* ((recipes (yc--parse-recipes (yc-test--fixture "show-recipes.txt")
                                     (yc-test--fixture "show-appends.txt")))
         (kernel (cdr (assoc "linux-raspberrypi" recipes)))
         (v612 (cl-find-if (lambda (v) (string-suffix-p "_6.12.bb" (car v)))
                           kernel)))
    (should (= (length kernel) 3))
    ;; The preferred version is listed first.
    (should (eq v612 (car kernel)))
    (should v612)
    (should (= (length (cdr v612)) 4))
    (should (string-suffix-p "meta-rauc-raspberrypi/recipes-kernel/linux/linux-raspberrypi_%.bbappend"
                             (cadr v612)))
    (should (assoc "busybox" recipes))
    (should-not (cdr (cadr (assoc "busybox" recipes))))))

(ert-deftest yc-test-parse-nm ()
  (let ((symbols (yc--parse-nm (yc-test--fixture "nm.txt"))))
    (should (member "dwc2_hsotg_irq" symbols))
    (should (member "init_module" symbols))
    ;; Data and CRC symbols are not functions.
    (should-not (member "dr_mode_fops" symbols))
    (should-not (member "__crc_dwc2_pci_ids" symbols))))

(ert-deftest yc-test-nm-parse ()
  (let ((symbols (yc-nm--parse "\
                 U __stack_chk_fail
0000000000000000 r __crc_dwc2_pci_ids
0000000000000000 0000000000000028 T cleanup_module
0000000000009b7c 00000000000007c0 t dwc2_hsotg_irq
00000000000020e8 0000000000000120 r dr_mode_fops
nm: warning: ignored
")))
    (should (equal (mapcar #'car symbols)
                   '("__stack_chk_fail" "__crc_dwc2_pci_ids" "cleanup_module"
                     "dwc2_hsotg_irq" "dr_mode_fops")))
    (should (equal (assoc "__stack_chk_fail" symbols)
                   '("__stack_chk_fail" "U" nil nil)))
    (should (equal (assoc "__crc_dwc2_pci_ids" symbols)
                   '("__crc_dwc2_pci_ids" "r" 0 nil)))
    (should (equal (assoc "dwc2_hsotg_irq" symbols)
                   '("dwc2_hsotg_irq" "t" #x9b7c #x7c0)))
    (should (yc-nm--function-p (assoc "cleanup_module" symbols)))
    (should-not (yc-nm--function-p (assoc "dr_mode_fops" symbols)))))

(ert-deftest yc-test-nm-script ()
  (yc-test--with-project
    (let ((yc-projects '(("t" :root "/tmp/yc-test-root/"
                          :vars (("NM" . "/opt/sdk/nm")))))
          (module '(:name "m" :path "/b/m.ko")))
      (should (string-match-p "nm -n -S /b/m\\.ko 2>&1\\'"
                              (yc-nm--script "t" module nil)))
      (should (string-search "YC_RE=\\^dwc2_ awk"
                             (yc-nm--script "t" module "^dwc2_"))))))

(ert-deftest yc-test-nm-render ()
  (yc-test--with-project
    (let ((buffer (yc-nm--render
                   "t" '(:name "m" :path "/b/m.ko") nil
                   "                 U printk\n\
0000000000000010 0000000000000040 t small\n\
0000000000000050 0000000000000200 T big\n")))
      (unwind-protect
          (with-current-buffer buffer
            (should (derived-mode-p 'yc-nm-mode))
            (should (= (length tabulated-list-entries) 3))
            (goto-char (point-min))
            (should (equal (car (tabulated-list-get-id)) "printk"))
            (tabulated-list-sort 1)
            (tabulated-list-sort 1)
            (goto-char (point-min))
            (should (equal (car (tabulated-list-get-id)) "big")))
        (kill-buffer buffer)))
    (should-error (yc-nm--render "t" '(:name "m" :path "/b/m.ko") nil
                                 "nm: '/b/m.ko': No such file\n")
                  :type 'user-error)))

(ert-deftest yc-test-imports-resolve ()
  (let ((table (make-hash-table :test #'equal))
        (symbols (yc-nm--parse "\
                 U usb_add_hcd
                 U system_state
                 U __aeabi_unknown
0000000000000010 0000000000000040 t local_fn
")))
    (dolist (e (yc--parse-symvers (yc-test--fixture "symvers.txt")))
      (puthash (car e) e table))
    (let ((imports (yc-imports--resolve symbols table)))
      (should (equal imports
                     '(("usb_add_hcd" "EXPORT_SYMBOL_GPL" "vmlinux")
                       ("system_state" "EXPORT_SYMBOL" "vmlinux")
                       ("__aeabi_unknown" nil nil))))
      (should (yc-imports--gpl-only-p "EXPORT_SYMBOL_GPL"))
      (should-not (yc-imports--gpl-only-p "EXPORT_SYMBOL"))
      (should (equal (yc-imports--summary "m" "Proprietary" imports)
                     "m (license Proprietary) uses 3 symbols: \
1 EXPORT_SYMBOL, 1 EXPORT_SYMBOL_GPL, 1 not exported")))))

(ert-deftest yc-test-imports-render ()
  (yc-test--with-project
    (let ((table (make-hash-table :test #'equal)))
      (dolist (e (yc--parse-symvers (yc-test--fixture "symvers.txt")))
        (puthash (car e) e table))
      (puthash '("/tmp/yc-test-root/" . symvers-table) table yc--memory))
    (let ((gpl-face
           (lambda (license)
             (let ((buffer (yc-imports--render
                            "t" '(:name "m" :path "/b/m.ko") license
                            "                 U usb_add_hcd\n"))) 
               (unwind-protect
                   (with-current-buffer buffer
                     (should (derived-mode-p 'yc-imports-mode))
                     (get-text-property
                      0 'face (aref (cadr (car tabulated-list-entries)) 1)))
                 (kill-buffer buffer))))))
      (should (eq (funcall gpl-face "Proprietary") 'error))
      (should-not (funcall gpl-face "GPL v2")))))

(ert-deftest yc-test-frame-regexp ()
  (should (equal (yc-oops-parse-frame "[ 1.0] pc : yk_hello_init+0x40/0x70 [yk_hello]")
                 '(:symbol "yk_hello_init" :offset 64 :length 112
                   :module "yk_hello" :text "yk_hello_init+0x40/0x70 [yk_hello]")))
  ;; No module, so vmlinux.
  (should-not (plist-get (yc-oops-parse-frame " do_one_initcall+0x60/0x1f8")
                         :module))
  ;; Build id after the module name, and GCC clone suffixes.
  (should (equal (plist-get (yc-oops-parse-frame
                             "dwc2_hsotg_irq+0x4c/0x6a0 [dwc2 abcdef0123456789]")
                            :module)
                 "dwc2"))
  (should (equal (plist-get (yc-oops-parse-frame
                             "yk_hello_work.constprop.0.isra.0+0x10/0x38 [yk_hello]")
                            :symbol)
                 "yk_hello_work.constprop.0.isra.0"))
  (should-not (yc-oops-parse-frame "x0 : 0000000000000000 x1 : ffffffc0")))

(ert-deftest yc-test-oops-text ()
  (let ((text (yc-test--fixture "oops.txt")))
    (should (equal (yc-oops-kernel-release text) "6.12.85-v8"))
    (should (equal (yc-oops-kernel-release
                    "CPU: 1 PID: 1 Comm: swapper/0 Not tainted 6.6.31-yocto-standard #1")
                   "6.6.31-yocto-standard"))
    (with-temp-buffer
      (insert text)
      (let ((frames (yc-oops--collect (point-min) (point-max))))
        (should (= (length frames) 7))
        (should (equal (plist-get (cdr (nth 0 frames)) :module) "yk_hello")))
      (goto-char (point-min))
      (search-forward "lr : do_one")
      (should (equal (plist-get (yc-oops-frame-at-point) :symbol)
                     "do_one_initcall")))))

(ert-deftest yc-test-parse-locations ()
  (should (equal (yc-oops--parse-locations
                  (split-string (yc-test--fixture "addr2line.txt") "\n" t))
                 '(("yk_hello_init" "/usr/src/debug/yk-hello/1.0/yk_hello.c" 27)
                   ("yk_hello_init" "/usr/src/debug/yk-hello/1.0/yk_hello.c" 31))))
  (should (equal (yc-oops--parse-locations
                  '("kmalloc_noprof at include/linux/slab.h:878 (discriminator 2)"
                    " (inlined by) foo_probe at drivers/foo.c:42"))
                 '(("kmalloc_noprof" "include/linux/slab.h" 878)
                   ("foo_probe" "drivers/foo.c" 42))))
  (should-not (yc-oops--parse-locations '("dwc2_hsotg_irq at ??:?" "?? ??:0"))))

(ert-deftest yc-test-resolver-output ()
  (let* ((out "@@yc-frame 0 ok yk_hello_init 0000000000000000 .init.text 0000000000000070 40
@@yc-loc 0 yk_hello_init at /usr/src/debug/yk-hello/1.0/yk_hello.c:27
@@yc-modinfo 0 vermagic=6.12.85-v8 SMP preempt mod_unload modversions aarch64
@@yc-frame 1 nosym
@@yc-frame 2 ok do_one_initcall ffffffc080014d54 .text 00000000000001f8 ffffffc080014db4
@@yc-nodebug 2
@@yc-loc 2 do_one_initcall at ??:?
")
         (r (yc-oops--parse-output out 3)))
    (should (eq (plist-get (aref r 0) :status) 'ok))
    (should (= (plist-get (aref r 0) :address) #x40))
    (should (equal (plist-get (aref r 0) :locations)
                   '(("yk_hello_init" "/usr/src/debug/yk-hello/1.0/yk_hello.c" 27))))
    (should (string-prefix-p "6.12.85-v8" (plist-get (aref r 0) :vermagic)))
    (should (eq (plist-get (aref r 1) :status) 'nosym))
    ;; A 64-bit kernel address must survive as an exact integer.
    (should (= (plist-get (aref r 2) :address) #xffffffc080014db4))
    (should (plist-get (aref r 2) :nodebug))
    (should-not (plist-get (aref r 2) :locations))))

(ert-deftest yc-test-build-mismatch ()
  (yc-test--with-project
    (should-not (yc-oops--mismatch "t" "6.12.85-v8" '(:module (:name "vmlinux"))))
    (should (yc-oops--mismatch "t" "6.6.1" '(:module (:name "vmlinux"))))
    (should (string-match-p
             "dwc2 was built for 6.12.85-v8"
             (yc-oops--mismatch "t" "6.12.90-v8"
                                '(:module (:name "dwc2")
                                  :vermagic "6.12.85-v8 SMP preempt"))))
    (should-not (yc-oops--mismatch "t" nil '(:module (:name "vmlinux"))))))

(ert-deftest yc-test-disasm-buffer ()
  "Annotations leave the text; highlighting works by line and by address."
  (with-temp-buffer
    (insert (yc-test--fixture "objdump.txt"))
    (yc-disasm--clean)
    ;; Only the label and the instructions are left.
    (goto-char (point-min))
    (should-not (save-excursion (search-forward "yk_hello.c" nil t)))
    (should-not (save-excursion (search-forward "yk_hello_work():" nil t)))
    (should (looking-at-p "0000000000000000 <yk_hello_work.*>:\n   0:\t"))
    ;; Each line knows where it came from; the label has no line.
    (search-forward "  10:\t")
    (should (equal (yc-disasm--annotation-before-point)
                   '("/usr/src/debug/yk-hello/1.0/yk_hello.c" . 16)))
    (search-forward "  18:\t")
    (should (equal (yc-disasm--annotation-before-point)
                   '("/usr/src/debug/yk-hello/1.0/yk_hello.c" . 10)))
    (goto-char (point-min))
    (should-not (yc-disasm--annotation-before-point))
    ;; Line 16 owns two separate runs of instructions.
    (should (yc-disasm--highlight-source "/yk_hello.c" 16))
    (should (= 2 (cl-count-if (lambda (o) (overlay-get o 'yc-highlight))
                              (overlays-in (point-min) (point-max)))))
    (should-not (yc-disasm--highlight-source "/yk_hello.c" 999))
    (let ((pos (yc-disasm--highlight-address #x28)))
      (should pos)
      (goto-char pos)
      (should (looking-at-p "  28:\t94000000")))
    (should-not (yc-disasm--highlight-address #x1000))))

(ert-deftest yc-test-disasm-source-context ()
  "Source context is trimmed, and shown again when code returns to it."
  (with-temp-buffer
    (insert "\n0000000000001550 <rx_complete>:\n"
            "rx_complete():\n"
            "/k/u_ether.c:224\n"
            "\treturn retval;\n"
            "}\n"
            "\n"
            "/* Called when a request is done. */\n"
            "static void rx_complete(struct usb_ep *ep)\n"
            "{\n"
            "    1550:\td503201f \tnop\n"
            "/k/u_ether.c:264\n"
            "\n"
            "\t/*\n"
            "\t * Hand it up.\n"
            "\t */\n"
            "\tif (skb)\n"
            "\t\tskb->protocol = eth_type_trans(skb, dev->net);\n"
            "    16c0:\taa1503e0 \tmov\tx0, x21\n"
            "/k/u_ether.c:265\n"
            "\t\tdev->net->stats.rx_packets++;\n"
            "    16c4:\t94000000 \tbl\t0 <eth_type_trans>\n"
            "\t\t\t16c4: R_AARCH64_CALL26\teth_type_trans\n"
            "/k/u_ether.c:264 (discriminator 1)\n"
            "    16c8:\t790162a0 \tstrh\tw0, [x21, #176]\n"
            "/k/u_ether.c:264 (discriminator 2)\n"
            "    16cc:\t790162a0 \tstrh\tw0, [x21, #176]\n"
            "/k/other.c:9\n"
            "    16d0:\tf9400a61 \tldr\tx1, [x19, #16]\n")
    ;; By default only the instructions are left, each with its line.
    (let ((raw (buffer-string)))
      (yc-disasm--clean)
      (should (equal (buffer-string)
                     (concat
                      "0000000000001550 <rx_complete>:\n"
                      "    1550:\td503201f \tnop\n"
                      "    16c0:\taa1503e0 \tmov\tx0, x21\n"
                      "    16c4:\t94000000 \tbl\t0 <eth_type_trans>\n"
                      "\t\t\t16c4: R_AARCH64_CALL26\teth_type_trans\n"
                      "    16c8:\t790162a0 \tstrh\tw0, [x21, #176]\n"
                      "    16cc:\t790162a0 \tstrh\tw0, [x21, #176]\n"
                      "    16d0:\tf9400a61 \tldr\tx1, [x19, #16]\n")))
      (search-backward "16c0:")
      (should (equal (yc-disasm--annotation-before-point)
                     '("/k/u_ether.c" . 264)))
      (erase-buffer)
      (insert raw))
    (setq-local yc-disasm-show-source t)
    (yc-disasm--clean)
    (should (equal (buffer-string)
                   (concat
                    "0000000000001550 <rx_complete>:\n"
                    "static void rx_complete(struct usb_ep *ep)\n"
                    "{\n"
                    "    1550:\td503201f \tnop\n"
                    "\tif (skb)\n"
                    "\t\tskb->protocol = eth_type_trans(skb, dev->net);\n"
                    "    16c0:\taa1503e0 \tmov\tx0, x21\n"
                    "\t\tdev->net->stats.rx_packets++;\n"
                    "    16c4:\t94000000 \tbl\t0 <eth_type_trans>\n"
                    "\t\t\t16c4: R_AARCH64_CALL26\teth_type_trans\n"
                    "\t\tskb->protocol = eth_type_trans(skb, dev->net);\n"
                    "    16c8:\t790162a0 \tstrh\tw0, [x21, #176]\n"
                    "    16cc:\t790162a0 \tstrh\tw0, [x21, #176]\n"
                    "    16d0:\tf9400a61 \tldr\tx1, [x19, #16]\n")))
    ;; Source lines are told apart from instructions, and lead to the
    ;; source like them.
    (goto-char (point-min))
    (search-forward "if (skb)")
    (should (cl-some (lambda (o) (eq (overlay-get o 'face) 'yc-disasm-source))
                     (overlays-at (1- (point)))))
    (should (equal (yc-disasm--annotation-before-point) '("/k/u_ether.c" . 264)))
    (goto-char (point-max))
    (forward-line -1)
    (should (equal (yc-disasm--annotation-before-point) '("/k/other.c" . 9)))
    (should-not (overlays-at (point)))))

(ert-deftest yc-test-disasm-mode-keys ()
  "The mode's keys survive the keymap `asm-mode' installs after itself."
  (with-temp-buffer
    (yc-disasm-mode)
    (should (eq (key-binding (kbd "RET")) #'yc-disasm-goto-source))
    (should (eq (key-binding "p") #'yc-disasm-toggle-source))
    (should (eq (key-binding "g") #'yc-disasm-refresh))))

(ert-deftest yc-test-function-at-point ()
  (with-temp-buffer
    (insert "struct foo {\n\tint a;\n};\n\n"
            "static noinline int __init\nfoo_work(struct foo *f, void (*cb)(int))\n"
            "\t__releases(f->lock)\n{\n\tint i;\n\n\tcb(i);\n\treturn 0;\n}\n\n"
            "int after;\n")
    (c-mode)
    (goto-char (point-min))
    (search-forward "cb(i)")
    (should (equal (yc-disasm--function-at-point) "foo_work"))
    (goto-char (point-max))
    (should-not (yc-disasm--function-at-point))))

(ert-deftest yc-test-config-and-compatible-at-point ()
  (with-temp-buffer
    (insert "#if IS_ENABLED(CONFIG_USB_DWC2)\n"
            "\t{ .compatible = \"brcm,bcm2835-usb\", .data = x },\n"
            "\tpr_info(\"hello, world\");\n")
    (c-mode)
    (goto-char (point-min))
    (search-forward "USB_")
    (should (equal (yc-config-at-point) "CONFIG_USB_DWC2"))
    (search-forward "bcm2835")
    (should (equal (yc-compatible-at-point) "brcm,bcm2835-usb"))
    (search-forward "hello")
    (should-not (yc-compatible-at-point))))

(ert-deftest yc-test-sections ()
  (should (equal (yc--sections "noise\n@@yc-section a\n1\n2\n@@yc-section b\n@@yc-section end\n")
                 '(("a" . "1\n2\n") ("b" . "") ("end" . "")))))

(ert-deftest yc-test-cache-round-trip ()
  (yc-test--with-project
    (yc--cache-put "t" 'config '(("CONFIG_A" . "y")))
    (yc--forget "t")
    (should (equal (yc--cache-get "t" 'config) '(("CONFIG_A" . "y"))))))

(ert-deftest yc-test-empty-index-is-cached ()
  "An index that is legitimately empty is not rebuilt on every lookup."
  (yc-test--with-project
    (let ((runs 0))
      (cl-letf (((symbol-function 'yc--call)
                 (lambda (&rest _)
                   (cl-incf runs)
                   (cons 0 (concat "@@yc-section modules\n"
                                   "@@yc-section config\nCONFIG_A=y\n"
                                   "@@yc-section symvers\n"
                                   "@@yc-section aliases\n"
                                   "@@yc-section end\n")))))
        (should-not (yc-modules "t"))
        (should-not (yc-modules "t"))
        (should-not (yc--index "t" 'aliases))
        (should (= runs 1))
        ;; Also when it has to come back from disk.
        (remhash '("/tmp/yc-test-root/" . modules) yc--memory)
        (should-not (yc-modules "t"))
        (should (= runs 1))
        (should (eq (yc--cache-get "t" 'recipes 'missing) 'missing))))))

(ert-deftest yc-test-damaged-cache-is-rebuilt ()
  "A cache file cut short counts as missing, not as an empty index."
  (yc-test--with-project
    (yc--cache-put "t" 'modules '((:name "a")))
    (yc--forget "t")
    (dolist (text '("" "((:name \"a"))
      (with-temp-file (yc--cache-file "t" 'modules) (insert text))
      (should (eq (yc--cache-get "t" 'modules 'missing) 'missing))
      (should-not (yc--cache-p "t" 'modules)))
    ;; A stored nil is still a hit.
    (yc--cache-put "t" 'modules nil)
    (yc--forget "t")
    (should (yc--cache-p "t" 'modules))
    (should-not (yc--cache-get "t" 'modules 'missing))))

(ert-deftest yc-test-unbuilt-kernel-index-is-not-saved ()
  "Without a .config the empty indexes last for the session only."
  (yc-test--with-project
    (let ((runs 0))
      (cl-letf (((symbol-function 'yc--call)
                 (lambda (&rest _)
                   (cl-incf runs)
                   (cons 0 (concat "@@yc-section modules\n"
                                   "@@yc-section config\n"
                                   "@@yc-section symvers\n"
                                   "@@yc-section aliases\n"
                                   "@@yc-section end\n")))))
        (should-not (yc-modules "t"))
        (should-not (yc-modules "t"))
        (should (= runs 1))
        (should-not (file-exists-p (yc--cache-file "t" 'modules)))
        (remhash '("/tmp/yc-test-root/" . modules) yc--memory)
        (should-not (yc-modules "t"))
        (should (= runs 2))))))

(ert-deftest yc-test-failed-recipe-listing-is-not-cached ()
  "A bitbake-layers run that lists nothing is tried again next time."
  (yc-test--with-project
    (let ((runs 0)
          (output "@@yc-section recipes\n@@yc-error bitbake-layers failed\n"))
      (cl-letf (((symbol-function 'yc--call)
                 (lambda (&rest _) (cl-incf runs) (cons 0 output))))
        (should-not (yc-recipes "t"))
        (setq output "@@yc-section recipes\n@@yc-section appends\n\
@@yc-section end\n")
        (should-not (yc-recipes "t"))
        (should-not (yc--cache-p "t" 'recipes))
        (setq output "@@yc-section recipes\n  /l/foo_1.0.bb\n\
@@yc-section appends\n@@yc-section end\n")
        (should (equal (yc-recipes "t") '(("foo" ("/l/foo_1.0.bb")))))
        (should (equal (yc-recipes "t") '(("foo" ("/l/foo_1.0.bb")))))
        (should (= runs 3))))))

(ert-deftest yc-test-recipe-version-match ()
  "A recipe file's version must match whole components of the built one."
  (yc-test--with-project
    (yc--cache-put "t" 'recipes
                   '(("foo" ("/l/foo_1.1.bb") ("/l/foo_1.10.bb"))
                     ("bar" ("/l/bar_6.6.bb") ("/l/bar_6.1.bb"))))
    (should (equal (car (yc-nav--recipe "t" "foo" "1.10")) "/l/foo_1.10.bb"))
    (should (equal (car (yc-nav--recipe "t" "foo" "1.1")) "/l/foo_1.1.bb"))
    (should (equal (car (yc-nav--recipe "t" "bar" "6.1.38+git")) "/l/bar_6.1.bb"))
    ;; Nothing matches: the preferred (first) version.
    (should (equal (car (yc-nav--recipe "t" "bar" "5.15")) "/l/bar_6.6.bb"))
    ;; A letter suffix is another version; the longest match wins.
    (yc--cache-put "t" 'recipes
                   '(("foo" ("/l/foo_1.1.bb") ("/l/foo_1.1a.bb"))
                     ("bar" ("/l/bar_6.1.bb") ("/l/bar_6.1.38.bb"))))
    (should (equal (car (yc-nav--recipe "t" "foo" "1.1a-r0")) "/l/foo_1.1a.bb"))
    (should (equal (car (yc-nav--recipe "t" "foo" "1.1-r0")) "/l/foo_1.1.bb"))
    (should (equal (car (yc-nav--recipe "t" "bar" "6.1.38+git"))
                   "/l/bar_6.1.38.bb"))
    (should (equal (car (yc-nav--recipe "t" "bar" "6.1.40")) "/l/bar_6.1.bb"))))

(ert-deftest yc-test-embark-module-target ()
  "Only the bracketed module of a stack frame is a module target."
  (require 'yc-embark)
  (with-temp-buffer
    (insert "x = arr[idx] + 1;\n")
    (c-mode)
    (search-backward "idx")
    (should-not (yc-embark-target-module)))
  (with-temp-buffer
    (insert " dwc2_hsotg_irq+0x4c/0x120 [dwc2]\n"
            "Modules linked in: dwc2 roles [last unloaded: foo]\n"
            "unrelated [dwc2] text\n")
    (goto-char (point-min))
    (search-forward "[dw")
    (should (equal (cadr (yc-embark-target-module)) "dwc2"))
    (search-forward "roles")
    (should (equal (cadr (yc-embark-target-module)) "roles"))
    (search-forward "[dw")
    (should-not (yc-embark-target-module)))
  ;; dmesg with printk caller ids: the id is not a module.
  (with-temp-buffer
    (insert "[   12.345678][T12345] dwc2_hsotg_irq+0x4c/0x120 [dwc2]\n")
    (goto-char (point-min))
    (search-forward "[T12")
    (let ((yc-oops-mode t))
      (should-not (yc-embark-target-module)))
    (search-forward "[dw")
    (should (equal (cadr (yc-embark-target-module)) "dwc2"))))

(defvar personal-keybindings)

(ert-deftest yc-test-prefix-key ()
  "The guide finds the prefix key however it was bound."
  (let ((map (make-sparse-keymap))
        (old (current-global-map))
        (personal-keybindings nil))
    (unwind-protect
        (progn
          (use-global-map map)
          (should-not (yc-menu--prefix-key))
          ;; use-package :bind-keymap before the key is first used.
          (setq personal-keybindings
                `((("C-c K")
                   ,(lambda () (interactive)
                      (ignore 'yc-command-map 'yocto-companion))
                   nil)))
          (should (equal (yc-menu--prefix-key) "C-c K"))
          ;; Someone else's lambda that cannot be printed is skipped.
          (let ((loop (list 1)))
            (setcdr loop loop)
            (push `(("C-c Z") ,(lambda () (interactive) (ignore loop)) nil)
                  personal-keybindings)
            (should (equal (yc-menu--prefix-key) "C-c K")))
          (setq personal-keybindings nil)
          ;; ...and after: the keymap itself.
          (keymap-set map "C-c K" yc-command-map)
          (should (equal (yc-menu--prefix-key) "C-c K"))
          (keymap-set map "C-c K" 'yc-command-map)
          (should (equal (yc-menu--prefix-key) "C-c K")))
      (use-global-map old))))

;;;; Work directories and logs

(ert-deftest yc-test-parse-workdirs ()
  (let ((dirs (yc--parse-workdirs
               "/b/tmp/work/cortexa53-oe-linux/busybox/1.37.0/
/b/tmp/work/mach-oe-linux/linux-raspberrypi/6.12.85+git/
/b/tmp/work/aarch64-linux/busybox/1.37.0/
ls: noise\n")))
    (should (equal (mapcar #'car dirs) '("busybox" "linux-raspberrypi")))
    (should (equal (cdr (assoc "busybox" dirs))
                   '("/b/tmp/work/cortexa53-oe-linux/busybox/1.37.0"
                     "/b/tmp/work/aarch64-linux/busybox/1.37.0")))))

(ert-deftest yc-test-context-recipe ()
  (let ((buffer-file-name "/l/meta-x/recipes-kernel/linux/linux-raspberrypi_%.bbappend"))
    (should (equal (yc-nav--context-recipe) "linux-raspberrypi")))
  (let ((buffer-file-name "/l/meta/recipes-core/busybox/busybox_1.37.0.bb"))
    (should (equal (yc-nav--context-recipe) "busybox")))
  (let ((buffer-file-name "/l/meta-x/recipes-x/hello/hello.bb"))
    (should (equal (yc-nav--context-recipe) "hello")))
  (let ((buffer-file-name nil)
        (default-directory "/b/tmp/work/mach-oe-linux/yk-hello/1.0/temp/"))
    (should (equal (yc-nav--context-recipe) "yk-hello")))
  (let ((buffer-file-name "/home/me/notes.txt"))
    (should-not (yc-nav--context-recipe))))

(ert-deftest yc-test-task-logs ()
  (should (equal (yc-nav--parse-task-logs
                  "@@yc-section logs\nlog.do_compile\nlog.do_configure\n\
@@yc-section dirs\n/w/sources/busybox-1.37.0/\n@@yc-section end\n")
                 '(("log.do_compile" "log.do_configure")
                   "/w/sources/busybox-1.37.0")))
  ;; No temp directory at all: the script prints nothing.
  (should-not (yc-nav--parse-task-logs "")))

(ert-deftest yc-test-log-filename ()
  (let ((default-directory "/ssh:host:/w/temp/"))
    (should (equal (yc-nav--log-filename "/w/src/a.c") "/ssh:host:/w/src/a.c"))
    (should (equal (yc-nav--log-filename "src/a.c") "src/a.c"))
    (should (equal (yc-nav--log-filename "/ssh:host:/w/a.c") "/ssh:host:/w/a.c")))
  (let ((default-directory "/tmp/"))
    (should (equal (yc-nav--log-filename "/w/src/a.c") "/w/src/a.c"))))

(ert-deftest yc-test-view-keeps-its-project ()
  "A buffer drawn for a project acts on that project."
  (let ((yc-projects '(("a" :root "/ssh:hosta:/build/a/")
                       ("b" :root "/ssh:hostb:/build/b/")))
        (yc--registry '(:current "b" :projects nil))
        (default-directory "/tmp/"))
    (should (equal (yc-current-project t) "b"))
    (with-temp-buffer
      (yc-view-mode)
      (setq yc-view-project "a")
      (should (equal (yc-current-project t) "a"))
      ;; A removed project falls back to the current one.
      (setq yc-view-project "gone")
      (should (equal (yc-current-project t) "b")))))

(ert-deftest yc-test-sources-not-from-root ()
  "A file:// name is looked up along FILESPATH only."
  (skip-unless (and (executable-find "bash") (file-exists-p "/tmp")))
  (let* ((dir (make-temp-file "yc-test-files" t))
         (run (lambda (names path)
                (with-temp-buffer
                  (call-process "bash" nil t nil "-c"
                                (yc-recipe--sources-script names path))
                  (yc-recipe--parse-sources (buffer-string))))))
    (unwind-protect
        (progn
          (should-not (string-match-p "^FP=\"\\$FP\":"
                                      (yc-recipe--sources-script '("a") dir)))
          ;; No directory of FILESPATH has a tmp.
          (should-not (funcall run '("tmp") (concat "/nonexistent:" dir)))
          (should-not (funcall run '("tmp") (concat ":" dir "::")))
          (make-directory (expand-file-name "tmp" dir))
          (should (equal (funcall run '("tmp") (concat "/nonexistent:" dir))
                         `(("tmp" ,(concat dir "/tmp"))))))
      (delete-directory dir t))))

(ert-deftest yc-test-context-recipe-needs-a-build ()
  "A bitbake work directory suggests its recipe."
  (cl-flet ((in (dir) (let ((buffer-file-name nil) (default-directory dir))
                        (yc-nav--context-recipe))))
    (let ((yc-projects nil)
          (yc--registry '(:projects nil)))
      (should-not (in "/home/me/work/proj/src/lib/"))
      (should-not (in "/ssh:host:/home/me/work/proj/src/lib/"))
      (should (equal (in "/b/tmp-glibc/work/all-oe-linux/hello/1.0/git/")
                     "hello"))
      (should (equal (in "/ssh:host:/b/tmp/work/all-oe-linux/hello/1.0/")
                     "hello")))
    ;; A project's TMPDIR is recognised under any name.
    (let ((yc-projects '(("t" :root "/tmp/yc-test-root/"
                          :vars (("TMPDIR" . "/scratch/out")))))
          (yc--registry '(:projects nil)))
      (should (equal (in "/scratch/out/work/all-oe-linux/hello/1.0/temp/")
                     "hello"))
      (should-not (in "/scratch/other/work/all-oe-linux/hello/1.0/temp/")))))

(ert-deftest yc-test-async-callback-error-is-reported ()
  "An error in a callback is shown as a message."
  (skip-unless (executable-find yc-remote-shell))
  (let ((yc-projects `(("t" :root ,temporary-file-directory)))
        (yc--registry '(:projects nil))
        (inhibit-message t)
        messages)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (when format-string
                   (push (apply #'format format-string args) messages)))))
      (let ((proc (yc--async "t" "echo hi"
                             (lambda (_rc out)
                               (user-error "Cannot use %s" (string-trim out))))))
        (while (process-live-p proc) (accept-process-output proc 0.1))
        (accept-process-output nil 0.1)))
    (should (member "Cannot use hi" messages))))

(ert-deftest yc-test-pkgdata-dir-is-discovered ()
  (should (member "PKGDATA_DIR" yc--variables))
  (yc-test--with-project
    (should (string-match-p "^VARS=.*PKGDATA_DIR$" (yc--discovery-script "t")))))

;;;; Menu and guide

(ert-deftest yc-test-current-project-no-prompt ()
  (let ((yc-projects nil)
        (yc--registry '(:projects nil))
        (default-directory "/tmp/"))
    (should-not (yc-current-project t))
    (should-error (yc-current-project) :type 'user-error))
  (yc-test--with-project
    (let ((yc--registry '(:projects nil)))
      (should (equal (yc-current-project t) "t")))))

(ert-deftest yc-test-menu-header ()
  "The header is drawn from the cache alone, in every state."
  (let ((yc-menu--project nil) (yc-menu--at-point nil))
    (should (string-match-p "No project yet" (yc-menu--header))))
  (yc-test--with-project
    (let ((yc-menu--project "t")
          (yc-menu--at-point '("config option" . "CONFIG_USB_DWC2")))
      (let ((header (yc-menu--header)))
        (should (string-match-p "raspberrypi0-2w-64" header))
        (should (string-match-p "linux-raspberrypi 6\\.12\\.85-v8" header))
        (should (string-match-p "At point: config option CONFIG_USB_DWC2"
                                header)))
      ;; Tools: nothing was found by the fixture's discovery.
      (should (yc-menu--missing "pahole"))
      (should (string-match-p "no pahole"
                              (yc-menu--describe "Struct layout" "pahole")))
      (yc--cache-put "t" 'config '(("CONFIG_DEBUG_INFO" . "y")))
      (should (eq (yc-menu--debug-info "t") 'yes))
      (yc--cache-put "t" 'config '(("CONFIG_DEBUG_INFO_NONE" . "y")))
      (should (eq (yc-menu--debug-info "t") 'no)))
    ;; Before discovery the header says so instead of discovering.
    (remhash '("/tmp/yc-test-root/" . vars) yc--memory)
    (let ((yc-menu--project "t") (yc-menu--at-point nil))
      (should (string-match-p "Not discovered yet" (yc-menu--header))))))

(ert-deftest yc-test-menu-at-point ()
  (with-temp-buffer
    (insert "[ 1.0] pc : dwc2_hsotg_irq+0x4c/0x6a0 [dwc2]\nCONFIG_FOO=y\n")
    (goto-char 20)
    (should (equal (yc-menu--at-point)
                   '("stack frame" . "dwc2_hsotg_irq+0x4c/0x6a0 [dwc2]")))
    (forward-line 1)
    (should (equal (yc-menu--at-point) '("config option" . "CONFIG_FOO")))))

(ert-deftest yc-test-menu-commands-exist ()
  "Every command in the menu and the command map is defined or autoloaded."
  (dolist (suffix (transient-suffixes 'yc-menu))
    (should (fboundp (oref suffix command))))
  (map-keymap (lambda (_key command) (should (fboundp command)))
              yc-command-map))

(ert-deftest yc-test-guide-renders ()
  (yc-test--with-project
    (let ((yc--registry '(:projects nil)))
      (save-window-excursion
        (yc-guide)
        (with-current-buffer "*yc-guide*"
          (should (derived-mode-p 'yc-guide-mode))
          (should (string-match-p "\\[ok\\] Project t" (buffer-string)))
          (should (string-match-p "Decode a crash" (buffer-string)))
          ;; Steps are buttons that run the command.
          (goto-char (point-min))
          (search-forward "yc-oops-decode-region")
          (should (button-at (1- (point)))))
        (kill-buffer "*yc-guide*")))))

;;;; Recipes as bitbake sees them

(defconst yc-test--layers "/workdir/builds/bitbake-builds/rpi02w/layers")

(defmacro yc-test--with-env (&rest body)
  "Run BODY with `buffer' bound to the environment in the fixture."
  (declare (indent 0))
  `(with-temp-buffer
     (insert (yc-recipe--env-clean
              (concat "Loading cache...done.\nNOTE: noise\n"
                      (yc-test--fixture "bitbake-e-recipe.txt"))
              "openssh"))
     (yc-recipe--env-index)
     (let ((buffer (current-buffer)))
       ,@body)))

(ert-deftest yc-test-env-clean ()
  ;; What bitbake prints before the environment is dropped.
  (should (string-prefix-p "#\n# INCLUDE HISTORY:"
                           (yc-recipe--env-clean
                            "Loading cache...\n#\n# INCLUDE HISTORY:\n#\n" "x")))
  ;; No environment: the error bitbake gave is what the user sees.
  (let ((err (should-error
              (yc-recipe--env-clean
               "Parsing recipes...done.\nERROR: Nothing PROVIDES 'nope'\n\
Summary: There was 1 ERROR message\n" "nope")
              :type 'user-error)))
    (should (string-match-p "Nothing PROVIDES 'nope'" (cadr err))))
  (should-error (yc-recipe--env-clean "@@yc-error no bitbake environment\n" "x")
                :type 'user-error))

(ert-deftest yc-test-env-values ()
  (yc-test--with-env
    (should (equal (yc-recipe--get buffer "PN") "openssh"))
    (should (equal (yc-recipe--get buffer "SYSTEMD_AUTO_ENABLE") "enable"))
    ;; A name with an override in it is a variable of its own.
    (should (equal (yc-recipe--get buffer "SYSTEMD_SERVICE:openssh-sshd")
                   "sshd.socket "))
    (should (string-prefix-p "https://ftp.openbsd.org/"
                             (yc-recipe--get buffer "SRC_URI")))
    (should-not (yc-recipe--get buffer "NO_SUCH_VARIABLE"))
    (should (member "rpi" (yc-recipe--overrides buffer)))
    (should (member "pn-openssh" (yc-recipe--overrides buffer)))))

(ert-deftest yc-test-env-multi-line-value ()
  "A value with newlines is written over several lines; quotes are escaped."
  (with-temp-buffer
    (insert "#\n# INCLUDE HISTORY:\n#\n# $A [1 operations]\n#   set /x.conf:1\n\
#     \"one\"\nA=\"one \\\ntwo \\\"quoted\\\" \\\nthree\"\n#\n# $B\n#   set /x.conf:2\n\
#     \"b\"\nB=\"b\"\n# $GONE [1 operations]\n#   set /x.conf:3\n#     \"None\"\n")
    (yc-recipe--env-index)
    (should (equal (yc-recipe--get (current-buffer) "A")
                   "one\ntwo \"quoted\"\nthree"))
    (should (equal (yc-recipe--get (current-buffer) "B") "b"))
    ;; A history with no assignment after it: the variable ended up unset.
    (should-not (yc-recipe--get (current-buffer) "GONE"))
    (should (yc-recipe--history (current-buffer) "GONE"))))

(ert-deftest yc-test-env-history ()
  (yc-test--with-env
    (let* ((history (yc-recipe--history buffer "SRC_URI"))
           (ops (plist-get history :ops))
           (recipe (cl-find-if (lambda (o)
                                 (and (string-suffix-p "openssh_10.3p1.bb"
                                                       (plist-get o :file))
                                      (null (plist-get o :flag))))
                               ops)))
      (should (= (length ops) 5))
      (should (equal (plist-get (car ops) :op) "append"))
      (should (equal (plist-get (car ops) :flag) "vardepsexclude"))
      (should (= (plist-get (car ops) :line) 734))
      (should (equal (plist-get recipe :op) "set"))
      (should (= (plist-get recipe :line) 27))
      ;; Quotes around the values are bitbake's, not part of them.
      (should (string-prefix-p "https://" (plist-get recipe :value)))
      (should (string-match-p "\\${PV}" (plist-get history :pre))))
    (let ((ops (plist-get (yc-recipe--history buffer "DEFAULT_TEST_SUITES")
                          :ops)))
      (should (equal (mapcar (lambda (o) (plist-get o :op)) ops)
                     '(":remove[rpi]" ":append[rpi]" ":append[rpi]"
                       ":remove[rpi]" "override[pn-meta-oe-ptest-image]:set")))
      (should (equal (plist-get (car ops) :value) "parselogs")))
    ;; bitbake's own bookkeeping has a function name after the location.
    (let ((rename (car (last (plist-get
                              (yc-recipe--history
                               buffer "SYSTEMD_SERVICE:openssh-sshd")
                              :ops)))))
      (should (string-prefix-p "rename from" (plist-get rename :op)))
      (should (equal (plist-get rename :file) "data.py"))
      (should (equal (plist-get rename :func) "expandKeys")))
    (should-not (yc-recipe--history buffer "NO_SUCH_VARIABLE"))))

(ert-deftest yc-test-override-note ()
  (let ((overrides '("linux" "rpi" "pn-openssh"))
        (packages '("openssh" "openssh-sshd")))
    (should-not (yc-recipe--override-note "rpi" overrides packages))
    (should (equal (yc-recipe--override-note "openssh-sshd" overrides packages)
                   "package-specific"))
    (should (string-prefix-p "NOT ACTIVE"
                             (yc-recipe--override-note "pn-meta-oe-ptest-image"
                                                       overrides packages)))))

(ert-deftest yc-test-env-functions ()
  (yc-test--with-env
    (should (equal (mapcar #'car (yc-recipe--functions buffer))
                   '("check_git_config" "do_package_qa_setscene")))
    (let ((shell (yc-recipe--function-body buffer "check_git_config"))
          (python (yc-recipe--function-body buffer "do_package_qa_setscene")))
      (should (string-prefix-p "check_git_config() {" (car shell)))
      (should (string-suffix-p "}" (car shell)))
      (should-not (nth 1 shell))
      (should (equal (nth 2 shell)
                     (cons (concat yc-test--layers "/openembedded-core/meta/\
classes-global/utils.bbclass")
                           362)))
      (should (nth 1 python))
      (should-not (nth 2 python)))
    (should-not (yc-recipe--function-body buffer "do_nothing"))))

(ert-deftest yc-test-config-files ()
  "The include history tells configuration from the recipe's own files."
  (yc-test--with-env
    (let ((config (yc-recipe--config-files buffer)))
      (should (gethash (concat yc-test--layers
                               "/openembedded-core/meta/conf/layer.conf")
                       config))
      (should (gethash (concat yc-test--layers "/openembedded-core/meta/\
classes-global/sanity.bbclass")
                       config))
      (should-not (gethash (concat yc-test--layers "/openembedded-core/meta/\
classes-recipe/systemd.bbclass")
                           config)))))

(ert-deftest yc-test-task-regexp ()
  (let ((regexp (yc-recipe--task-regexp "do_install"))
        (case-fold-search nil))
    ;; grep -E and Emacs disagree on escaping; translate the few
    ;; constructs the regexp uses.
    (setq regexp (replace-regexp-in-string
                  "\\\\\\([()\\[]\\)\\|\\([()|]\\)"
                  (lambda (m) (if (match-beginning 1)
                                  (if (equal (match-string 1 m) "[") "\\["
                                    (match-string 1 m))
                                (concat "\\" m)))
                  regexp t t))
    (dolist (line '("do_install() {" "do_install () {"
                    "do_install:append() {" "do_install:append:rpi () {"
                    "fakeroot do_install:prepend() {" "python do_install() {"
                    "autotools_do_install() {" "do_install[dirs] = \"${B}\""
                    "addtask install after do_compile"
                    "addtask do_install after do_compile"
                    "deltask do_install"
                    "EXPORT_FUNCTIONS do_configure do_compile do_install"))
      (should (string-match-p regexp line)))
    (dolist (line '("do_install_ptest() {" "  do_install() {"
                    "addtask install_ptest" "# do_install() {"
                    "do_installer() {"))
      (should-not (string-match-p regexp line)))))

(ert-deftest yc-test-piece ()
  (should (equal (yc-recipe--piece "do_install() {" "do_install")
                 '("definition")))
  (should (equal (yc-recipe--piece "do_install:append() {" "do_install")
                 '("append")))
  (should (equal (yc-recipe--piece "do_install:append:rpi () {" "do_install")
                 '("append" "rpi")))
  (should (equal (yc-recipe--piece "do_install:class-native() {" "do_install")
                 '("override" "class-native")))
  (should (equal (yc-recipe--piece "fakeroot python do_install:prepend() {"
                                   "do_install")
                 '("prepend")))
  (should (equal (yc-recipe--piece "autotools_do_install() {" "do_install")
                 '("autotools class")))
  (should (equal (yc-recipe--piece "do_install[dirs] = \"${B}\"" "do_install")
                 '("flag [dirs]")))
  (should (equal (yc-recipe--piece "addtask install after do_compile"
                                   "do_install")
                 '("addtask")))
  (should (equal (yc-recipe--piece "EXPORT_FUNCTIONS do_compile do_install"
                                   "do_install")
                 '("export"))))

(ert-deftest yc-test-src-uri ()
  (should (equal (yc-recipe--src-uri
                  "https://example.org/a-1.0.tar.gz  file://sshd_config \n\
 file://fix.patch;apply=no git://example.org/r.git;branch=main")
                 '(("https://example.org/a-1.0.tar.gz" nil)
                   ("file://sshd_config" "sshd_config")
                   ("file://fix.patch;apply=no" "fix.patch")
                   ("git://example.org/r.git;branch=main" nil))))
  (should-not (yc-recipe--src-uri nil)))

(ert-deftest yc-test-parse-sources ()
  ;; The first copy along FILESPATH is the one unpacked; the rest it shadows.
  (should (equal (yc-recipe--parse-sources
                  "sshd_config\t/l/meta-mine/files/sshd_config\n\
sshd_config\t/l/core/openssh/sshd_config\ninit\t/l/core/openssh/init\n\
sshd_config\t/l/core/openssh/sshd_config\n")
                 '(("sshd_config" "/l/meta-mine/files/sshd_config"
                    "/l/core/openssh/sshd_config")
                   ("init" "/l/core/openssh/init")))))

(ert-deftest yc-test-scripts-keep-lines-short ()
  "No line of a generated script may outgrow a terminal's input buffer."
  (let* ((files (cl-loop for i below 900
                         collect (format "%s/meta-%d/recipes/some/file-%d.bb"
                                         yc-test--layers i i)))
         (longest (lambda (script)
                    (apply #'max (mapcar #'length (split-string script "\n"))))))
    (should (< (funcall longest (yc--q-lines files)) 200))
    (should (< (funcall longest
                        (yc-recipe--sources-script
                         '("a" "b") (string-join files ":")))
               200))))

(ert-deftest yc-test-variable-at-point ()
  (with-temp-buffer
    (insert "SRC_URI:append = \" file://x ${WORKDIR}/y\"\ndo_install() {\n")
    (goto-char 3)
    (should (equal (yc-variable-at-point) "SRC_URI"))
    (search-forward "${WOR")
    (should (equal (yc-variable-at-point) "WORKDIR"))
    ;; Lower case is a task, a shell word or an override, not a variable.
    (search-forward "do_inst")
    (should-not (yc-variable-at-point))))

;;;; Layers

(ert-deftest yc-test-parse-layers ()
  (let ((layers (yc--parse-layers
                 (yc-test--fixture "show-layers.txt")
                 (concat yc-test--layers "/meta-ssh-hardening \
/workdir/meta-ssh-hardening\n"
                         yc-test--layers "/meta-raspberrypi "
                         yc-test--layers "/meta-raspberrypi\n"))))
    (should (= (length layers) 4))
    (should (equal (car layers)
                   (list "core"
                         (concat yc-test--layers "/openembedded-core/meta")
                         5 nil)))
    ;; A layer that is a symlink is known by its real path too.
    (should (equal (nth 3 (assoc "meta-ssh-hardening" layers))
                   "/workdir/meta-ssh-hardening"))
    (should-not (nth 3 (assoc "raspberrypi" layers)))))

(ert-deftest yc-test-layer-outside-the-build ()
  "A layer listed relative to TOPDIR owns the files Emacs visits in it."
  (yc-test--with-project
    (yc--cache-put "t" 'layers
                   (yc--parse-layers
                    "meta-out  /b/build/../../src/meta-out  7\n"
                    "/b/build/../../src/meta-out /data/meta-out\n"))
    (should (equal (yc--cache-get "t" 'layers)
                   '(("meta-out" "/src/meta-out" 7 "/data/meta-out"))))
    (dolist (file '("/src/meta-out/recipes-x/x.bb"
                    "/data/meta-out/recipes-x/x.bb"
                    "/b/build/../../src/meta-out/recipes-x/x.bb"))
      (should (equal (car (yc-layer-of "t" file)) "meta-out"))
      (should (equal (yc-short-path "t" file) "recipes-x/x.bb")))
    (let ((default-directory "/src/meta-out/recipes-x/"))
      (should (equal (yc--buffer-project) "t")))))

(ert-deftest yc-test-layers-follow-show-layers ()
  "The layers are the ones show-layers lists in the current session."
  (yc-test--with-project
    (let ((checks 0) (listings 0)
          (layers "core  /l/core  5\n"))
      (cl-letf (((symbol-function 'yc--call)
                 (lambda (_project script)
                   (let ((recipes (string-search "show-recipes" script)))
                     (if recipes (cl-incf listings) (cl-incf checks))
                     (cons 0 (concat "@@yc-section layers\n" layers
                                     "@@yc-section realpaths\n"
                                     (and recipes
                                          "@@yc-section recipes\n\
  /l/foo_1.0.bb\n@@yc-section appends\n")
                                     "@@yc-section end\n"))))))
        (should (equal (mapcar #'car (yc-layers "t")) '("core")))
        (should (equal (list checks listings) '(0 1)))
        ;; A new session with the same layers keeps the recipe index.
        (yc--forget "t")
        (should (equal (mapcar #'car (yc-layers "t")) '("core")))
        (yc-layers "t")
        (should (equal (list checks listings) '(1 1)))
        (setq layers (concat layers "meta-out  /src/f1/f2/meta-out  7\n"))
        (yc--forget "t")
        (should (equal (mapcar #'car (yc-layers "t")) '("core" "meta-out")))
        (should (equal (list checks listings) '(2 2)))))))

(ert-deftest yc-test-layers-are-kept-without-recipes ()
  "The layers show-layers lists are saved when show-recipes fails."
  (yc-test--with-project
    (cl-letf (((symbol-function 'yc--call)
               (lambda (&rest _)
                 (cons 0 "@@yc-section layers\nmeta-out  /src/meta-out  7\n\
@@yc-section realpaths\n@@yc-section recipes\n\
@@yc-error bitbake-layers failed\n"))))
      (should (equal (yc-layers "t") '(("meta-out" "/src/meta-out" 7 nil))))
      (should-not (yc--cache-p "t" 'recipes)))))

(ert-deftest yc-test-parse-overlayed ()
  (should (equal (yc--parse-overlayed
                  "Loading cache...done.\n=== Overlayed recipes ===\n\
update-bundle:\n  meta-rauc-update     1.0\n  meta-rauc-raspberrypi 1.0\n")
                 '(("update-bundle" ("meta-rauc-update" "1.0")
                    ("meta-rauc-raspberrypi" "1.0")))))
  (should-not (yc--parse-overlayed "=== Overlayed recipes ===\n")))

(ert-deftest yc-test-layer-of ()
  (yc-test--with-project
    (yc--cache-put "t" 'layers
                   (yc--parse-layers
                    (yc-test--fixture "show-layers.txt")
                    (concat yc-test--layers "/meta-ssh-hardening \
/workdir/meta-ssh-hardening\n")))
    (let ((via-link (concat yc-test--layers "/meta-ssh-hardening/recipes-\
connectivity/openssh/openssh_%.bbappend"))
          (real "/workdir/meta-ssh-hardening/recipes-connectivity/openssh/\
openssh_%.bbappend"))
      (should (equal (car (yc-layer-of "t" via-link)) "meta-ssh-hardening"))
      (should (equal (car (yc-layer-of "t" real)) "meta-ssh-hardening"))
      (should (equal (yc-short-path "t" via-link)
                     "recipes-connectivity/openssh/openssh_%.bbappend"))
      (should (equal (yc-short-path "t" real)
                     "recipes-connectivity/openssh/openssh_%.bbappend"))
      (should-not (yc-layer-of "t" "/somewhere/else/x.bb"))
      ;; A buffer in a layer belongs to the project, also by the real path.
      (let ((default-directory "/workdir/meta-ssh-hardening/recipes-x/"))
        (should (equal (yc--buffer-project) "t")))
      (let ((default-directory "/home/me/notes/"))
        (should-not (yc--buffer-project))))))

(ert-deftest yc-test-context-recipe-names ()
  (cl-flet ((in (file) (let ((buffer-file-name file)) (yc-nav--context-recipe))))
    (should (equal (in "/l/meta/recipes-core/busybox/busybox_1.37.0.bb")
                   "busybox"))
    (should (equal (in "/l/meta-x/recipes/openssh/openssh_%.bbappend")
                   "openssh"))
    (should (equal (in "/l/meta-x/recipes/datum-hostname/datum-hostname.bb")
                   "datum-hostname"))
    (should (equal (in "/b/tmp/work/all-oe-linux/datum-hostname/1.0/temp/\
log.do_install")
                   "datum-hostname"))))

;;;; Images

(defun yc-test--image-index ()
  (append '(:image "datum-image" :workdir "/b/tmp/work/m/datum-image/1.0")
          (yc-image--parse (yc-test--fixture "image-index.txt"))))

(defmacro yc-test--with-image (&rest body)
  "Run BODY with `index' and `tables' bound to the image in the fixture."
  (declare (indent 0))
  `(yc-test--with-project
     (let* ((index (yc-test--image-index))
            (tables (yc-image--tables "t" index)))
       (ignore tables)
       ,@body)))

(ert-deftest yc-test-image-list ()
  (should (equal (yc-image--parse-list
                  "/b/tmp/work/mach-oe-linux/datum-image/1.0/rootfs\n\
/b/tmp/work/mach-oe-linux/core-image-minimal/1.0/rootfs/\n")
                 '(("datum-image" . "/b/tmp/work/mach-oe-linux/datum-image/1.0")
                   ("core-image-minimal"
                    . "/b/tmp/work/mach-oe-linux/core-image-minimal/1.0")))))

(ert-deftest yc-test-image-parse ()
  (let* ((index (yc-test--image-index))
         (get (lambda (name) (cdr (assoc name (plist-get index :packages)))))
         (hostname (funcall get "datum-hostname"))
         (libc (funcall get "libc6")))
    (should (= (length (plist-get index :packages)) 9))
    (should (equal (plist-get index :roots)
                   '("packagegroup-core-boot" "packagegroup-datum-base"
                     "run-postinsts")))
    (should (equal (plist-get hostname :pn) "datum-hostname"))
    (should (equal (plist-get hostname :version) "1.0-r0"))
    (should (equal (plist-get hostname :rdepends)
                   '("device-identity-persist" "openssl-bin")))
    (should (member "/usr/lib/systemd/system/datum-hostname.service"
                    (plist-get hostname :files)))
    ;; The script is stored on one line with its newlines escaped.
    (should (string-prefix-p "#!/bin/sh\nset -e\n"
                             (plist-get hostname :postinst)))
    (should (string-match-p "OPTS=\"--root=\\$D\""
                            (plist-get hostname :postinst)))
    ;; glibc is installed under the name libc6.
    (should (equal (plist-get libc :pn) "glibc"))
    (should (equal (plist-get libc :pkg) "glibc"))
    ;; Version constraints are not part of a name.
    (should (equal (plist-get libc :rprovides)
                   '("eglibc" "rtld(GNU_HASH)" "glibc")))
    ;; Paths are absolute; a symlink carries its target.
    (should (equal (assoc "/etc/issue" (plist-get index :rootfs))
                   '("/etc/issue" . "/run/issue")))
    (should (equal (assoc "/usr/sbin/datum-hostname" (plist-get index :rootfs))
                   '("/usr/sbin/datum-hostname")))
    ;; Cut-off output is not an index.
    (should-not (yc-image--parse "@@yc-section manifest\na b c\n"))))

(ert-deftest yc-test-image-names ()
  (should (equal (yc-image--names "openssl-conf glibc (>= 2.43+git0) libssl (>= 3)")
                 '("openssl-conf" "glibc" "libssl")))
  (should-not (yc-image--names "   ")))

(ert-deftest yc-test-image-tables ()
  (yc-test--with-image
    (let ((owner (plist-get tables :owner))
          (resolve (plist-get tables :resolve)))
      (should (equal (gethash "/usr/sbin/datum-hostname" owner)
                     "datum-hostname"))
      (should-not (gethash "/etc/systemd/system/sysinit.target.wants/\
datum-hostname.service"
                           owner))
      ;; A dependency on glibc, or on something glibc provides, is on libc6.
      (should (equal (gethash "glibc" resolve) "libc6"))
      (should (equal (gethash "eglibc" resolve) "libc6"))
      (should (equal (gethash "libc6" resolve) "libc6"))
      (should-not (gethash "not-installed" resolve))
      (should (equal (gethash "datum-hostname" (plist-get tables :needed-by))
                     '(("packagegroup-datum-base" . depends))))
      (should (assoc "busybox" (gethash "libc6"
                                        (plist-get tables :needed-by)))))))

(ert-deftest yc-test-image-chains ()
  (yc-test--with-image
    (should (equal (yc-image--chains index tables "datum-hostname")
                   '((("packagegroup-datum-base" . root)
                      ("datum-hostname" . depends)))))
    ;; Through a renamed package, by the shortest way from each root.
    (should (equal (yc-image--chains index tables "libc6")
                   '((("packagegroup-core-boot" . root)
                      ("busybox" . depends)
                      ("libc6" . depends))
                     (("packagegroup-datum-base" . root)
                      ("datum-hostname" . depends)
                      ("openssl-bin" . depends)
                      ("libc6" . depends)))))
    ;; Something the image asks for directly.
    (should (equal (yc-image--chains index tables "packagegroup-core-boot")
                   '((("packagegroup-core-boot" . root)))))
    ;; Installed, but nothing recorded leads to it.
    (should-not (yc-image--chains index tables "wpa-supplicant"))))

(ert-deftest yc-test-image-join ()
  (should (equal (yc-image--join "/etc/systemd/system/" "../../../usr/lib/x")
                 "/usr/lib/x"))
  (should (equal (yc-image--join "/etc/" "./issue") "/etc/issue")))

(ert-deftest yc-test-unit-list ()
  (let ((units (yc-unit--list (yc-test--image-index))))
    (should (member "datum-hostname.service" units))
    (should (member "wpa_supplicant@.service" units))
    ;; An alias is a unit name too; a drop-in and a preset are not.
    (should (member "dbus-fi.w1.wpa_supplicant1.service" units))
    (should-not (member "10-data-conf.conf" units))
    (should-not (member "98-datum-hostname.preset" units))))

(ert-deftest yc-test-unit-state ()
  (let* ((index (yc-test--image-index))
         (hostname (yc-unit--state index "datum-hostname.service"))
         (instance (yc-unit--state index "wpa_supplicant@wlan0.service"))
         (plain (yc-unit--state index "wpa_supplicant.service"))
         (masked (yc-unit--state index "systemd-time-wait-sync.service")))
    (should (equal (plist-get hostname :files)
                   '(("/usr/lib/systemd/system/datum-hostname.service"))))
    (should (equal (plist-get hostname :wanted)
                   '(("/etc/systemd/system/sysinit.target.wants/\
datum-hostname.service"
                      "wants" "sysinit.target"))))
    (should-not (plist-get hostname :masked))
    (should (equal (yc-unit--summary index "datum-hostname.service")
                   "enabled: sysinit.target"))
    ;; An instance is defined by its template and extended by drop-ins.
    (should (equal (plist-get instance :template) "wpa_supplicant@.service"))
    (should (equal (plist-get instance :files)
                   '(("/usr/lib/systemd/system/wpa_supplicant@.service"))))
    (should (equal (plist-get instance :dropins)
                   '("/etc/systemd/system/wpa_supplicant@wlan0.service.d/\
10-data-conf.conf")))
    (should (equal (nth 2 (car (plist-get instance :wanted)))
                   "multi-user.target"))
    ;; The instance's drop-in and symlink are not the plain unit's.
    (should-not (plist-get plain :dropins))
    (should (= (length (plist-get plain :wanted)) 1))
    (should (equal (plist-get plain :aliases)
                   '("/etc/systemd/system/dbus-fi.w1.wpa_supplicant1.service")))
    ;; A link to /dev/null hides the real unit.
    (should (equal (plist-get masked :masked)
                   "/etc/systemd/system/systemd-time-wait-sync.service"))
    (should (equal (plist-get masked :files)
                   '(("/usr/lib/systemd/system/systemd-time-wait-sync.service"))))
    (should (equal (yc-unit--summary index "systemd-time-wait-sync.service")
                   "masked"))))

(ert-deftest yc-test-unit-at-point ()
  (with-temp-buffer
    (insert "After=datum-hostname.service sshd@.service\nExecStart=/usr/sbin/x\n")
    (goto-char 10)
    (should (equal (yc-unit-at-point) "datum-hostname.service"))
    (search-forward "sshd")
    (should (equal (yc-unit-at-point) "sshd@.service"))
    (search-forward "/usr")
    (should-not (yc-unit-at-point))))

(ert-deftest yc-test-unit-texts ()
  (should (equal (yc-unit--texts "@@yc-file /a.service\n[Unit]\nX=1\n\n\
@@yc-file /a.service.d/b.conf\n[Service]\n\n")
                 '(("/a.service" . "[Unit]\nX=1")
                   ("/a.service.d/b.conf" . "[Service]")))))

(ert-deftest yc-test-package-view-renders ()
  "The package view draws from the index alone."
  (yc-test--with-image
    (yc--cache-put "t" 'current-image "datum-image")
    (yc--cache-put "t" (yc-image--kind "datum-image") index)
    (puthash '("/tmp/yc-test-root/" . images)
             '(("datum-image" . "/b/tmp/work/m/datum-image/1.0"))
             yc--memory)
    (let ((yc--registry '(:projects nil)))
      (save-window-excursion
        (yc-package-info "glibc")
        (with-current-buffer "*yc-package*"
          (should (derived-mode-p 'yc-view-mode))
          (should (equal yc-view-recipe "glibc"))
          (let ((text (buffer-string)))
            (should (string-match-p "^libc6 2\\.43" text))
            (should (string-match-p "packaged as glibc" text))
            (should (string-match-p
                     "packagegroup-core-boot -> busybox -> libc6" text))
            (should (string-match-p "^Needed directly by" text)))
          ;; Names are buttons.
          (goto-char (point-min))
          (search-forward "packagegroup-core-boot")
          (should (button-at (1- (point)))))
        (kill-buffer "*yc-package*"))
      (should (yc-image-installed-p "t" "glibc"))
      (should-not (yc-image-installed-p "t" "strace")))))

;;;; Recipe files

(ert-deftest yc-test-bb-thing-at-point ()
  (with-temp-buffer
    (insert "inherit systemd update-rc.d\n"
            "require recipes-kernel/linux/linux-${PV}.inc\n"
            "SRC_URI += \"file://sshd_config;subdir=x \\\n"
            "            file://0001-fix.patch\"\n"
            "RDEPENDS:${PN} = \"openssl-bin\"\n"
            "do_install:append() {\n"
            "    install -m 0644 ${UNPACKDIR}/a ${D}/b\n"
            "}\n")
    (set-syntax-table (let ((table (make-syntax-table)))
                        (modify-syntax-entry ?_ "_" table)
                        (modify-syntax-entry ?- "_" table)
                        (modify-syntax-entry ?. "_" table)
                        table))
    (cl-flet ((at (string &optional offset)
                (goto-char (point-min))
                (search-forward string)
                (goto-char (+ (match-beginning 0) (or offset 0)))
                (yc-bb--thing-at-point)))
      (should (equal (at "systemd" 2) '(class . "systemd")))
      (should (equal (at "update-rc.d" 3) '(class . "update-rc.d")))
      ;; Anywhere on a require line means the file it names.
      (should (equal (at "require" 1)
                     '(file . "recipes-kernel/linux/linux-${PV}.inc")))
      (should (equal (at "linux-${PV}" 8)
                     '(file . "recipes-kernel/linux/linux-${PV}.inc")))
      (should (equal (at "file://sshd_config" 9) '(source . "sshd_config")))
      (should (equal (at "0001-fix" 2) '(source . "0001-fix.patch")))
      (should (equal (at "SRC_URI" 1) '(variable . "SRC_URI")))
      (should (equal (at "RDEPENDS" 1) '(variable . "RDEPENDS")))
      (should (equal (at "${PN}" 2) '(variable . "PN")))
      (should (equal (at "openssl-bin" 2) '(name . "openssl-bin")))
      (should (equal (at "do_install" 2) '(task . "do_install")))
      (should (equal (at "UNPACKDIR" 2) '(variable . "UNPACKDIR"))))))

(ert-deftest yc-test-bb-classify ()
  (should (equal (yc-bb--classify "SRC_URI") '(variable . "SRC_URI")))
  (should (equal (yc-bb--classify "do_compile") '(task . "do_compile")))
  (should (equal (yc-bb--classify "busybox") '(name . "busybox")))
  ;; What was found at point says what it is.
  (should (equal (yc-bb--classify (propertize "systemd" 'yc-kind 'class))
                 '(class . "systemd"))))

(ert-deftest yc-test-bb-glob ()
  (should (equal (yc-bb--glob "/l/meta/linux-${PV}.inc") "/l/meta/linux-*.inc"))
  (should (equal (yc-bb--glob "/l/my layer/x.inc") "/l/my\\ layer/x.inc")))

(ert-deftest yc-test-completion-table ()
  "A completion table reports its metadata and completes its collection."
  (let ((table (yc--completion-table '("alpha" "beta") 'category 'yc-recipe)))
    (should (eq (completion-metadata-get (completion-metadata "" table nil)
                                         'category)
                'yc-recipe))
    (should (equal (all-completions "a" table) '("alpha")))))

(ert-deftest yc-test-existing-files ()
  "Of the patterns given, the files that exist are returned in order."
  (skip-unless (executable-find "bash"))
  (let* ((dir (make-temp-file "yc-test-files" t))
         (file (lambda (name) (expand-file-name name dir))))
    (unwind-protect
        (cl-letf (((symbol-function 'yc--call)
                   (lambda (_project script)
                     (with-temp-buffer
                       (cons (call-process "bash" nil t nil "-c" script)
                             (buffer-string))))))
          (dolist (name '("a.inc" "b c.inc"))
            (write-region "" nil (funcall file name) nil 'silent))
          (should (equal (yc--existing-files
                          "t" (list (yc--q (funcall file "b c.inc"))
                                    (yc--q (funcall file "missing"))
                                    (concat (yc--q dir) "/a*")))
                         (list (funcall file "b c.inc")
                               (funcall file "a.inc")))))
      (delete-directory dir t))))

(provide 'yc-test)
;;; yc-test.el ends here
