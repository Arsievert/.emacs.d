;;; yc-test.el --- Tests for yocto-companion  -*- lexical-binding: t -*-

;;; Commentary:

;; ERT tests for the parts that do not need a remote: the parsers, the
;; debug-path rewriting and the frame matcher.  The fixtures were
;; captured from a real build (raspberrypi0-2w-64, kernel 6.12, Yocto
;; "wrynose") and trimmed.
;;
;;   emacs --batch -Q -L .. -l yc-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'yocto-companion)
(require 'yc-disasm)
(require 'yc-oops)
(require 'yc-nav)
(require 'yc-menu)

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
    (should (equal (yc-nav--buffer-compatibles) '("brcm,bcm2835-usb")))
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

(provide 'yc-test)
;;; yc-test.el ends here
