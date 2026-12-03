;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defsystem "perfect-hash"
  :description "Minimal perfect hashing (CHD, hash-and-displace):
maps a static key set bijectively onto 0..n-1. Built at load time,
immutable, lock-free for concurrent readers."
  :author "m-creations GmbH"
  :licence "AGPL-3.0-or-later"
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "perfect-hash"))
  :in-order-to ((test-op (test-op "perfect-hash/test"))))

(defsystem "perfect-hash/test"
  :description "Test suite for perfect-hash."
  :depends-on ("perfect-hash" "hu.dwim.stefil")
  :pathname "test"
  :serial t
  :components ((:file "package")
               (:file "main"))
  :perform (test-op (op c)
             (uiop:symbol-call '#:perfect-hash/test '#:run-tests)))
