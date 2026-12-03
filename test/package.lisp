;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:perfect-hash/test
  (:use #:cl #:hu.dwim.stefil)
  (:export #:run-tests))

(in-package #:perfect-hash/test)

(defsuite* (perfect-hash-tests :in root-suite))

(defun run-tests ()
  (let ((result (perfect-hash-tests)))
    (unless (zerop (length (hu.dwim.stefil::failure-descriptions-of
                            result)))
      (error "perfect-hash test suite failed: ~a" result))
    result))
