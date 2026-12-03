;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(defpackage #:perfect-hash
  (:use #:cl)
  (:export #:build
           #:lookup
           #:phash
           #:phash-p
           #:phash-count
           #:duplicate-key))
