;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:perfect-hash/test)

(in-suite perfect-hash-tests)

(defun permutation-p (phash keys)
  (let* ((n (length keys))
         (seen (make-array n :element-type 'bit :initial-element 0)))
    (loop for key in keys
          for index = (perfect-hash:lookup phash key)
          always (and (integerp index) (< -1 index n)
                      (zerop (aref seen index)))
          do (setf (aref seen index) 1))))

(deftest test-basic-bijection ()
  (let* ((keys (list "http://loinc.org|8867-4" "8302-2" "" "a" "ab"
                     "http://snomed.info/sct|44054006"))
         (ph (perfect-hash:build keys)))
    (is (= (length keys) (perfect-hash:phash-count ph)))
    (is (permutation-p ph keys))))

(deftest test-edge-cases ()
  (let ((ph (perfect-hash:build '())))
    (is (zerop (perfect-hash:phash-count ph)))
    (is (null (perfect-hash:lookup ph "anything"))))
  (let ((ph (perfect-hash:build '("only"))))
    (is (eql 0 (perfect-hash:lookup ph "only")))
    (is (null (perfect-hash:lookup ph "other"))))
  (signals perfect-hash:duplicate-key
    (perfect-hash:build '("dup" "x" "dup"))))

(deftest test-key-types ()
  (let* ((keys (list "string-key"
                     (sb-ext:string-to-octets "octet-key")
                     0 7 123456789012345678901234567890))
         (ph (perfect-hash:build keys)))
    (is (permutation-p ph keys))
    (signals perfect-hash:duplicate-key
      (perfect-hash:build
       (list "same" (sb-ext:string-to-octets "same"))))))

(deftest test-large-random ()
  (let* ((state (sb-ext:seed-random-state 421))
         (keys (loop repeat 100000
                     collect (format nil "key-~36r-~36r"
                                     (random (expt 2 60) state)
                                     (random (expt 2 60) state))))
         (keys (remove-duplicates keys :test #'equal))
         (ph (perfect-hash:build keys)))
    (is (permutation-p ph keys))
    (is (loop repeat 10000
              for probe = (format nil "absent-~36r"
                                  (random (expt 2 60) state))
              always (null (perfect-hash:lookup ph probe))))))

(deftest test-unverified-build ()
  (let* ((keys (list "a" "b" "c"))
         (ph (perfect-hash:build keys :verify nil)))
    (is (permutation-p ph keys))
    (is (integerp (perfect-hash:lookup ph "not-a-member")))))

(deftest test-snomed-scale-build ()
  (let* ((n 350000)
         (keys (loop for i below n collect (+ 100000000 (* 7 i))))
         (start (get-internal-real-time))
         (ph (perfect-hash:build keys))
         (elapsed (/ (- (get-internal-real-time) start)
                     internal-time-units-per-second)))
    (format t "~&;; snomed-scale build: ~d keys in ~,2fs~%" n elapsed)
    (is (< elapsed 30))
    (is (permutation-p ph keys))))

(deftest test-hash-key-octet-agreement ()
  (dolist (key (list "plain" "ümläut-ß" "汉字" "emoji-🔥" 0 255 65536
                     123456789012345678901234567890))
    (dolist (seed '(0 1 42 #xdeadbeef))
      (is (= (perfect-hash::%hash-key key seed)
             (perfect-hash::%hash (perfect-hash::%key-octets key)
                                  seed))))))
