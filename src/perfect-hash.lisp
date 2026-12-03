;;; SPDX-FileCopyrightText: © 2023 m-creations GmbH
;;; SPDX-License-Identifier: AGPL-3.0-or-later

(in-package #:perfect-hash)

(deftype u64 () '(unsigned-byte 64))
(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(define-condition duplicate-key (error)
  ((key :initarg :key :reader duplicate-key-key))
  (:report (lambda (c s)
             (format s "duplicate key in perfect hash input: ~s"
                     (duplicate-key-key c)))))

(defun %key-octets (key)
  (etypecase key
    (string (sb-ext:string-to-octets key :external-format :utf-8))
    ((array (unsigned-byte 8)) (coerce key 'octets))
    ((integer 0)
     (let* ((len (max 1 (ceiling (integer-length key) 8)))
            (out (make-array len :element-type '(unsigned-byte 8))))
       (loop for i below len
             do (setf (aref out i) (ldb (byte 8 (* 8 i)) key)))
       out))))

(declaim (inline %mix %hash %fnv-byte))

(defun %mix (h)
  (declare (type u64 h) (optimize speed))
  (let ((h (logand #xffffffffffffffff
                   (* (logxor h (ash h -33)) #xff51afd7ed558ccd))))
    (let ((h (logand #xffffffffffffffff
                     (* (logxor h (ash h -33)) #xc4ceb9fe1a85ec53))))
      (logxor h (ash h -33)))))

(defconstant +state-mask+ (1- (ash 1 53)))

(deftype hstate () '(unsigned-byte 53))

(defun %fnv-byte (h b)
  (declare (type hstate h) (type (unsigned-byte 8) b)
           (optimize speed (safety 0)))
  (let ((h2 (logand (+ (* h 257) b 1) +state-mask+)))
    (declare (type hstate h2))
    (logxor h2 (ash h2 -21))))

(defun %hash (octets seed)
  (declare (type octets octets) (type u64 seed) (optimize speed))
  (let ((h (logand (%mix (logxor seed #xcbf29ce484222325))
                   +state-mask+)))
    (declare (type hstate h))
    (loop for b across octets
          do (setf h (%fnv-byte h b)))
    (%mix h)))

(defmacro %string-hash-body (key accessor)
  `(let ((h (logand (%mix (logxor seed #xcbf29ce484222325))
                    +state-mask+)))
     (declare (type hstate h))
     (loop for i of-type fixnum below (length ,key)
           for code of-type (unsigned-byte 21)
             = (char-code (,accessor ,key i))
           do (cond
                ((< code #x80)
                 (setf h (%fnv-byte h code)))
                ((< code #x800)
                 (setf h (%fnv-byte h (logior #xc0 (ash code -6))))
                 (setf h (%fnv-byte h (logior #x80 (logand code #x3f)))))
                ((< code #x10000)
                 (setf h (%fnv-byte h (logior #xe0 (ash code -12))))
                 (setf h (%fnv-byte h (logior #x80 (logand (ash code -6) #x3f))))
                 (setf h (%fnv-byte h (logior #x80 (logand code #x3f)))))
                (t
                 (setf h (%fnv-byte h (logior #xf0 (ash code -18))))
                 (setf h (%fnv-byte h (logior #x80 (logand (ash code -12) #x3f))))
                 (setf h (%fnv-byte h (logior #x80 (logand (ash code -6) #x3f))))
                 (setf h (%fnv-byte h (logior #x80 (logand code #x3f)))))))
     (%mix h)))

(defun %hash-simple-string (key seed)
  (declare (type simple-string key) (type u64 seed)
           (optimize speed (safety 0)))
  (%string-hash-body key schar))

(defun %hash-key (key seed)
  (declare (type u64 seed) (optimize speed))
  (etypecase key
    ((simple-array (unsigned-byte 8) (*)) (%hash key seed))
    (simple-string (%hash-simple-string key seed))
    (string
     (let ((h (logand (%mix (logxor seed #xcbf29ce484222325))
                      +state-mask+)))
       (declare (type hstate h))
       (loop for ch across key
             for code of-type (unsigned-byte 21) = (char-code ch)
             do (cond
                  ((< code #x80)
                   (setf h (%fnv-byte h code)))
                  ((< code #x800)
                   (setf h (%fnv-byte h (logior #xc0 (ash code -6))))
                   (setf h (%fnv-byte h (logior #x80 (logand code #x3f)))))
                  ((< code #x10000)
                   (setf h (%fnv-byte h (logior #xe0 (ash code -12))))
                   (setf h (%fnv-byte h (logior #x80 (logand (ash code -6) #x3f))))
                   (setf h (%fnv-byte h (logior #x80 (logand code #x3f)))))
                  (t
                   (setf h (%fnv-byte h (logior #xf0 (ash code -18))))
                   (setf h (%fnv-byte h (logior #x80 (logand (ash code -12) #x3f))))
                   (setf h (%fnv-byte h (logior #x80 (logand (ash code -6) #x3f))))
                   (setf h (%fnv-byte h (logior #x80 (logand code #x3f)))))))
       (%mix h)))
    ((integer 0)
     (let ((h (logand (%mix (logxor seed #xcbf29ce484222325))
                      +state-mask+))
           (len (max 1 (ceiling (integer-length key) 8))))
       (declare (type hstate h))
       (loop for i below len
             do (setf h (%fnv-byte h (ldb (byte 8 (* 8 i)) key))))
       (%mix h)))
    (vector (%hash (coerce key 'octets) seed))))

(defstruct (phash (:constructor %make-phash))
  (count 0 :type fixnum :read-only t)
  (bucket-count 0 :type fixnum :read-only t)
  (seeds nil :type (simple-array (unsigned-byte 32) (*)) :read-only t)
  (digests nil :type (or null (simple-array u64 (*))) :read-only t))

(defparameter *keys-per-bucket* 4)

(defun build (keys &key (verify t))
  (let* ((key-octets (map 'vector #'%key-octets keys))
         (n (length key-octets)))
    (when (zerop n)
      (return-from build
        (%make-phash :count 0 :bucket-count 1
                     :seeds (make-array 1 :element-type '(unsigned-byte 32)
                                          :initial-element 0)
                     :digests (when verify
                                (make-array 0 :element-type 'u64)))))
    (let* ((m (max 1 (ceiling n *keys-per-bucket*)))
           (buckets (make-array m :initial-element '()))
           (digests (make-array n :element-type 'u64))
           (seeds (make-array m :element-type '(unsigned-byte 32)
                                :initial-element 0))
           (occupied (make-array n :element-type 'bit
                                   :initial-element 0))
           (dupcheck (make-hash-table :test #'equalp :size n)))
      (loop for octets across key-octets
            for i from 0
            do (let ((d (%hash octets 0)))
                 (when (gethash octets dupcheck)
                   (error 'duplicate-key :key (elt keys i)))
                 (setf (gethash octets dupcheck) t)
                 (push (cons octets d)
                       (aref buckets (mod d m)))))
      (let ((order (sort (loop for b below m
                               when (aref buckets b) collect b)
                         #'> :key (lambda (b)
                                    (length (aref buckets b))))))
        (dolist (b order)
          (let ((entries (aref buckets b)))
            (loop for seed of-type u64 from 1
                  do (when (> seed #xffffffff)
                       (error "displacement search exhausted - ~
                               pathological or colliding key set"))
                     (let ((slots '()))
                       (when (loop for (octets . nil) in entries
                                   for slot = (mod (%hash octets seed) n)
                                   always (and (zerop (aref occupied slot))
                                               (not (member slot slots)))
                                   do (push slot slots))
                         (loop for (octets . digest) in entries
                               for slot = (mod (%hash octets seed) n)
                               do (setf (aref occupied slot) 1
                                        (aref digests slot) digest))
                         (setf (aref seeds b) seed)
                         (return))))))
        (%make-phash :count n :bucket-count m :seeds seeds
                     :digests (when verify digests))))))

(defun lookup (phash key)
  (declare (optimize speed))
  (let ((n (phash-count phash)))
    (when (zerop n)
      (return-from lookup nil))
    (let* ((d (%hash-key key 0))
           (seed (aref (phash-seeds phash)
                       (mod d (phash-bucket-count phash))))
           (slot (mod (%hash-key key seed) n))
           (digests (phash-digests phash)))
      (if (and digests (/= (aref digests slot) d))
          nil
          slot))))
