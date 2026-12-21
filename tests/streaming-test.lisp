(in-package #:compression-protocol/tests)

;;; A decoding stream hands each flushed block to STREAM-READ-AVAILABLE and
;;; LISTEN before the sender sends the next (http-protocol#47). The paced
;;; source signals WOULD-BLOCK on any read past what it has released.

(defun %paced-events-through (algorithm decoder-algorithm)
  "Decode ALGORITHM's flushed chunks one released chunk at a time with a
   DECODER-ALGORITHM stream. Check each event and LISTEN on the way."
  (let* ((source (compression-protocol/testing:make-paced-source
                  (compression-protocol/testing:flushed-chunks algorithm)))
         (stream (make-decompressing-stream source :algorithm decoder-algorithm))
         (events compression-protocol/testing:*paced-events*))
    (loop for event in events
          for n from 1
          do (ok (equalp (compression-protocol/testing:read-available-octets stream)
                         event)
                 (format nil "~(~A~) event ~D before the next block" algorithm n))
             (ok (not (listen stream)) "LISTEN is false while the sender pauses")
             (compression-protocol/testing:release-chunk source)
             (when (< n (length events))
               (ok (listen stream) "LISTEN is true once the next block is there")))
    (ok (zerop (length (compression-protocol/testing:read-available-octets stream)))
        "0 octets at the end")))

(deftest chipz-streams-decode-each-flushed-block
  (testing "gzip" (%paced-events-through :gzip :gzip))
  (testing "zlib" (%paced-events-through :zlib :zlib))
  (testing "raw deflate" (%paced-events-through :deflate :deflate)))

(deftest read-sequence-still-fills-or-ends
  (let* ((chunks (compression-protocol/testing:flushed-chunks :gzip))
         (source (compression-protocol/testing:make-paced-source chunks))
         (stream (make-decompressing-stream source :algorithm :gzip))
         (first-event (first compression-protocol/testing:*paced-events*))
         (buffer (make-array (1+ (length first-event))
                             :element-type '(unsigned-byte 8))))
    (ok (signals (read-sequence buffer stream)
                 'compression-protocol/testing:would-block)
        "a full READ-SEQUENCE still waits for the whole buffer")))

(deftest read-available-on-plain-streams
  (testing "a paced plain source: first octet, then what LISTEN reports"
    (let ((source (compression-protocol/testing:make-paced-source
                   (list (coerce #(1 2 3) '(simple-array (unsigned-byte 8) (*)))
                         (coerce #(4 5) '(simple-array (unsigned-byte 8) (*)))))))
      (ok (equalp (compression-protocol/testing:read-available-octets source) #(1 2 3)))
      (ok (signals (compression-protocol/testing:read-available-octets source)
                   'compression-protocol/testing:would-block))
      (compression-protocol/testing:release-chunk source)
      (ok (equalp (compression-protocol/testing:read-available-octets source) #(4 5)))
      (ok (zerop (length (compression-protocol/testing:read-available-octets source))))))
  (testing "an octet vector stream fills a short buffer and reports LISTEN"
    (let ((s (buffer-protocol:make-octet-input-stream
              (coerce #(9 8 7) '(simple-array (unsigned-byte 8) (*))))))
      (ok (listen s))
      (ok (equalp (compression-protocol/testing:read-available-octets s :size 2) #(9 8)))
      (ok (listen s))
      (ok (equalp (compression-protocol/testing:read-available-octets s) #(7)))
      (ok (not (listen s)))
      (ok (zerop (length (compression-protocol/testing:read-available-octets s))))))
  (testing "a regular file is read with READ-SEQUENCE"
    (let ((path (merge-pathnames (format nil "cp-ra-~D.bin" (random 1000000))
                                 (uiop:temporary-directory))))
      (unwind-protect
           (progn
             (with-open-file (o path :direction :output :element-type '(unsigned-byte 8))
               (write-sequence (make-array 5000 :element-type '(unsigned-byte 8)
                                                :initial-element 7)
                               o))
             (with-open-file (i path :element-type '(unsigned-byte 8))
               (ok (= 4096 (length (compression-protocol/testing:read-available-octets i))))))
        (delete-file path)))))
