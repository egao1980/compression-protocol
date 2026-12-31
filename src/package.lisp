(defpackage #:compression-protocol
  (:use #:cl)
  (:nicknames #:stack-compression)
  (:export #:compression-error
           #:crc32
           #:stream-read-available
           #:octets-ready-p
           #:unsupported-algorithm
           #:compression-limit-exceeded
           #:compression-limit-exceeded-limit
           #:compression-error-message
           #:compression-error-algorithm
           #:compression-error-cause
           #:archive-error
           #:tar-name-error
           #:tar-name-error-name
           #:tar-name-error-reason

           #:*compression-backend*

           #:compress
           #:decompress
           #:make-compressing-stream
           #:make-decompressing-stream
           #:compress-using-algorithm
           #:decompress-using-algorithm
           #:make-compressing-stream-using-algorithm
           #:make-decompressing-stream-using-algorithm

           #:archive
           #:archive-format
           #:archive-entry
           #:archive-entry-p
           #:archive-entry-name
           #:archive-entry-directory-p
           #:archive-entry-method
           #:archive-entry-crc
           #:archive-entry-compressed-size
           #:archive-entry-uncompressed-size
           #:archive-entry-dos-date
           #:archive-entry-dos-time
           #:archive-entry-date

           #:open-archive
           #:close-archive
           #:archive-entries
           #:read-entry
           #:write-entry
           #:write-archive-bytes
           #:ensure-octets
           #:trailing-data
           #:trailing-data-warning
           #:trailing-data-error
           #:trailing-data-algorithm
           #:trailing-data-offset
           #:trailing-data-count
           #:+trailing-data-count-limit+
           #:signal-trailing-data
           #:archive-entry-mode
           #:map-archive-stream
           #:do-archive-stream
           #:archive-entry-type
           #:archive-entry-link-name
           #:skip-entry
           #:ar-name-error
           #:ar-name-error-name
           #:ar-name-error-reason))

(in-package #:compression-protocol)
