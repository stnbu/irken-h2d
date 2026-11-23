;; -*- Mode: Irken -*-

;; JPEG XL.  browsers show these themselves now (Chrome 155, Firefox
;;  157, Safari), HDR and all, so the viewer gets the file as it is.  the
;;  thumbnails are made by libjxl (photos/jxlthumb.c), as JPEG XL images
;;  in the same color space: HDR, for an HDR image.
;;
;; a JPEG XL file is a bare codestream (FF 0A ...), or a container of
;;  ISOBMFF-style boxes ("JXL ", ftyp, jxlc or jxlp: the codestream, in
;;  one or in parts; Exif, often brotli-compressed in a brob box; jbrd
;;  for a recompressed JPEG...).  the codestream starts with a header
;;  whose size and orientation we read here: a recompressed JPEG whose
;;  orientation tag was stale (see jpeg/stale-orientation?) has it in the
;;  codestream too, and browsers apply it.  so, as for JPEGs: the stale
;;  orientation is set to 1 as the file is sent.

(require-ffi 'jxlthumb)

;; where the codestream starts: (:tuple offset length).
(define (jxl/codestream path)
  (let ((head (read-head path 16)))
    (cond ((and (>= (string-length head) 2) (= (bytes/u8 head 0) #xff) (= (bytes/u8 head 1) #x0a))
           (:tuple 0 -1))
          ((and (= (string-length head) 16) (string=? (substring head 4 12) "JXL \x0d\x0a\x87\x0a"))
           ;; the boxes, by their headers: the first jxlc or jxlp.  (jxlp
           ;;  starts with a 4-byte index.)
           (let loop ((off 12) (n 0))
             (when (> n 64) (raise (:Exif/Bad "no codestream")))
             (let ((h (read-at path 16 off)))
               (when (< (string-length h) 8) (raise (:Exif/Bad "no codestream")))
               (let ((size0 (bytes/be32 h 0))
                     (type (substring h 4 8))
                     ((size hdr) (cond ((= size0 1) (:tuple (bytes/be64 h 8) 16))
                                       ((= size0 0) (:tuple -1 8))
                                       (else (:tuple size0 8)))))
                 (cond ((string=? type "jxlc") (:tuple (+ off hdr) (if (< size 0) -1 (- size hdr))))
                       ((string=? type "jxlp") (:tuple (+ off hdr 4) (if (< size 0) -1 (- size hdr 4))))
                       ((< size hdr) (raise (:Exif/Bad "no codestream")))
                       (else (loop (+ off size) (+ n 1))))))))
          (else (raise (:Exif/Bad "not JPEG XL"))))))

;; the codestream's header: the image's size (as stored, before
;;  orientation), its orientation, and the file offset (in bits) of the
;;  3 bits holding orientation - 1, or -1 if they aren't there (the
;;  orientation is 1).  (ISO/IEC 18181-1: SizeHeader, then ImageMetadata.)
(define (jxl/header path)
  (match (jxl/codestream path) with
    (:tuple start length)
    -> (let ((s (read-at path (if (< length 0) 64 (min length 64)) start))
             (pos 16)) ;; (after FF 0A)
         ;; n bits, least significant first.
         (define (bits n)
           (let loop ((i 0) (v 0))
             (if (= i n)
                 v
                 (let ((bit (logand (>> (bytes/u8 s (>> pos 3)) (logand pos 7)) 1)))
                   (set! pos (+ pos 1))
                   (loop (+ i 1) (logior v (<< bit i)))))))
         ;; U32(BitsOffset(9,1), BitsOffset(13,1), BitsOffset(18,1), BitsOffset(30,1))
         (define (dimension)
           (let ((sel (bits 2)))
             (cond ((= sel 0) (+ 1 (bits 9)))
                   ((= sel 1) (+ 1 (bits 13)))
                   ((= sel 2) (+ 1 (bits 18)))
                   (else (+ 1 (bits 30))))))
         (when (not (and (>= (string-length s) 2) (= (bytes/u8 s 0) #xff) (= (bytes/u8 s 1) #x0a)))
           (raise (:Exif/Bad "no codestream signature")))
         (let ((small (= 1 (bits 1)))
               (ysize (if small (* 8 (+ 1 (bits 5))) (dimension)))
               (ratio (bits 3))
               (xsize (cond ((= ratio 0) (if small (* 8 (+ 1 (bits 5))) (dimension)))
                            ((= ratio 1) ysize)
                            ((= ratio 2) (/ (* ysize 12) 10))
                            ((= ratio 3) (/ (* ysize 4) 3))
                            ((= ratio 4) (/ (* ysize 3) 2))
                            ((= ratio 5) (/ (* ysize 16) 9))
                            ((= ratio 6) (/ (* ysize 5) 4))
                            (else (* ysize 2))))
               (all-default (= 1 (bits 1)))
               (extra-fields (if all-default #f (= 1 (bits 1)))))
           (if extra-fields
               (let ((at (+ (* 8 start) pos)))
                 {xsize=xsize ysize=ysize orientation=(+ 1 (bits 3)) orientation-at=at})
               {xsize=xsize ysize=ysize orientation=1 orientation-at=-1})))))

;; the bytes that set the 3 bits at file bit offset <at> to 0: (:tuple
;;  offset bytes), for send-patched-file.
(define (jxl/orientation-fix path at)
  (let ((byte (>> at 3))
        (old (read-at path 2 byte))
        (shift (logand at 7))
        (mask (<< 7 shift)) ;; the 3 bits, perhaps across two bytes
        (b0 (logand (bytes/u8 old 0) (logxor #xff (logand mask #xff))))
        (b1 (logand (bytes/u8 old 1) (logxor #xff (>> mask 8)))))
    (:tuple byte (string-append (bytes/u8->string b0) (bytes/u8->string b1)))))

;; the Exif box, if any (from libjxl, which decompresses brob boxes).
(define (jxl/exif-data path)
  (let ((buf (make-string 262144))
        (n (jxlthumb/jx_exif (cstring path) (%string->cref #f buf) (string-length buf))))
    (if (and (> n 8) (<= n (string-length buf)))
        (maybe:yes (substring buf 0 n))
        (maybe:no))))

;; what /x/ reports: the EXIF (from the Exif box: 4 bytes of offset to
;;  the TIFF header, then that), with the size as shown and the
;;  orientation from the codestream, and whether it's stale.
(define (jxl/read-exif path)
  (try
   (let ((hd (jxl/header path))
         (exif (match (jxl/exif-data path) with
                 (maybe:yes data)
                 -> (try (exif/parse data (+ 4 (bytes/be32 data 0))) except (:Exif/Bad _) -> (exif/empty))
                 (maybe:no) -> (exif/empty)))
         ;; EXIF's PixelX/YDimension describe the image as stored: if the
         ;;  codestream's is the other way round, its orientation is stale.
         (stale (and (>= hd.orientation 5) (>= hd.orientation-at 0)
                     (> exif.width 0) (> exif.height 0) (not (= exif.width exif.height))
                     (not (eq? (> exif.width exif.height) (> hd.xsize hd.ysize))))))
     (set! exif.orientation hd.orientation)
     (set! exif.stale stale)
     (set! exif.orientation-fix (if stale (maybe:yes (jxl/orientation-fix path hd.orientation-at)) (maybe:no)))
     (if (and (>= hd.orientation 5) (not stale))
         (begin (set! exif.width hd.ysize) (set! exif.height hd.xsize))
         (begin (set! exif.width hd.xsize) (set! exif.height hd.ysize)))
     (maybe:yes exif))
   except
   (:Exif/Bad _) -> (maybe:no)
   (:OSError _) -> (maybe:no)))

;; a JPEG XL thumbnail, a chunk at a time (see photos/jpegscale.scm).
;;  <keep-orientation>: ignore the codestream's (it's stale).
(define (jxl/thumbnail path target keep-orientation)
  (let ((h (jxlthumb/jx_open (cstring path) target (if keep-orientation 1 0))))
    (if (cref-null? h)
        (maybe:no)
        (let loop ()
          (let ((r (jxlthumb/jx_step h)))
            (cond ((= r 1)
                   (timeq/sleep 0)
                   (loop))
                  ((= r 0)
                   (let ((size (jxlthumb/jx_size h))
                         (data (make-string size)))
                     (jxlthumb/jx_copy h (%string->cref #f data))
                     (jxlthumb/jx_close h)
                     (maybe:yes data)))
                  (else
                   (let ((msg (jxlthumb/jx_error h)))
                     (debugf "jxl/thumbnail " path ": " (%cref->string #f msg (libc/strlen msg)) "\n"))
                   (jxlthumb/jx_close h)
                   (maybe:no))))))))
