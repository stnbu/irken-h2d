;; -*- Mode: Irken -*-

;; "Ultra HDR" JPEGs (Pixel phones, and Android generally): an SDR JPEG
;;  with a gain map, a second small JPEG after it, found through the MPF
;;  segment (CIPA DC-007 Multi-Picture Format).  the gain map's own XMP
;;  says how to apply it (the hdrgm: namespace).  browsers that know
;;  about gain maps (Chrome) show the image in HDR as it is; the
;;  thumbnail is made HDR here, as a JPEG XL image (photos/gainmap.c).

;; the segments of a JPEG, up to its SOS: (list {marker body length}),
;;  where body is the offset of the segment's contents (after its
;;  length).  and whether they all fit in <s>.
(define (jpeg/segments s)
  (let ((len (string-length s))
        (segs (list:nil)))
    (if (not (and (>= len 4) (= (bytes/u8 s 0) #xff) (= (bytes/u8 s 1) #xd8)))
        (:tuple (list:nil) #t)
        (let loop ((pos 2))
          (cond ((> (+ pos 4) len) (:tuple (reverse segs) #f))
                ((not (= (bytes/u8 s pos) #xff)) (:tuple (reverse segs) #t))
                ((= (bytes/u8 s (+ pos 1)) #xff) (loop (+ pos 1)))
                ((member? (bytes/u8 s (+ pos 1)) '(#xda #xd9) =) (:tuple (reverse segs) #t))
                (else
                 (let ((m (bytes/u8 s (+ pos 1)))
                       (seglen (bytes/be16 s (+ pos 2))))
                   (if (> (+ pos 2 seglen) len)
                       (:tuple (reverse segs) #f)
                       (begin
                         (push! segs {marker=m body=(+ pos 4) length=(- seglen 2)})
                         (loop (+ pos 2 seglen)))))))))))

;; the start of the JPEG at <path>, enough for all its segments (up to
;;  1MB): 64k is usually plenty, but a Pixel's XMP is ~100k.
(define (jpeg/read-segments path)
  (let loop ((n 65536))
    (let ((head (read-head path n))
          ((segs complete) (jpeg/segments head)))
      (if (or complete (< (string-length head) n) (>= n (* 1024 1024)))
          (:tuple head segs)
          (loop (* n 4))))))

(define (segment-starts-with? s seg prefix)
  (and (>= seg.length (string-length prefix))
       (string=? (substring s seg.body (+ seg.body (string-length prefix))) prefix)))

(define xmp-prefix "http://ns.adobe.com/xap/1.0/\x00")

;; the XMP packet (APP1) in the segments.
(define (jpeg/xmp s segs)
  (let loop ((segs segs))
    (match segs with
      () -> (maybe:no)
      (seg . tl)
      -> (if (and (= seg.marker #xe1) (segment-starts-with? s seg xmp-prefix))
             (let ((start (+ seg.body (string-length xmp-prefix))))
               (maybe:yes (substring s start (+ seg.body seg.length))))
             (loop tl)))))

;; MPF (APP2 "MPF\0"): a TIFF structure, whose IFD0 has the MP entries
;;  (tag B002): 16 bytes each, attributes, size, offset (from the TIFF
;;  header; 0 for the first image, which is this one).  the second
;;  image's (:tuple offset size), as file offsets.
(define (jpeg/mpf-second s segs)
  (let loop ((segs segs))
    (match segs with
      () -> (maybe:no)
      (seg . tl)
      -> (if (and (= seg.marker #xe2) (segment-starts-with? s seg "MPF\x00"))
             (let ((base (+ seg.body 4))
                   (t (tiff/make s base))
                   (found (maybe:no)))
               (for-list e (tiff/entries t (tiff/u32 t 4))
                 (when (and (= e.tag #xb002) (>= e.count 32))
                   (let ((entries (tiff/u32 t e.at))
                         (size (tiff/u32 t (+ entries 16 4)))
                         (offset (tiff/u32 t (+ entries 16 8))))
                     (when (and (> size 0) (> offset 0))
                       (set! found (maybe:yes (:tuple (+ base offset) size)))))))
               found)
             (loop tl)))))

;; the gain map of the JPEG at <path>: {offset length xmp}, or (maybe:no).
(define (ultrahdr/gain-map path)
  (try
   (let (((head segs) (jpeg/read-segments path)))
     (match (jpeg/mpf-second head segs) with
       (maybe:yes (:tuple offset length))
       -> (let ((gm (read-at path (min length 65536) offset))
                ((gm-segs _) (jpeg/segments gm)))
            (match (jpeg/xmp gm gm-segs) with
              (maybe:yes xmp)
              -> (if (>= (string-find "hdrgm:GainMapMax" xmp) 0)
                     (maybe:yes {offset=offset length=length xmp=xmp})
                     (maybe:no))
              (maybe:no) -> (maybe:no)))
       (maybe:no) -> (maybe:no)))
   except
   (:Exif/Bad _) -> (maybe:no)
   (:OSError _) -> (maybe:no)))

;; an HDR thumbnail (JPEG XL) of an Ultra HDR JPEG, with its gain map
;;  <gm>.  (in one blocking call: ~50-100ms.)
(define (ultrahdr/thumbnail path gm target orientation)
  (let ((buf (make-string (* 1024 1024)))
        (n (jxlthumb/gm_thumbnail (cstring path) gm.offset gm.length (cstring gm.xmp)
                                  target orientation (%string->cref #f buf) (string-length buf))))
    (if (and (> n 0) (<= n (string-length buf)))
        (maybe:yes (substring buf 0 n))
        (begin
          (debugf "ultrahdr/thumbnail " path ": failed\n")
          (maybe:no)))))
