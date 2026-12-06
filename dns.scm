;; -*- Mode: Irken -*-

;; host names (PTR records) for the /status page, cached.
;;
;; (dnscache/make size) -> (get "ip:port") -> the name, or "" if there
;;  isn't one (yet).  a miss starts a lookup in its own thread and
;;  returns "" at once: the page shows the address, and the name next
;;  time.  a name is kept for an hour; an address with no name (or
;;  whose lookup failed) is asked again after five minutes.  past <size>
;;  addresses, the cache starts over.
;;
;; the names come from the PTR records alone, unverified: fine for
;;  reading a log, not for deciding anything (see crawler.scm for that).

(require "stubdns.scm")

(define dnscache-good-secs 3600)
(define dnscache-retry-secs 300)

(define (dnscache/make size)
  (let ((map (tree:empty))
        (count 0))

    (define (now) (let ((t (gettime/realtime))) t.sec))

    (define (lookup ip entry)
      (set! entry.pending #t)
      (poller/fork
       (lambda ()
         ;; (stub/ptr-names turns any failure into no names.)
         (let ((name (match (stub/ptr-names ip) with
                       (name . _) -> name
                       () -> "")))
           (set! entry.name name)
           (set! entry.pending #f)
           (set! entry.expires (+ (now) (if (string=? name "") dnscache-retry-secs dnscache-good-secs)))))))

    (define (get addr)
      (match (string-split addr #\:) with
        (ip port)
        -> (if (not (ipv4-literal? ip))
               ""
               (match (tree/member map string-cmp ip) with
                 (maybe:yes entry)
                 -> (begin
                      (when (and (not entry.pending) (> (now) entry.expires))
                        (lookup ip entry))
                      entry.name)
                 (maybe:no)
                 -> (let ((entry {name="" pending=#f expires=0}))
                      (when (>= count size)
                        (set! map (tree:empty))
                        (set! count 0))
                      (tree/insert! map string-cmp ip entry)
                      (inc! count)
                      (lookup ip entry)
                      "")))
        _ -> ""))

    get))
