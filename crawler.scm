;; -*- Mode: Irken -*-

;; is a client a search engine's crawler?
;;
;; irken-h2d speaks only h2, except to verified crawlers, which get
;;  HTTP/1.1 if they want it: Googlebot crawls over HTTP/1.1 unless it
;;  decides h2 is worth it, so an h2-only site can't be crawled.
;;
;; the check is the one Google and Bing document: the address's PTR
;;  name is under one of their domains, and that name's A records
;;  include the address.  (a PTR record alone proves nothing: whoever
;;  has the address block can set it to anything.)
;;
;; it's made only for clients that don't offer h2 (see server.scm), so
;;  browsers never wait for it.  answers, yes or no, are cached for an
;;  hour.
;;
;; the nameserver is the first in /etc/resolv.conf, or IRKEN_H2D_DNS
;;  ("ip" or "ip:port"), for testing.

(require "lib/net/dns.scm")
(require "lib/urandom.scm")
(require "lib/os.scm")
(require "doom/net.scm")
(require "doom/timeout.scm")

(define crawler-domains (list "googlebot.com" "google.com" "search.msn.com"))
(define crawler-cache-secs 3600)
(define crawler-cache-max 10000)
(define crawler-timeout-ms 2000)

(define crawler-rng (urandom-make))

(define (crawler-nameserver)
  (match (string-split (getenv-or "IRKEN_H2D_DNS" "") #\:) with
    ("") -> (address/make4 (find-nameserver) 53)
    (ip) -> (address/make4 ip 53)
    (ip port) -> (address/make4 ip (string->int port))
    _ -> (raise (:Net/Failed "bad IRKEN_H2D_DNS"))))

;; "1.2.3.4:5678" -> (maybe "1.2.3.4")
(define (crawler-ip addr)
  (match (string-split addr #\:) with
    (ip port) -> (if (ipv4-literal? ip) (maybe:yes ip) (maybe:no))
    _ -> (maybe:no)))

(define (crawler-ptr-name ip)
  (format (join "." (reverse (string-split ip #\.))) ".in-addr.arpa"))

(define (crawler-domain? name)
  (let ((name (downcase name)))
    (let loop ((domains crawler-domains))
      (match domains with
        () -> #f
        (domain . rest) -> (or (string=? name domain)
                               (ends-with name (format "." domain))
                               (loop rest))))))

;; ask the nameserver (from /etc/resolv.conf) one question -> the
;;  answer records, or () on any failure (including a timeout).
(define (crawler-query name qtype)
  (try
   (let ((qid (let ((b (crawler-rng 2))) (logior (<< (char->int (string-ref b 0)) 8) (char->int (string-ref b 1)))))
         (s (doom/make (udp4-sock) 4096 1024))
         (deadline (+ (timespec->nanoseconds (gettime/monotonic)) (* crawler-timeout-ms 1000000))))
     (try
      (begin
        (s.connect (crawler-nameserver))
        (s.send (build-question qid name qtype dnsclass-in 1))
        (let loop ()
          (let ((left (/ (- deadline (timespec->nanoseconds (gettime/monotonic))) 1000000)))
            (if (and (> left 0) (poller/wait-for-read-timeout (s.get-fd) left))
                (let (((header reply) (unpack-reply (s.recv))))
                  (if (= header.qid qid)
                      reply.an
                      (loop)))
                (list:nil)))))
      finally
      (s.close)))
   except
   (:Net/Failed _) -> (list:nil)
   (:OSError _) -> (list:nil)
   (:BadDNSPacket _ _) -> (list:nil)
   (:DNSTruncated) -> (list:nil)
   ))

(define (crawler-ptrs ip)
  (let ((r (list:nil)))
    (for-list rr (crawler-query (crawler-ptr-name ip) (dnstype:ptr))
      (match rr.data with
        (dnsrr:ptr name) -> (push! r name)
        _ -> #u))
    r))

(define (crawler-addresses name)
  (let ((r (list:nil)))
    (for-list rr (crawler-query name (dnstype:a))
      (match rr.data with
        (dnsrr:a bytes) -> (push! r (format (join int->string "." (map char->int (vector->list bytes)))))
        _ -> #u))
    r))

;; ip -> (maybe name): the crawler's verified name.
(define (crawler-check ip)
  (let loop ((names (filter crawler-domain? (crawler-ptrs ip))))
    (match names with
      () -> (maybe:no)
      (name . rest) -> (if (member? ip (crawler-addresses name) string=?)
                           (maybe:yes name)
                           (loop rest)))))

(define crawler-cache (tree:empty))
(define crawler-cache-size 0)

;; addr ("ip:port") -> (maybe name)
(define (crawler/verify addr)
  (match (crawler-ip addr) with
    (maybe:no) -> (maybe:no)
    (maybe:yes ip)
    -> (let ((now (let ((t (gettime/realtime))) t.sec)))
         (match (tree/member crawler-cache string-cmp ip) with
           (maybe:yes entry)
           -> (if (> entry.expires now)
                  entry.name
                  (crawler-check-and-cache ip now))
           (maybe:no)
           -> (crawler-check-and-cache ip now)))))

(define (crawler-check-and-cache ip now)
  (let ((r (crawler-check ip)))
    (when (> crawler-cache-size crawler-cache-max)
      (set! crawler-cache (tree:empty))
      (set! crawler-cache-size 0))
    (tree/delete! crawler-cache string-cmp ip)
    (tree/insert! crawler-cache string-cmp ip {name=r expires=(+ now crawler-cache-secs)})
    (inc! crawler-cache-size)
    (match r with
      (maybe:yes name) -> (logf "verified crawler " name " at " ip)
      (maybe:no) -> #u)
    r))
