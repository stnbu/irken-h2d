;; -*- Mode: Irken -*-

;; questions for the local nameserver (a stub resolver): it does the
;;  recursion and the caching, we only ask.  used by crawler.scm and the
;;  /status name cache (dns.scm).
;;
;; the nameserver is the first in /etc/resolv.conf, or IRKEN_H2D_DNS
;;  ("ip" or "ip:port"), for testing.  any failure, including no answer
;;  within stub-timeout-ms, is just no records.

(require "lib/net/dns.scm")
(require "lib/urandom.scm")
(require "lib/os.scm")
(require "doom/net.scm")
(require "doom/timeout.scm")

(define stub-timeout-ms 2000)

(define stub-rng (urandom-make))

(define (stub-nameserver)
  (match (string-split (getenv-or "IRKEN_H2D_DNS" "") #\:) with
    ("") -> (address/make4 (find-nameserver) 53)
    (ip) -> (address/make4 ip 53)
    (ip port) -> (address/make4 ip (string->int port))
    _ -> (raise (:Net/Failed "bad IRKEN_H2D_DNS"))))

;; one question -> the answer records, or () on any failure.
(define (stub/query name qtype)
  (try
   (let ((qid (let ((b (stub-rng 2))) (logior (<< (char->int (string-ref b 0)) 8) (char->int (string-ref b 1)))))
         (s (doom/make (udp4-sock) 4096 1024))
         (deadline (+ (timespec->nanoseconds (gettime/monotonic)) (* stub-timeout-ms 1000000))))
     (try
      (begin
        (s.connect (stub-nameserver))
        (s.send (build-question qid name qtype dnsclass-in 1))
        (let loop ()
          (let ((left (/ (- deadline (timespec->nanoseconds (gettime/monotonic))) 1000000)))
            (if (and (> left 0) (poller/wait-for-read-timeout (s.get-fd) left))
                (let (((header reply) (unpack-reply (s.recv))))
                  (if (= header.qid qid)
                      reply.an
                      (loop)))   ;; not our reply: keep waiting
                (list:nil)))))
      finally
      (s.close)))
   except
   (:Net/Failed _) -> (list:nil)
   (:OSError _) -> (list:nil)
   (:BadDNSPacket _ _) -> (list:nil)
   (:BadDNSName _) -> (list:nil)
   (:DNSTruncated) -> (list:nil)
   ))

;; "1.2.3.4" -> "4.3.2.1.in-addr.arpa"
(define (stub-reverse-name ip)
  (format (join "." (reverse (string-split ip #\.))) ".in-addr.arpa"))

;; the names (PTR records) for an IPv4 address.  a reverse zone may
;;  alias the name with a CNAME (rfc2317, for blocks smaller than a /24):
;;  the nameserver usually follows it for us, but if it sends only the
;;  CNAME, follow it (a few times at most).
(define (stub/ptr-names ip)
  (let loop ((name (stub-reverse-name ip))
             (hops 0))
    (let ((names (list:nil))
          (alias (maybe:no)))
      (for-list rr (stub/query name (dnstype:ptr))
        (match rr.data with
          (dnsrr:ptr target) -> (push! names target)
          (dnsrr:cname target) -> (set! alias (maybe:yes target))
          _ -> #u))
      (match names alias with
        () (maybe:yes target) -> (if (< hops 3) (loop target (+ hops 1)) (list:nil))
        _ _ -> (reverse names)))))

;; the IPv4 addresses (A records) for a name.
(define (stub/addresses name)
  (let ((r (list:nil)))
    (for-list rr (stub/query name (dnstype:a))
      (match rr.data with
        (dnsrr:a bytes) -> (push! r (format (join int->string "." (map char->int (vector->list bytes)))))
        _ -> #u))
    (reverse r)))
