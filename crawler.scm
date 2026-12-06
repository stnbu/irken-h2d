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
;;  hour.  (the lookups are stubdns.scm's.)

(require "stubdns.scm")

(define crawler-domains (list "googlebot.com" "google.com" "search.msn.com"))
(define crawler-cache-secs 3600)
(define crawler-cache-max 10000)

;; "1.2.3.4:5678" -> (maybe "1.2.3.4")
(define (crawler-ip addr)
  (match (string-split addr #\:) with
    (ip port) -> (if (ipv4-literal? ip) (maybe:yes ip) (maybe:no))
    _ -> (maybe:no)))

(define (crawler-domain? name)
  (let ((name (downcase name)))
    (let loop ((domains crawler-domains))
      (match domains with
        () -> #f
        (domain . rest) -> (or (string=? name domain)
                               (ends-with name (format "." domain))
                               (loop rest))))))

;; ip -> (maybe name): the crawler's verified name.
(define (crawler-check ip)
  (let loop ((names (filter crawler-domain? (stub/ptr-names ip))))
    (match names with
      () -> (maybe:no)
      (name . rest) -> (if (member? ip (stub/addresses name) string=?)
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
