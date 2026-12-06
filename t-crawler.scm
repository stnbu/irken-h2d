;; -*- Mode: Irken -*-

;; crawler.scm's check, against a nameserver with made-up records:
;;
;;   $ python3 t-crawler-dns.py 5353 &
;;   $ IRKEN_H2D_DNS=127.0.0.1:5353 ./t-crawler
;;
;; the names come back as they're verified (or "no"), and the server's
;;  log line for each new one.  no answer takes the full timeout (2s).

(require "lib/basis.scm")
(require "doom/doom.scm")
(require "log.scm")
(require "crawler.scm")

(define (show addr)
  (printf addr " -> "
          (match (crawler/verify addr) with
            (maybe:yes name) -> name
            (maybe:no) -> "no")
          "\n"))

(poller/fork
 (lambda ()
   (show "66.249.66.1:1234")   ;; Googlebot: PTR, and the name points back
   (show "66.249.66.1:5678")   ;; again (from the cache)
   (show "1.2.3.4:1234")       ;; a googlebot.com PTR that doesn't point back
   (show "10.8.8.8:1234")      ;; not a crawler's domain
   (show "40.77.167.50:1234")  ;; Bingbot
   (show "5.5.5.5:1234")       ;; evilgooglebot.com isn't googlebot.com
   (show "9.9.9.9:1234")       ;; no answer: a timeout
   (printf (join "," (stub/ptr-names "127.0.0.3")) "\n")  ;; a CNAME'd reverse name, followed
   (show "[::1]:1234")         ;; not IPv4
   (%exit #f 0)))
(poller/wait-and-schedule)

;; => verified crawler crawl-66-249-66-1.googlebot.com at 66.249.66.1
;; => 66.249.66.1:1234 -> crawl-66-249-66-1.googlebot.com
;; => 66.249.66.1:5678 -> crawl-66-249-66-1.googlebot.com
;; => 1.2.3.4:1234 -> no
;; => 10.8.8.8:1234 -> no
;; => verified crawler msnbot-40-77-167-50.search.msn.com at 40.77.167.50
;; => 40.77.167.50:1234 -> msnbot-40-77-167-50.search.msn.com
;; => 5.5.5.5:1234 -> no
;; => 9.9.9.9:1234 -> no
;; => aliased.example.net
;; => [::1]:1234 -> no
