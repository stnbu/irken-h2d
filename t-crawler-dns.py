# a nameserver with made-up records, for t-crawler.scm (and for trying
#  irken-h2d's HTTP/1.1-for-crawlers and /status names by hand:
#  127.0.0.1 is "test.googlebot.com" here, 127.0.0.2 has no name, and
#  127.0.0.3's reverse name is a CNAME, to "aliased.example.net"):
#
#   $ python3 t-crawler-dns.py 5353 &
#   $ IRKEN_H2D_DNS=127.0.0.1:5353 ./t-crawler
#
# needs dnslib (pip install dnslib).

import sys, socket
from dnslib import DNSRecord, RR, QTYPE, PTR, A, CNAME
zone = {
  ('1.66.249.66.in-addr.arpa', 'PTR'): PTR('crawl-66-249-66-1.googlebot.com'),
  ('crawl-66-249-66-1.googlebot.com', 'A'): A('66.249.66.1'),
  # a spoofed PTR: the name doesn't point back
  ('4.3.2.1.in-addr.arpa', 'PTR'): PTR('crawl-1-2-3-4.googlebot.com'),
  ('crawl-1-2-3-4.googlebot.com', 'A'): A('66.249.66.99'),
  # not a crawler
  ('8.8.8.10.in-addr.arpa', 'PTR'): PTR('host.example.net'),
  ('host.example.net', 'A'): A('10.8.8.8'),
  # Bing, and a look-alike domain
  ('50.167.77.40.in-addr.arpa', 'PTR'): PTR('msnbot-40-77-167-50.search.msn.com'),
  ('msnbot-40-77-167-50.search.msn.com', 'A'): A('40.77.167.50'),
  ('5.5.5.5.in-addr.arpa', 'PTR'): PTR('evilgooglebot.com'),
  ('evilgooglebot.com', 'A'): A('5.5.5.5'),
  # localhost, for the end-to-end test
  ('1.0.0.127.in-addr.arpa', 'PTR'): PTR('test.googlebot.com'),
  ('test.googlebot.com', 'A'): A('127.0.0.1'),
  # rfc2317: the reverse name is a CNAME, answered alone (as a
  #  nameserver that doesn't follow it would)
  ('3.0.0.127.in-addr.arpa', 'CNAME'): CNAME('3.0-25.0.0.127.in-addr.arpa'),
  ('3.0-25.0.0.127.in-addr.arpa', 'PTR'): PTR('aliased.example.net'),
}
silent = {'9.9.9.9.in-addr.arpa'}   # never answered: a timeout
s = socket.socket(socket.AF_INET, socket.SOCK_DGRAM)
s.bind(('127.0.0.1', int(sys.argv[1])))
while True:
    data, addr = s.recvfrom(4096)
    q = DNSRecord.parse(data)
    name = str(q.q.qname).rstrip('.'); qt = QTYPE[q.q.qtype]
    if name in silent: continue
    r = q.reply()
    if (name, qt) in zone:
        r.add_answer(RR(name, q.q.qtype, rdata=zone[(name, qt)], ttl=60))
    elif (name, 'CNAME') in zone:
        r.add_answer(RR(name, QTYPE.CNAME, rdata=zone[(name, 'CNAME')], ttl=60))
    else:
        r.header.rcode = 3
    s.sendto(r.pack(), addr)
