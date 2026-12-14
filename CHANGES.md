# 0.0.11 (2026-12-14)

* Offloading support (@dinosaure https://git.robur.coop/robur/utcp/pulls/19)
* Follow FreeBSD on incoming RST
  (@hannes https://git.robur.coop/robur/utcp/pulls/44)
* Adapt in-window from tcpm-tcp-seq-validation draft, fix simultaneous close
  (@hannes https://git.robur.coop/robur/utcp/pulls/32,
   @hhugo https://github.com/robur-coop/utcp/pull/81)
* Drop and close connection when the persist timer array is exceeded
  (@hannes https://git.robur.coop/robur/utcp/pulls/29)

# 0.0.10 (2026-11-05)

* Relicense to AGPL, add AI.md
  (@hannes https://git.robur.coop/robur/utcp/pulls/21)

Protocol fixes & improvements
* Clamp the receive window when rcv_nxt is past rcv_adv (also in FreeBSD)
  (@dinosaure https://git.robur.coop/robur/utcp/pulls/20)
* Do not delay the ACK when 2 MSS or more are left unacknowledged (also in FreeBSD)
  (@dinosaure https://git.robur.coop/robur/utcp/pulls/25)
* Avoid snd_wnd being negative (@hannes 6d2c3a0cfe3b3461b0acfc6bc005109a5e9ad68c)
* tcp_output: do not treat the first FIN after one data byte as a retransmission
  (@hhugo https://github.com/robur-coop/utcp/pull/79)

API changes
* Be able to pass the MTU from what the device gives to us
  (@dinosaure https://git.robur.coop/robur/utcp/pulls/26)
* Configure `{snd,rcv}buf` (defaults to `Params.so_{rcv,snd}buf`)
  (@dinosaure https://git.robur.coop/robur/utcp/pulls/27)
* use tally instead of metrics
  (@hannes https://git.robur.coop/robur/utcp/pulls/28)
* Add Checksum.fold (@dinosaure https://git.robur.coop/robur/utcp/pulls/22)
* Split our Segment.checksum function to be able to generate a partial checksum
  from a pseudo-header (@dinosaure https://git.robur.coop/robur/utcp/pulls/23)
* Pass the global value `t` instead of `mk_notify`/`stats` separately in
  `deliver_1_in` (@dinosaure https://git.robur.coop/robur/utcp/pulls/24)

# 0.0.9 (2026-09-23)

* deliver_in_2 (active open): clamp window scale to tcp_maxwinscale
  https://git.robur.coop/robur/utcp/pulls/18 and
  352de4a8fd240022882125fec9ac8486144757d0
* Ignore SYN when in SYN_SENT (potential simultaneous open), instead of
  dropping the connection https://git.robur.coop/robur/utcp/pulls/17
* Fix range check of data_off in Segment.decode
  https://git.robur.coop/robur/utcp/pulls/16
* Fix unknown option encoding: length must include option type and length byte
  https://git.robur.coop/robur/utcp/pulls/15

# 0.0.8 (2026-09-08)

* Fix `Checksum.digest_string` (https://github.com/robur-coop/utcp/pull/78 &
  https://git.robur.coop/robur/utcp/pulls/13)

# 0.0.7 (2026-07-30)

* In active TCP connection establishment, wakeup the receiver (same as before
  https://git.robur.coop/robur/utcp/pulls/2 introduced the regression)
  (@dinosaure https://git.robur.coop/robur/utcp/pulls/8 fixes
  https://git.robur.coop/robur/utcp/issues/7)

# 0.0.6 (2026-07-27)

* Use a red-black tree for the reassembly queue instead of a list to avoid
  computational complexity (OSEC-2026-11, reported by Thomas Gazagnaire,
  fixed in 08522428c957d796a6455d5aad434701c879fd4e)
* Rope fix tests (@hannesm https://git.robur.coop/robur/utcp/pulls/6)
* Rope coalesce in append (@hannesm https://git.robur.coop/robur/utcp/pulls/5,
  fixes https://github.com/robur-coop/utcp/issues/71)
* Cleanup resources in teardown (@dinosaure
  https://github.com/robur-coop/utcp/pull/73,
  @hannesm https://git.robur.coop/robur/utcp/pulls/2)
* Add num_connections (@reynir https://git.robur.coop/robur/utcp/pulls/4,
  fixes https://git.robur.coop/robur/utcp/issues/3)
* Migrate repository to https://git.robur.coop (repository is mirrored
  automatically to GitHub, issues can be reported on GitHub)
* Check bounds for buffer in User.send and User.force_enqueue
  (@hannesm https://git.robur.coop/robur/utcp/pulls/1)
* Only use ports 1024..65535 as source port
  (https://github.com/robur-coop/utcp/pull/76 @reynir @hannesm, fixes
  https://github.com/robur-coop/utcp/issues/74)
* Acknowledge a received segment even if it is not acceptable (see RFC 9293
  Section 3.10.7.4) (https://github.com/robur-coop/utcp/pull/75 @dinosaure)
* Fix how the persist timer is started (was correct in the formal model, a typo
  in the implementation) (https://github.com/robur-coop/utcp/pull/77 @dinosaure)
* Remove ipaddr-cstruct from dependency cone
  (https://github.com/robur-coop/utcp/pull/72 @dinosaure)

# 0.0.5 (2026-06-17)

* Avoid assert false, also cleanup log messages (#70 @hannesm)

# 0.0.4 (2026-05-23)

* Deduplicate the metrics sources, there's no need for each stack constructing
  their own value. The "stack-id" is present as tag in each measurement.
  (#69 @hannesm)

# 0.0.3 (2026-04-30)

* Fix sequence number arithmetics, stick to unsigned int32 with "serial number
  arithmetics" (RFC 1982) for comparison (#68 @dinosaure)

# 0.0.2 (2026-02-17)

* Fix Segment.decode when the data_offset field is too small (< 5)
  reported by @kit-ty-kate fixed by @dinosaure and @hannesm #67 (also #66)

# 0.0.1 (2026-02-09)

* Initial public release
