(* (c) 2019 Hannes Mehnert, all rights reserved *)

open Utcp

(* generates the bit pattern 0b10100101 *)
module Static_rng : Mirage_crypto_rng.Generator = struct
  type g = unit

  let block = 1

  let create ?time:_ () = ()

  let generate_into ~g:_ data ~off len =
    for i = off to off + len - 1 do
      Bytes.set data i '\xA5'
    done

  let reseed ~g:_ _bytes = ()

  let accumulate ~g:_ _source = `Acc (fun _data -> ())

  let seeded ~g:_ = true

  let pools = 1
end

let equal_rttinf a b =
  a.State.t_rttupdated = b.State.t_rttupdated &&
  a.tf_srtt_valid = b.tf_srtt_valid &&
  a.t_srtt = b.t_srtt &&
  a.t_rttvar = b.t_rttvar &&
  a.t_rttmin = b.t_rttmin &&
  (match a.t_lastrtt, b.t_lastrtt with
   | None, None -> true
   | Some a, Some b -> a = b
   | _ -> false) &&
  (match a.t_lastshift, b.t_lastshift with
   | None, None -> true
   | Some a, Some b -> a = b
   | _ -> false) &&
  a.t_wassyn = b.t_wassyn

let equal_timer_opt eq a b = match a, b with
  | None, None -> true
  | Some (a, d), Some (b, d') -> d = d' && eq a b
  | _ -> false

let equal_control_block a b =
  equal_timer_opt
    (fun (mode, shift) (mode', shift') -> mode = mode' && shift = shift')
    a.State.tt_rexmt b.State.tt_rexmt &&
  equal_timer_opt (fun () () -> true) a.tt_2msl b.tt_2msl &&
  equal_timer_opt (fun () () -> true) a.tt_delack b.tt_delack &&
  equal_timer_opt (fun () () -> true) a.tt_conn_est b.tt_conn_est &&
  equal_timer_opt (fun () () -> true) a.tt_fin_wait_2 b.tt_fin_wait_2 &&

  Mtime.equal a.t_idletime b.t_idletime &&
  a.tf_needfin = b.tf_needfin &&
  a.tf_shouldacknow = b.tf_shouldacknow &&

  Sequence.equal a.snd_una b.snd_una &&
  Sequence.equal a.snd_max b.snd_max &&
  Sequence.equal a.snd_nxt b.snd_nxt &&
  Sequence.equal a.snd_wl1 b.snd_wl1 &&
  Sequence.equal a.snd_wl2 b.snd_wl2 &&
  Sequence.equal a.iss b.iss &&
  a.snd_wnd = b.snd_wnd &&
  a.snd_cwnd = b.snd_cwnd &&
  a.snd_ssthresh = b.snd_ssthresh &&

  a.rcv_wnd = b.rcv_wnd &&
  a.tf_rxwin0sent = b.tf_rxwin0sent &&
  Sequence.equal a.rcv_nxt b.rcv_nxt &&
  Sequence.equal a.irs b.irs &&
  Sequence.equal a.rcv_adv b.rcv_adv &&
  Sequence.equal a.last_ack_sent b.last_ack_sent &&

  a.t_maxseg = b.t_maxseg &&
  a.t_advmss = b.t_advmss &&

  a.tf_doing_ws = b.tf_doing_ws &&
  (match a.request_r_scale, b.request_r_scale with
   | None, None -> true
   | Some a, Some b -> a = b
   | _ -> false) &&
  a.snd_scale = b.snd_scale &&
  a.rcv_scale = b.rcv_scale &&

  (match a.t_rttseg, b.t_rttseg with
   | None, None -> true
   | Some (ts, seq), Some (ts', seq') ->
     Mtime.equal ts ts' && Sequence.equal seq seq'
   | _ -> false) &&
  equal_rttinf a.t_rttinf b.t_rttinf &&

  a.t_dupacks = b.t_dupacks &&
  Mtime.equal a.t_badrxtwin b.t_badrxtwin &&
  a.snd_cwnd_prev = b.snd_cwnd_prev &&
  a.snd_ssthresh_prev = b.snd_ssthresh_prev &&
  Sequence.equal a.snd_recover b.snd_recover &&

  (match a.t_softerror, b.t_softerror with
   | None, None -> true
   | Some a, Some b -> String.equal a b
   | _ -> false)

let equal_tcp_state a b = match a, b with
  | State.Syn_sent, State.Syn_sent
  | Syn_received, Syn_received
  | Established, Established
  | Close_wait, Close_wait
  | Fin_wait_1, Fin_wait_1
  | Closing, Closing
  | Last_ack, Last_ack
  | Fin_wait_2, Fin_wait_2
  | Time_wait, Time_wait -> true
  | _ -> false

let leq f a b =
  List.length a = List.length b &&
  List.for_all2 f a b

let equal_conn_state_full a b =
  equal_tcp_state a.State.tcp_state b.State.tcp_state &&
  a.cantrcvmore = b.cantrcvmore &&
  a.cantsndmore = b.cantsndmore &&
  a.rcvbufsize = b.rcvbufsize &&
  a.sndbufsize = b.sndbufsize &&
  Rope.equal a.sndq b.sndq &&
  Rope.equal a.rcvq b.rcvq &&
  equal_control_block a.control_block b.control_block

let equal_tcp_full a b =
  State.IS.equal a.State.listeners b.State.listeners &&
  State.CM.equal equal_conn_state_full a.connections b.connections

let test_full_state = Alcotest.testable (State.pp Mtime.min_stamp) equal_tcp_full
and test_seg = Alcotest.testable Segment.pp Segment.equal
and test_ip =
  Alcotest.testable Ipaddr.pp (fun a b -> Ipaddr.compare a b = 0)

let test_full_handle =
  Alcotest.(pair test_full_state (list (triple test_ip test_ip test_seg)))

(* some setup for testing, they should not be relevant (famous last words) *)
let my_ip = Ipaddr.(V4 (V4.of_string_exn "1.2.3.4"))
and your_ip = Ipaddr.(V4 (V4.of_string_exn "1.2.3.5"))
and listen_port = 1234
and src_port = 4321

let quad = Obj.magic (my_ip, listen_port, your_ip, src_port)

(* a TCP stack listening on port 1234 *)
let () = Mirage_crypto_rng.(set_default_generator (create (module Static_rng)))
let tcp = State.empty Fun.id ""
let tcp_listen = State.start_listen tcp listen_port

let basic_seg = {
  Segment.src_port ; dst_port = listen_port ; seq = Sequence.zero ;
  ack = None ; flag = None ; push = false ; window = 0 ;
  options = [] ; payload_len = 0 ; payload = [ String.empty ]
}

let initial_seq = Sequence.of_int32 42l
and initial_ack = Sequence.of_int32 23l
and rng_seq = Sequence.of_int32 0xA5A5A5A5l
let sequence = Alcotest.testable Sequence.pp Sequence.equal

let rcv_no ?(seq = initial_seq) ?(payload = "") () =
  let payload_len = String.length payload in
  { basic_seg with seq ; payload = [ payload ] ; payload_len }

let rcv_ack ?(ack = initial_ack) ?seq ?payload () =
  let seg = rcv_no ?seq ?payload () in
  { seg with ack = Some ack }

let rcv_rst ?seq ?payload () =
  let seg = rcv_no ?seq ?payload () in
  { seg with flag = Some `Rst }

let rcv_rst_ack ?ack ?seq ?payload () =
  let ack = rcv_ack ?ack ?seq ?payload () in
  { ack with flag = Some `Rst }

let rcv_syn ?seq ?payload () =
  let seg = rcv_no ?seq ?payload () in
  { seg with flag = Some `Syn }

let rcv_syn_ack ?ack ?seq ?payload () =
  let seg = rcv_ack ?ack ?seq ?payload () in
  { seg with flag = Some `Syn }

let rcv_fin ?seq ?payload () =
  let seg = rcv_no ?seq ?payload () in
  { seg with flag = Some `Fin }

let rcv_fin_ack ?ack ?seq ?payload () =
  let ack = rcv_ack ?ack ?seq ?payload () in
  { ack with flag = Some `Fin }

let reply = { basic_seg with src_port = listen_port ; dst_port = src_port }

let exp_ack ?(ack = Sequence.incr initial_seq) ?(seq = rng_seq) () =
  { reply with window = 65535 ; seq ; ack = Some ack }

let exp_fin_ack ?ack ?seq () =
  let ack = exp_ack ?ack ?seq () in
  { ack with flag = Some `Fin }

let exp_syn ?(seq = rng_seq) () =
  { reply with flag = Some `Syn ; seq ; window = 65535 ;
               options = [ Segment.MaximumSegmentSize 1460 ] }

let exp_syn_ack ?(ack = Sequence.incr initial_seq) ?seq () =
  let syn = exp_syn ?seq () in
  { syn with ack = Some ack }

let exp_rst ?(seq = initial_ack) () =
  { reply with flag = Some `Rst ; seq }

let exp_rst_ack ?(ack = initial_seq) ?seq () =
  let rst = exp_rst ?seq () in
  { rst with ack = Some ack }

let test_state_incoming_segment (name, state, segment, out_state, out_seg) =
  name, `Quick, fun () ->
    let reply = match out_seg with None -> [] | Some s -> [ my_ip, your_ip, s ] in
    Alcotest.check test_full_handle name (out_state, reply)
      (Input.handle_segment state (Mtime.of_uint64_ns 0L) quad segment)

let test_closed =
  let closed = tcp in
  let payload = String.make 20 '\000' and plen = 20 in
  let s0 = Sequence.zero
  and s1 = Sequence.incr initial_seq
  and s2 = Sequence.addi initial_seq 70000
  in
  (* adheres to RFC 9293, 3.10.7.1 *)
  List.map test_state_incoming_segment
    [
      (* name,                   state, receive seg,             out state, out segment *)
      "CLOSED, NOTHING" ,       closed, rcv_no (),               closed, Some (exp_rst_ack ~seq:s0 ());
      "CLOSED, NO, DATA",       closed, rcv_no ~payload (),      closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.addi initial_seq plen) ());

      "CLOSED, ACK",            closed, rcv_ack (),              closed, Some (exp_rst ());
      "CLOSED, ACK, DATA",      closed, rcv_ack ~payload (),     closed, Some (exp_rst ());

      "CLOSED, RST",            closed, rcv_rst (),              closed, None;
      "CLOSED, RST, DATA",      closed, rcv_rst ~payload (),     closed, None;
      "CLOSED, RST SEQ0",       closed, rcv_rst ~seq:s0 (),      closed, None;
      "CLOSED, RST SEQ+",       closed, rcv_rst ~seq:s1 (),      closed, None;
      "CLOSED, RST SEQ70k",     closed, rcv_rst ~seq:s2 (),      closed, None;
      "CLOSED, RST ACK",        closed, rcv_rst_ack (),          closed, None;
      "CLOSED, RST ACK, DATA",  closed, rcv_rst_ack ~payload (), closed, None;
      "CLOSED, RST ACK SEQ0",   closed, rcv_rst_ack ~seq:s0 (),  closed, None;
      "CLOSED, RST ACK SEQ+",   closed, rcv_rst_ack ~seq:s1 (),  closed, None;
      "CLOSED, RST ACK SEQ70k", closed, rcv_rst_ack ~seq:s2 (),  closed, None;

      "CLOSED, SYN",            closed, rcv_syn (),              closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.incr initial_seq) ());
      "CLOSED, SYN, DATA",      closed, rcv_syn ~payload (),     closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.addi initial_seq (plen + 1)) ());
      "CLOSED, SYN SEQ0",       closed, rcv_syn ~seq:s0 (),      closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.incr s0) ());
      "CLOSED, SYN SEQ+",       closed, rcv_syn ~seq:s1 (),      closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.addi initial_seq 2) ());
      "CLOSED, SYN SEQ70k",     closed, rcv_syn ~seq:s2 (),      closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.of_int32 70043l) ());
      "CLOSED, SYN ACK",        closed, rcv_syn_ack (),          closed, Some (exp_rst ());
      "CLOSED, SYN ACK, DATA",  closed, rcv_syn_ack ~payload (), closed, Some (exp_rst ());
      "CLOSED, SYN ACK SEQ0",   closed, rcv_syn_ack ~seq:s0 (),  closed, Some (exp_rst ());
      "CLOSED, SYN ACK SEQ+",   closed, rcv_syn_ack ~seq:s1 (),  closed, Some (exp_rst ());
      "CLOSED, SYN ACK SEQ70k", closed, rcv_syn_ack ~seq:s2 (),  closed, Some (exp_rst ());

      "CLOSED, FIN",            closed, rcv_fin (),              closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.incr initial_seq) ());
      "CLOSED, FIN, DATA",      closed, rcv_fin ~payload (),     closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.addi initial_seq (plen + 1)) ());
      "CLOSED, FIN SEQ0",       closed, rcv_fin ~seq:s0 (),      closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.incr s0) ());
      "CLOSED, FIN SEQ+",       closed, rcv_fin ~seq:s1 (),      closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.addi initial_seq 2) ());
      "CLOSED, FIN SEQ70k",     closed, rcv_fin ~seq:s2 (),      closed, Some (exp_rst_ack ~seq:s0 ~ack:(Sequence.of_int32 70043l) ());
      "CLOSED, FIN ACK",        closed, rcv_fin_ack (),          closed, Some (exp_rst ());
      "CLOSED, FIN ACK, DATA",  closed, rcv_fin_ack ~payload (), closed, Some (exp_rst ());
      "CLOSED, FIN ACK SEQ0",   closed, rcv_fin_ack ~seq:s0 (),  closed, Some (exp_rst ());
      "CLOSED, FIN ACK SEQ+",   closed, rcv_fin_ack ~seq:s1 (),  closed, Some (exp_rst ());
      "CLOSED, FIN ACK SEQ70k", closed, rcv_fin_ack ~seq:s2 (),  closed, Some (exp_rst ());
    ]

let test_listen =
  let listen = tcp_listen in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.incr initial_seq
  and s2 = Sequence.addi initial_seq 70000
  in
  let syn_rcvd ?(irs = initial_seq) () =
    let rcv_wnd = 65928 in
    let rcv_nxt = Sequence.incr irs in
    let rcv_adv = Sequence.addi rcv_nxt rcv_wnd in
    let now = Mtime.of_uint64_ns 0L in
    let timer = Subr.start_tt_rexmt now 0 false State.initial_cb.t_rttinf in
    let cb = { State.initial_cb with
               snd_una = rng_seq ;
               snd_max = Sequence.incr rng_seq ;
               snd_nxt = Sequence.incr rng_seq ;
               iss = rng_seq ;
               snd_cwnd = 2144 ;
               rcv_wnd ;
               rcv_nxt ;
               irs ;
               rcv_adv ;
               last_ack_sent = rcv_nxt ;
               t_advmss = 1460 ;
               tt_rexmt = timer ;
               t_rttseg = Some (now, rng_seq) }
    in
    let conn =
      State.conn_state Mtime.min_stamp (fun () -> ()) ~rcvbufsize:65928
        ~sndbufsize:33232 Syn_received cb
    in
    { listen with connections = State.CM.add quad conn listen.connections }
  in
  List.map test_state_incoming_segment
    [
      (* name,                   state, receive seg,             out state, out segment *)
      "LISTEN, NOTHING" ,       listen, rcv_no (),               listen, None;
      "LISTEN, NO, DATA",       listen, rcv_no ~payload (),      listen, None;

      (* RFC 9293, 3.7.10.2 "any acknowledgement is bad in LISTEN, send RST"
         also below all the receives with ACK *)
      "LISTEN, ACK",            listen, rcv_ack (),              listen, Some (exp_rst ());
      "LISTEN, ACK, DATA",      listen, rcv_ack ~payload (),     listen, Some (exp_rst ());

      (* RFC 9293, 3.7.10.2 "could not be valid, should be ignored. return!" *)
      "LISTEN, RST",            listen, rcv_rst (),              listen, None;
      "LISTEN, RST, DATA",      listen, rcv_rst ~payload (),     listen, None;
      "LISTEN, RST SEQ0",       listen, rcv_rst ~seq:s0 (),      listen, None;
      "LISTEN, RST SEQ+",       listen, rcv_rst ~seq:s1 (),      listen, None;
      "LISTEN, RST SEQ70k",     listen, rcv_rst ~seq:s2 (),      listen, None;
      "LISTEN, RST ACK",        listen, rcv_rst_ack (),          listen, None;
      "LISTEN, RST ACK, DATA",  listen, rcv_rst_ack ~payload (), listen, None;
      "LISTEN, RST ACK SEQ0",   listen, rcv_rst_ack ~seq:s0 (),  listen, None;
      "LISTEN, RST ACK SEQ+",   listen, rcv_rst_ack ~seq:s1 (),  listen, None;
      "LISTEN, RST ACK SEQ70k", listen, rcv_rst_ack ~seq:s2 (),  listen, None;

      "LISTEN, SYN",            listen, rcv_syn (),              syn_rcvd (), Some (exp_syn_ack ());
      "LISTEN, SYN, DATA",      listen, rcv_syn ~payload (),     syn_rcvd (), Some (exp_syn_ack ());
      "LISTEN, SYN SEQ0",       listen, rcv_syn ~seq:s0 (),      syn_rcvd ~irs:s0 (), Some (exp_syn_ack ~ack:(Sequence.incr s0) ());
      "LISTEN, SYN SEQ+",       listen, rcv_syn ~seq:s1 (),      syn_rcvd ~irs:s1 (), Some (exp_syn_ack ~ack:(Sequence.addi initial_seq 2) ());
      "LISTEN, SYN SEQ70k",     listen, rcv_syn ~seq:s2 (),      syn_rcvd ~irs:s2 (), Some (exp_syn_ack ~ack:(Sequence.of_int32 70043l) ());
      "LISTEN, SYN ACK",        listen, rcv_syn_ack (),          listen, Some (exp_rst ());
      "LISTEN, SYN ACK, DATA",  listen, rcv_syn_ack ~payload (), listen, Some (exp_rst ());
      "LISTEN, SYN ACK SEQ0",   listen, rcv_syn_ack ~seq:s0 (),  listen, Some (exp_rst ());
      "LISTEN, SYN ACK SEQ+",   listen, rcv_syn_ack ~seq:s1 (),  listen, Some (exp_rst ());
      "LISTEN, SYN ACK SEQ70k", listen, rcv_syn_ack ~seq:s2 (),  listen, Some (exp_rst ());

      "LISTEN, FIN",            listen, rcv_fin (),              listen, None;
      "LISTEN, FIN, DATA",      listen, rcv_fin ~payload (),     listen, None;
      "LISTEN, FIN SEQ0",       listen, rcv_fin ~seq:s0 (),      listen, None;
      "LISTEN, FIN SEQ+",       listen, rcv_fin ~seq:s1 (),      listen, None;
      "LISTEN, FIN SEQ70k",     listen, rcv_fin ~seq:s2 (),      listen, None;
      "LISTEN, FIN ACK",        listen, rcv_fin_ack (),          listen, Some (exp_rst ());
      "LISTEN, FIN ACK, DATA",  listen, rcv_fin_ack ~payload (), listen, Some (exp_rst ());
      "LISTEN, FIN ACK SEQ0",   listen, rcv_fin_ack ~seq:s0 (),  listen, Some (exp_rst ());
      "LISTEN, FIN ACK SEQ+",   listen, rcv_fin_ack ~seq:s1 (),  listen, Some (exp_rst ());
      "LISTEN, FIN ACK SEQ70k", listen, rcv_fin_ack ~seq:s2 (),  listen, Some (exp_rst ());
    ]

let rttinf1 = State.{
    t_rttupdated = 1 ;
    tf_srtt_valid = true ;
    t_srtt = 0L ;
    t_rttvar = 0L ;
    t_rttmin = Duration.of_ms 30 ;
    t_lastrtt = Some 0L ;
    t_lastshift =  Some 0 ;
    t_wassyn = false
  }

let test_syn_sent =
  let syn_sent =
    let tcp', _id, _signal, _out =
      Result.get_ok
        (User.connect ~src:my_ip ~src_port:listen_port ~dst:your_ip
           ~dst_port:src_port tcp (Mtime.of_uint64_ns 0L))
    in
    let conn = State.CM.find quad tcp'.connections in
    assert (conn.tcp_state = Syn_sent);
    tcp'
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.incr initial_seq
  and s2 = Sequence.addi initial_seq 70000
  in
  let established ?(irs = initial_seq) () =
    let rcv_adv = Sequence.addi irs 65536 in
    let irs' = Sequence.incr irs in
    let conn = State.CM.find quad syn_sent.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_una = Sequence.incr cb.snd_una ;
               snd_wl1 = irs' ;
               snd_wl2 = Sequence.incr rng_seq ;
               snd_cwnd = 2144 ;
               rcv_nxt = irs' ;
               irs ;
               rcv_adv ;
               last_ack_sent = irs' ;
               t_rttseg = None ;
               tt_conn_est = None ;
               tt_rexmt = None ;
               t_rttinf = rttinf1 }
    in
    let conn' = { conn with
                  tcp_state = Established ;
                  control_block = cb ;
                  rcvbufsize = 65928 ;
                  sndbufsize = 33232 }
    in
    { syn_sent with connections = State.CM.add quad conn' syn_sent.connections }
  in
  let s' = Sequence.incr rng_seq in
  (* TODO missing from model:
     - deliver-in-7c/7d (RST in SYN_SENT)
     - deliver-in-2a (unacceptable ACK get RST, boring segments are ignored)
     - deliver-in-2b simultaneous open -> SYN_RECEIVED (syn+ack out) *)
  (* TODO missing from RFC 9293 3.7.10.3:
     - if ACK is set, and ACK <= ISS or ACK > snd_nxt, send a RST (unless RST is set - if so, drop segment)
     - if RST is set, do blind reset check (seq = rcv_nxt)
       - if RST is set and ACK acceptable, signal user "connection reset", drop segment, enter CLOSED state *)
  List.map test_state_incoming_segment
    [
      (* name,                       state, receive seg,                     out state, out segment *)
      "SYN SENT, NOTHING" ,       syn_sent, rcv_no (),                       syn_sent, None;
      "SYN SENT, NO, DATA",       syn_sent, rcv_no ~payload (),              syn_sent, None;

      "SYN SENT, ACK",            syn_sent, rcv_ack (),                      syn_sent, None;
      "SYN SENT, ACK, DATA",      syn_sent, rcv_ack ~payload (),             syn_sent, None;

      "SYN SENT, RST",            syn_sent, rcv_rst (),                      syn_sent, None;
      "SYN SENT, RST, DATA",      syn_sent, rcv_rst ~payload (),             syn_sent, None;
      "SYN SENT, RST SEQ0",       syn_sent, rcv_rst ~seq:s0 (),              syn_sent, None;
      "SYN SENT, RST SEQ+",       syn_sent, rcv_rst ~seq:s1 (),              syn_sent, None;
      "SYN SENT, RST SEQ70k",     syn_sent, rcv_rst ~seq:s2 (),              syn_sent, None;
      "SYN SENT, RST+ACK",        syn_sent, rcv_rst_ack (),                  syn_sent, None;
      "SYN SENT, RST+ACK, DATA",  syn_sent, rcv_rst_ack ~payload (),         syn_sent, None;
      "SYN SENT, RST+ACK SEQ0",   syn_sent, rcv_rst_ack ~seq:s0 (),          syn_sent, None;
      "SYN SENT, RST+ACK SEQ+",   syn_sent, rcv_rst_ack ~seq:s1 (),          syn_sent, None;
      "SYN SENT, RST+ACK SEQ70k", syn_sent, rcv_rst_ack ~seq:s2 (),          syn_sent, None;

      "SYN SENT, SYN",            syn_sent, rcv_syn (),                      syn_sent, None;
      "SYN SENT, SYN, DATA",      syn_sent, rcv_syn ~payload (),             syn_sent, None;
      "SYN SENT, SYN SEQ0",       syn_sent, rcv_syn ~seq:s0 (),              syn_sent, None;
      "SYN SENT, SYN SEQ+",       syn_sent, rcv_syn ~seq:s1 (),              syn_sent, None;
      "SYN SENT, SYN SEQ70k",     syn_sent, rcv_syn ~seq:s2 (),              syn_sent, None;
      "SYN SENT, SYN ACK",        syn_sent, rcv_syn_ack ~ack:s' (),          established (), Some (exp_ack ~seq:s' ());
      "SYN SENT, SYN ACK, DATA",  syn_sent, rcv_syn_ack ~ack:s' ~payload (), established (), Some (exp_ack ~seq:s' ());
      "SYN SENT, SYN ACK SEQ0",   syn_sent, rcv_syn_ack ~ack:s' ~seq:s0 (),  established ~irs:s0 (), Some (exp_ack ~seq:s' ~ack:(Sequence.incr s0) ());
      "SYN SENT, SYN ACK SEQ+",   syn_sent, rcv_syn_ack ~ack:s' ~seq:s1 (),  established ~irs:s1 (), Some (exp_ack ~seq:s' ~ack:(Sequence.addi initial_seq 2) ());
      "SYN SENT, SYN ACK SEQ70k", syn_sent, rcv_syn_ack ~ack:s' ~seq:s2 (),  established ~irs:(Sequence.of_int32 70042l) (), Some (exp_ack ~seq:s' ~ack:(Sequence.of_int32 70043l) ());

      "SYN SENT, FIN",            syn_sent, rcv_fin (),                      syn_sent, None;
      "SYN SENT, FIN, DATA",      syn_sent, rcv_fin ~payload (),             syn_sent, None;
      "SYN SENT, FIN SEQ0",       syn_sent, rcv_fin ~seq:s0 (),              syn_sent, None;
      "SYN SENT, FIN SEQ+",       syn_sent, rcv_fin ~seq:s1 (),              syn_sent, None;
      "SYN SENT, FIN SEQ70k",     syn_sent, rcv_fin ~seq:s2 (),              syn_sent, None;
      "SYN SENT, FIN ACK",        syn_sent, rcv_fin_ack (),                  syn_sent, None;
      "SYN SENT, FIN ACK, DATA",  syn_sent, rcv_fin_ack ~payload (),         syn_sent, None;
      "SYN SENT, FIN ACK SEQ0",   syn_sent, rcv_fin_ack ~seq:s0 (),          syn_sent, None;
      "SYN SENT, FIN ACK SEQ+",   syn_sent, rcv_fin_ack ~seq:s1 (),          syn_sent, None;
      "SYN SENT, FIN ACK SEQ70k", syn_sent, rcv_fin_ack ~seq:s2 (),          syn_sent, None;
    ]

let test_syn_rcvd =
  let syn_rcvd =
    let syn = { basic_seg with flag = Some `Syn ; seq = initial_seq } in
    let tcp, _ = Input.handle_segment tcp_listen (Mtime.of_uint64_ns 0L) quad syn in
    let conn = State.CM.find quad tcp.connections in
    assert (conn.tcp_state = Syn_received);
    tcp
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.incr initial_seq
  and s1' = Sequence.addi initial_seq 2
  and s2 = Sequence.addi initial_seq 70000
  in
  let established =
    let conn = State.CM.find quad syn_rcvd.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_una = Sequence.incr cb.snd_una ;
               snd_wl1 = Sequence.incr initial_seq ;
               snd_wl2 = Sequence.incr rng_seq ;
             }
    in
    let conn' = { conn with
                  tcp_state = Established ;
                  control_block = cb }
    in
    { syn_rcvd with connections = State.CM.add quad conn' syn_rcvd.connections }
  in
  let s' = Sequence.incr rng_seq in
  let s'' = Sequence.addi rng_seq 2 in
  List.map test_state_incoming_segment
    [
      (* name,                        state, receive seg,                             out state, out segment *)
      "SYN RCVD, NOTHING" ,        syn_rcvd, rcv_no ~seq:s1 (),                       syn_rcvd, None;
      "SYN RCVD, NO, DATA",        syn_rcvd, rcv_no ~seq:s1 ~payload (),              syn_rcvd, None;

      "SYN RCVD, ACK",             syn_rcvd, rcv_ack ~seq:s1 ~ack:s' (),              established, None;
      "SYN RCVD, ACK-",            syn_rcvd, rcv_ack ~seq:s1 (),                      tcp_listen, Some (exp_rst ()); (* TODO: this looks wrong *)
      "SYN RCVD, ACK+",            syn_rcvd, rcv_ack ~seq:s1 ~ack:s'' (),             tcp_listen, Some (exp_rst ~seq:(Sequence.addi rng_seq 2) ()); (* TODO: this looks wrong *)
      "SYN RCVD, ACK, DATA",       syn_rcvd, rcv_ack ~seq:s1 ~ack:s' ~payload (),     established, None;

      "SYN RCVD, RST",             syn_rcvd, rcv_rst ~seq:s1 (),                      tcp_listen, None;
      "SYN RCVD, RST, DATA",       syn_rcvd, rcv_rst ~seq:s1 ~payload (),             tcp_listen, None;
      "SYN RCVD, RST SEQ0",        syn_rcvd, rcv_rst ~seq:s0 (),                      syn_rcvd, None;
      "SYN RCVD, RST SEQ+",        syn_rcvd, rcv_rst ~seq:s1' (),                     syn_rcvd, None;
      "SYN RCVD, RST SEQ70k",      syn_rcvd, rcv_rst ~seq:s2 (),                      syn_rcvd, None;
      "SYN RCVD, RST ACK",         syn_rcvd, rcv_rst_ack ~seq:s1 (),                  tcp_listen, None;
      "SYN RCVD, RST ACK, DATA",   syn_rcvd, rcv_rst_ack ~seq:s1 ~payload (),         tcp_listen, None;
      "SYN RCVD, RST ACK SEQ0",    syn_rcvd, rcv_rst_ack ~seq:s0 (),                  syn_rcvd, None;
      "SYN RCVD, RST ACK SEQ+",    syn_rcvd, rcv_rst_ack ~seq:s1' (),                 syn_rcvd, None;
      "SYN RCVD, RST ACK SEQ70k",  syn_rcvd, rcv_rst_ack ~seq:s2 (),                  syn_rcvd, None;
      "SYN RCVD, RST ACK+",        syn_rcvd, rcv_rst_ack ~seq:s1 ~ack:s' (),          tcp_listen, None;
      "SYN RCVD, RST ACK+ SEQ0",   syn_rcvd, rcv_rst_ack ~seq:s0 ~ack:s' (),          syn_rcvd, None;
      "SYN RCVD, RST ACK+ SEQ+",   syn_rcvd, rcv_rst_ack ~seq:s1' ~ack:s' (),         syn_rcvd, None;
      "SYN RCVD, RST ACK+ SEQ70k", syn_rcvd, rcv_rst_ack ~seq:s2 ~ack:s' (),          syn_rcvd, None;

      (* TODO validate the SYN/SYN+ACK/FIN/FIN+ACK transitions: should they send a challenge ACK? *)
      "SYN RCVD, SYN",             syn_rcvd, rcv_syn ~seq:s1 (),                      syn_rcvd, None;
      "SYN RCVD, SYN, DATA",       syn_rcvd, rcv_syn ~seq:s1 ~payload (),             syn_rcvd, None;
      "SYN RCVD, SYN SEQ0",        syn_rcvd, rcv_syn ~seq:s0 (),                      syn_rcvd, None;
      "SYN RCVD, SYN SEQ+",        syn_rcvd, rcv_syn ~seq:s1' (),                     syn_rcvd, None;
      "SYN RCVD, SYN SEQ70k",      syn_rcvd, rcv_syn ~seq:s2 (),                      syn_rcvd, None;
      "SYN RCVD, SYN ACK",         syn_rcvd, rcv_syn_ack ~seq:s1 ~ack:s' (),          syn_rcvd, None;
      "SYN RCVD, SYN ACK, DATA",   syn_rcvd, rcv_syn_ack ~seq:s1 ~ack:s' ~payload (), syn_rcvd, None;
      "SYN RCVD, SYN ACK SEQ0",    syn_rcvd, rcv_syn_ack ~seq:s0 ~ack:s' (),          syn_rcvd, None;
      "SYN RCVD, SYN ACK SEQ+",    syn_rcvd, rcv_syn_ack ~seq:s1' ~ack:s' (),         syn_rcvd, None;
      "SYN RCVD, SYN ACK SEQ70k",  syn_rcvd, rcv_syn_ack ~seq:s2 ~ack:s' (),          syn_rcvd, None;

      "SYN RCVD, FIN",             syn_rcvd, rcv_fin ~seq:s1 (),                      syn_rcvd, None;
      "SYN RCVD, FIN, DATA",       syn_rcvd, rcv_fin ~seq:s1 ~payload (),             syn_rcvd, None;
      "SYN RCVD, FIN SEQ0",        syn_rcvd, rcv_fin ~seq:s0 (),                      syn_rcvd, None;
      "SYN RCVD, FIN SEQ+",        syn_rcvd, rcv_fin ~seq:s1' (),                     syn_rcvd, None;
      "SYN RCVD, FIN SEQ70k",      syn_rcvd, rcv_fin ~seq:s2 (),                      syn_rcvd, None;
      "SYN RCVD, FIN ACK",         syn_rcvd, rcv_fin_ack ~seq:s1 ~ack:s' (),          syn_rcvd, None;
      "SYN RCVD, FIN ACK, DATA",   syn_rcvd, rcv_fin_ack ~seq:s1 ~ack:s' ~payload (), syn_rcvd, None;
      "SYN RCVD, FIN ACK SEQ0",    syn_rcvd, rcv_fin_ack ~seq:s0 ~ack:s' (),          syn_rcvd, None;
      "SYN RCVD, FIN ACK SEQ+",    syn_rcvd, rcv_fin_ack ~seq:s1' ~ack:s' (),         syn_rcvd, None;
      "SYN RCVD, FIN ACK SEQ70k",  syn_rcvd, rcv_fin_ack ~seq:s2 ~ack:s' (),          syn_rcvd, None;
    ]

let to_established ~now =
  let tcp = State.start_listen tcp listen_port in
  let syn = { basic_seg with flag = Some `Syn ; seq = initial_seq } in
  let tcp, _ = Input.handle_segment tcp now quad syn in
  let ack = { basic_seg with seq = Sequence.incr initial_seq ;
                             ack = Some (Sequence.incr rng_seq) ;
                             window = 1 lsl 16 - 1 } in
  let tcp, _ = Input.handle_segment tcp now quad ack in
  let conn = State.CM.find quad tcp.connections in
  assert (conn.tcp_state = Established);
  tcp

let test_established =
  let established = to_established ~now:(Mtime.of_uint64_ns 0L) in
  let est_shrink len =
    let conn = State.CM.find quad established.State.connections in
    let cb = conn.control_block in
    let tt_delack =
      Some (Timers.timer (Mtime.of_uint64_ns 0L) () (Duration.of_ms 100))
    in
    let cb = { cb with
               rcv_nxt = Sequence.addi cb.rcv_nxt len ;
               rcv_wnd = cb.rcv_wnd - len ;
               tt_delack }
    in
    let rcvq = Rope.of_string (String.make len '\000') in
    let conn' = { conn with control_block = cb; rcvq } in
    { established with connections = State.CM.add quad conn' established.connections }
  in
  let est_adj =
    let conn = State.CM.find quad established.State.connections in
    let cb = conn.control_block in
    let cb = { cb with snd_wnd = 0 ; snd_wl1 = Sequence.incr cb.snd_wl1 } in
    let conn' = { conn with control_block = cb } in
    { established with connections = State.CM.add quad conn' established.connections }
  in
  let close_wait len =
    let conn = State.CM.find quad established.connections in
    let cb = conn.control_block in
    let cb = { cb with
               rcv_wnd = cb.rcv_wnd - 1 - len ;
               rcv_nxt = Sequence.addi cb.rcv_nxt (1 + len) ;
               last_ack_sent = Sequence.addi cb.last_ack_sent (1 + len) }
    in
    let conn' = { conn with
                  tcp_state = Close_wait ;
                  cantrcvmore = true ;
                  control_block = cb ;
                  rcvq = Rope.of_string (String.make len '\000') }
    in
    { established with connections = State.CM.add quad conn' established.connections }
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.incr initial_seq
  and s1' = Sequence.addi initial_seq 2
  and s2 = Sequence.addi initial_seq 70000
  in
  let s' = Sequence.incr rng_seq in
  let s'' = Sequence.addi rng_seq 2 in
  List.map test_state_incoming_segment
    [
      (* name,                              state, receive seg,                             out state, out segment *)
      "ESTABLISHED, NOTHING" ,        established, rcv_no ~seq:s1 (),                       established, None;
      "ESTABLISHED, NO, DATA",        established, rcv_no ~seq:s1 ~payload (),              established, None;

      "ESTABLISHED, ACK",             established, rcv_ack ~seq:s1 ~ack:s' (),              established, None;
      "ESTABLISHED, ACK-",            established, rcv_ack ~seq:s1 (),                      established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, ACK+",            established, rcv_ack ~seq:s1 ~ack:s'' (),             established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, ACK, DATA",       established, rcv_ack ~seq:s1 ~ack:s' ~payload (),     est_shrink 20, None;

      (* TODO: should we rather drop RST without ACK (or with wrong ACK)? *)
      "ESTABLISHED, RST",             established, rcv_rst ~seq:s1 (),                      tcp_listen, None;
      "ESTABLISHED, RST, DATA",       established, rcv_rst ~seq:s1 ~payload (),             tcp_listen, None;
      "ESTABLISHED, RST SEQ0",        established, rcv_rst ~seq:s0 (),                      established, None;
      "ESTABLISHED, RST SEQ+",        established, rcv_rst ~seq:s1' (),                     established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, RST SEQ70k",      established, rcv_rst ~seq:s2 (),                      established, None;
      "ESTABLISHED, RST ACK",         established, rcv_rst_ack ~seq:s1 ~ack:s' (),          tcp_listen, None;
      "ESTABLISHED, RST ACK, DATA",   established, rcv_rst_ack ~seq:s1 ~ack:s' ~payload (), tcp_listen, None;
      "ESTABLISHED, RST ACK SEQ0",    established, rcv_rst_ack ~seq:s0 ~ack:s' (),          established, None;
      "ESTABLISHED, RST ACK SEQ+",    established, rcv_rst_ack ~seq:s1' ~ack:s' (),         established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, RST ACK SEQ70k",  established, rcv_rst_ack ~seq:s2 ~ack:s' (),          established, None;
      "ESTABLISHED, RST ACK+",        established, rcv_rst_ack ~seq:s1 ~ack:s'' (),         tcp_listen, None;
      "ESTABLISHED, RST ACK+ SEQ0",   established, rcv_rst_ack ~seq:s0 ~ack:s'' (),         established, None;
      "ESTABLISHED, RST ACK+ SEQ+",   established, rcv_rst_ack ~seq:s1' ~ack:s'' (),        established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, RST ACK+ SEQ70k", established, rcv_rst_ack ~seq:s2 ~ack:s'' (),         established, None;

      "ESTABLISHED, SYN",             established, rcv_syn ~seq:s1 (),                      established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN, DATA",       established, rcv_syn ~seq:s1 ~payload (),             established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN SEQ0",        established, rcv_syn ~seq:s0 (),                      established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN SEQ+",        established, rcv_syn ~seq:s1' (),                     established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN SEQ70k",      established, rcv_syn ~seq:s2 (),                      established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK",         established, rcv_syn_ack ~seq:s1 ~ack:s' (),          established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK, DATA",   established, rcv_syn_ack ~seq:s1 ~ack:s' ~payload (), established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK SEQ0",    established, rcv_syn_ack ~seq:s0 ~ack:s' (),          established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK SEQ+",    established, rcv_syn_ack ~seq:s1' ~ack:s' (),         established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK SEQ70k",  established, rcv_syn_ack ~seq:s2 ~ack:s' (),          established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK+",        established, rcv_syn_ack ~seq:s1 ~ack:s'' (),         established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK+ SEQ0",   established, rcv_syn_ack ~seq:s0 ~ack:s'' (),         established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK+ SEQ+",   established, rcv_syn_ack ~seq:s1' ~ack:s'' (),        established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, SYN ACK+ SEQ70k", established, rcv_syn_ack ~seq:s2 ~ack:s'' (),         established, Some (exp_ack ~seq:s' ());

      "ESTABLISHED, FIN",             established, rcv_fin ~seq:s1 (),                      established, None;
      "ESTABLISHED, FIN, DATA",       established, rcv_fin ~seq:s1 ~payload (),             established, None;
      "ESTABLISHED, FIN 0",           established, rcv_fin ~seq:s0 (),                      established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, FIN 1",           established, rcv_fin ~seq:s1' (),                     established, None;
      "ESTABLISHED, FIN 2",           established, rcv_fin ~seq:s2 (),                      established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, FIN ACK",         established, rcv_fin_ack ~seq:s1 ~ack:s' (),          close_wait 0, Some (exp_ack ~seq:s' ~ack:s1' ());
      "ESTABLISHED, FIN ACK, DATA",   established, rcv_fin_ack ~seq:s1 ~ack:s' ~payload (), close_wait 20, Some (exp_ack ~seq:s' ~ack:(Sequence.addi initial_seq 22) ());
      "ESTABLISHED, FIN ACK SEQ0",    established, rcv_fin_ack ~seq:s0 ~ack:s' (),          established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, FIN ACK SEQ+",    established, rcv_fin_ack ~seq:s1' ~ack:s' (),         est_adj, Some (exp_ack ~seq:s' ()); (* TODO not sure about the out state here *)
      "ESTABLISHED, FIN ACK SEQ70k",  established, rcv_fin_ack ~seq:s2 ~ack:s' (),          established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, FIN ACK+",        established, rcv_fin_ack ~seq:s1 ~ack:s'' (),         established, Some (exp_ack ~seq:s' ~ack:s1 ());
      "ESTABLISHED, FIN ACK+ SEQ0",   established, rcv_fin_ack ~seq:s0 ~ack:s'' (),         established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, FIN ACK+ SEQ+",   established, rcv_fin_ack ~seq:s1' ~ack:s'' (),        established, Some (exp_ack ~seq:s' ());
      "ESTABLISHED, FIN ACK+ SEQ70k", established, rcv_fin_ack ~seq:s2 ~ack:s'' (),         established, Some (exp_ack ~seq:s' ());
    ]

let to_fin_wait_1 ~now =
  let est = to_established ~now in
  match User.close est now quad with
  | Ok (fw1, _, _) ->
    let conn = State.CM.find quad fw1.connections in
    assert (conn.tcp_state = Fin_wait_1);
    fw1
  | Error _ -> assert false

let test_fin_wait_1 =
  let fin_wait_1 = to_fin_wait_1 ~now:(Mtime.of_uint64_ns 0L) in
  let fin_wait_2 =
    let conn = State.CM.find quad fin_wait_1.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_una = Sequence.incr cb.snd_una ;
               snd_wl2 = Sequence.incr cb.snd_wl2 ;
               snd_wnd = 0 ;
               snd_cwnd = 2680 ;
               tt_rexmt = None ;
               tt_fin_wait_2 = Some (Timers.timer (Mtime.of_uint64_ns 0L) () (Duration.of_sec 600)) ;
               t_rttinf = rttinf1 ;
               t_rttseg = None }
    in
    let conn' = { conn with control_block = cb ; tcp_state = Fin_wait_2 } in
    { fin_wait_1 with connections = State.CM.add quad conn' fin_wait_1.connections }
  in
  let fin_wait_2_shrink len =
    let conn = State.CM.find quad fin_wait_2.State.connections in
    let cb = conn.control_block in
    let tt_delack =
      Some (Timers.timer (Mtime.of_uint64_ns 0L) () (Duration.of_ms 100))
    in
    let cb = { cb with
               rcv_nxt = Sequence.addi cb.rcv_nxt len ;
               rcv_wnd = cb.rcv_wnd - len ;
               tt_delack }
    in
    let rcvq = Rope.of_string (String.make len '\000') in
    let conn' = { conn with control_block = cb; rcvq } in
    { fin_wait_2 with connections = State.CM.add quad conn' fin_wait_2.connections }
  in
  let fin_wait_2_wl1 =
    let conn = State.CM.find quad fin_wait_2.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { fin_wait_2 with connections = State.CM.add quad conn' fin_wait_2.connections }
  in
  let time_wait =
    let conn = State.CM.find quad fin_wait_1.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_una = Sequence.incr cb.snd_una ;
               snd_wl2 = Sequence.incr cb.snd_wl2 ;
               snd_wnd = 0 ;
               snd_cwnd = 2680 ;
               rcv_nxt = Sequence.incr cb.rcv_nxt ;
               rcv_wnd = cb.rcv_wnd - 1 ;
               last_ack_sent = Sequence.incr cb.last_ack_sent ;
               tt_rexmt = None ;
               tt_2msl = Some (Timers.timer (Mtime.of_uint64_ns 0L) () (Duration.of_sec 60)) ;
               t_rttinf = rttinf1 ;
               t_rttseg = None }
    in
    let conn' = { conn with control_block = cb ; tcp_state = Time_wait } in
    { fin_wait_1 with connections = State.CM.add quad conn' fin_wait_1.connections }
  in
  let fin_wait_1_wl1 =
    let conn = State.CM.find quad fin_wait_1.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
               snd_wnd = 0 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { fin_wait_1 with connections = State.CM.add quad conn' fin_wait_1.connections }
  in
  let time_wait_shrink len =
    let conn = State.CM.find quad time_wait.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               rcv_nxt = Sequence.addi cb.rcv_nxt len ;
               rcv_wnd = cb.rcv_wnd - len ;
               last_ack_sent = Sequence.addi cb.last_ack_sent len }
    in
    let rcvq = Rope.of_string (String.make len '\000') in
    let conn' = { conn with control_block = cb; rcvq } in
    { time_wait with connections = State.CM.add quad conn' time_wait.connections }
  in
  let closing =
    let conn = State.CM.find quad fin_wait_1.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               rcv_wnd = cb.rcv_wnd - 1;
               rcv_nxt = Sequence.incr cb.rcv_nxt;
               last_ack_sent = Sequence.incr cb.last_ack_sent;
             }
    in
    let conn' = { conn with tcp_state = Closing ; control_block = cb } in
    { fin_wait_1 with connections = State.CM.add quad conn' fin_wait_1.connections }
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.incr initial_seq
  and s1' = Sequence.addi initial_seq 2
  and s2 = Sequence.addi initial_seq 70000
  in
  let s' = Sequence.incr rng_seq in
  let s'' = Sequence.addi rng_seq 2 in
  let s''' = Sequence.addi rng_seq 3 in
  List.map test_state_incoming_segment
    [
      (* name,                            state, receive seg,                               out state, out segment *)
      "FIN WAIT 1, NOTHING" ,        fin_wait_1, rcv_no ~seq:s1 (),                         fin_wait_1, None;
      "FIN WAIT 1, NO, DATA",        fin_wait_1, rcv_no ~seq:s1 ~payload (),                fin_wait_1, None;

      "FIN WAIT 1, ACK",             fin_wait_1, rcv_ack ~seq:s1 ~ack:s'' (),               fin_wait_2, None;
      "FIN WAIT 1, ACK-",            fin_wait_1, rcv_ack ~seq:s1 ~ack:s' (),                fin_wait_1, None;
      "FIN WAIT 1, ACK+",            fin_wait_1, rcv_ack ~seq:s1 ~ack:s''' (),              fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, ACK, DATA",       fin_wait_1, rcv_ack ~seq:s1 ~ack:s'' ~payload (),      fin_wait_2_shrink 20, None;

      (* TODO again. RST without ACK - drop? *)
      "FIN WAIT 1, RST",             fin_wait_1, rcv_rst ~seq:s1 (),                        tcp_listen, None;
      "FIN WAIT 1, RST, DATA",       fin_wait_1, rcv_rst ~seq:s1 ~payload (),               tcp_listen, None;
      "FIN WAIT 1, RST SEQ0",        fin_wait_1, rcv_rst ~seq:s0 (),                        fin_wait_1, None;
      "FIN WAIT 1, RST SEQ+",        fin_wait_1, rcv_rst ~seq:s1' (),                       fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, RST SEQ70k",      fin_wait_1, rcv_rst ~seq:s2 (),                        fin_wait_1, None;
      "FIN WAIT 1, RST ACK",         fin_wait_1, rcv_rst_ack ~seq:s1 ~ack:s'' (),           tcp_listen, None;
      "FIN WAIT 1, RST ACK, DATA",   fin_wait_1, rcv_rst_ack ~seq:s1 ~ack:s'' ~payload (),  tcp_listen, None;
      "FIN WAIT 1, RST ACK SEQ0",    fin_wait_1, rcv_rst_ack ~seq:s0 ~ack:s'' (),           fin_wait_1, None;
      "FIN WAIT 1, RST ACK SEQ+",    fin_wait_1, rcv_rst_ack ~seq:s1' ~ack:s'' (),          fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, RST ACK SEQ70k",  fin_wait_1, rcv_rst_ack ~seq:s2 ~ack:s'' (),           fin_wait_1, None;
      "FIN WAIT 1, RST ACK+",        fin_wait_1, rcv_rst_ack ~seq:s1 ~ack:s''' (),          tcp_listen, None;
      "FIN WAIT 1, RST ACK+ SEQ0",   fin_wait_1, rcv_rst_ack ~seq:s0 ~ack:s''' (),          fin_wait_1, None;
      "FIN WAIT 1, RST ACK+ SEQ+",   fin_wait_1, rcv_rst_ack ~seq:s1' ~ack:s''' (),         fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, RST ACK+ SEQ70k", fin_wait_1, rcv_rst_ack ~seq:s2 ~ack:s''' (),          fin_wait_1, None;
      "FIN WAIT 1, RST ACK-",        fin_wait_1, rcv_rst_ack ~seq:s1 ~ack:s' (),            tcp_listen, None;
      "FIN WAIT 1, RST ACK- SEQ0",   fin_wait_1, rcv_rst_ack ~seq:s0 ~ack:s' (),            fin_wait_1, None;
      "FIN WAIT 1, RST ACK- SEQ+",   fin_wait_1, rcv_rst_ack ~seq:s1' ~ack:s' (),           fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, RST ACK- SEQ70k", fin_wait_1, rcv_rst_ack ~seq:s2 ~ack:s' (),            fin_wait_1, None;

      (* TODO unsure why SYN/SYN,DATA/SYN1 are different from SYN0/SYN2 *)
      "FIN WAIT 1, SYN",             fin_wait_1, rcv_syn ~seq:s1 (),                        fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN, DATA",       fin_wait_1, rcv_syn ~seq:s1 ~payload (),               fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN SEQ0",        fin_wait_1, rcv_syn ~seq:s0 (),                        fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, SYN SEQ+",        fin_wait_1, rcv_syn ~seq:s1' (),                       fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN SEQ70k",      fin_wait_1, rcv_syn ~seq:s2 (),                        fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, SYN ACK",         fin_wait_1, rcv_syn_ack ~seq:s1 ~ack:s'' (),           fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN ACK, DATA",   fin_wait_1, rcv_syn_ack ~seq:s1 ~ack:s'' ~payload (),  fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN ACK SEQ0",    fin_wait_1, rcv_syn_ack ~seq:s0 ~ack:s'' (),           fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, SYN ACK SEQ+",    fin_wait_1, rcv_syn_ack ~seq:s1' ~ack:s'' (),          fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN ACK SEQ70k",  fin_wait_1, rcv_syn_ack ~seq:s2 ~ack:s'' (),           fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, SYN ACK+",        fin_wait_1, rcv_syn_ack ~seq:s1 ~ack:s''' (),          fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN ACK+ SEQ0",   fin_wait_1, rcv_syn_ack ~seq:s0 ~ack:s''' (),          fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, SYN ACK+ SEQ+",   fin_wait_1, rcv_syn_ack ~seq:s1' ~ack:s''' (),         fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN ACK+ SEQ70k", fin_wait_1, rcv_syn_ack ~seq:s2 ~ack:s''' (),          fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, SYN ACK-",        fin_wait_1, rcv_syn_ack ~seq:s1 ~ack:s' (),            fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN ACK- SEQ0",   fin_wait_1, rcv_syn_ack ~seq:s0 ~ack:s' (),            fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, SYN ACK- SEQ+",   fin_wait_1, rcv_syn_ack ~seq:s1' ~ack:s' (),           fin_wait_1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 1, SYN ACK- SEQ70k", fin_wait_1, rcv_syn_ack ~seq:s2 ~ack:s' (),            fin_wait_1, Some (exp_fin_ack ~seq:s' ());

      (* TODO strange FIN 0/FIN 2/FIN+ACK 1 - and no closing (FIN+ACK. 1) *)
      "FIN WAIT 1, FIN",             fin_wait_1, rcv_fin ~seq:s1 (),                        fin_wait_1, None;
      "FIN WAIT 1, FIN, DATA",       fin_wait_1, rcv_fin ~seq:s1 ~payload (),               fin_wait_1, None;
      "FIN WAIT 1, FIN SEQ0",        fin_wait_1, rcv_fin ~seq:s0 (),                        fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN SEQ+",        fin_wait_1, rcv_fin ~seq:s1' (),                       fin_wait_1, None;
      "FIN WAIT 1, FIN SEQ70k",      fin_wait_1, rcv_fin ~seq:s2 (),                        fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK",         fin_wait_1, rcv_fin_ack ~seq:s1 ~ack:s'' (),           time_wait, Some (exp_ack ~seq:s'' ~ack:s1' ());
      "FIN WAIT 1, FIN ACK, DATA",   fin_wait_1, rcv_fin_ack ~seq:s1 ~ack:s'' ~payload (),  time_wait_shrink 20, Some (exp_ack ~seq:s'' ~ack:(Sequence.addi initial_seq 22) ());
      "FIN WAIT 1, FIN ACK SEQ0",    fin_wait_1, rcv_fin_ack ~seq:s0 ~ack:s'' (),           fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK SEQ+",    fin_wait_1, rcv_fin_ack ~seq:s1' ~ack:s'' (),          fin_wait_2_wl1, Some (exp_ack ~seq:s'' ()); (* TODO not sure about the out state here *)
      "FIN WAIT 1, FIN ACK SEQ70k",  fin_wait_1, rcv_fin_ack ~seq:s2 ~ack:s'' (),           fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK+",        fin_wait_1, rcv_fin_ack ~seq:s1 ~ack:s''' (),          fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK+ SEQ0",   fin_wait_1, rcv_fin_ack ~seq:s0 ~ack:s''' (),          fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK+ SEQ+",   fin_wait_1, rcv_fin_ack ~seq:s1' ~ack:s''' (),         fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK+ SEQ70k", fin_wait_1, rcv_fin_ack ~seq:s2 ~ack:s''' (),          fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK-",        fin_wait_1, rcv_fin_ack ~seq:s1 ~ack:s' (),            closing, Some (exp_fin_ack ~seq:s' ~ack:s1' ());
      "FIN WAIT 1, FIN ACK- SEQ0",   fin_wait_1, rcv_fin_ack ~seq:s0 ~ack:s' (),            fin_wait_1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK- SEQ+",   fin_wait_1, rcv_fin_ack ~seq:s1' ~ack:s' (),           fin_wait_1_wl1, Some (exp_fin_ack ~seq:s' ());
      "FIN WAIT 1, FIN ACK- SEQ70k", fin_wait_1, rcv_fin_ack ~seq:s2 ~ack:s' (),            fin_wait_1, Some (exp_fin_ack ~seq:s' ());
    ]

let to_fin_wait_2 ~now =
  let fw1 = to_fin_wait_1 ~now in
  let seg = { basic_seg with seq = Sequence.incr initial_seq ; ack = Some (Sequence.addi rng_seq 2) } in
  let fw2, _ = Input.handle_segment fw1 (Mtime.of_uint64_ns 0L) quad seg in
  let conn = State.CM.find quad fw2.connections in
  assert (conn.tcp_state = Fin_wait_2);
  fw2

let test_fin_wait_2 =
  let fin_wait_2 = to_fin_wait_2 ~now:(Mtime.of_uint64_ns 0L) in
  let time_wait =
    let conn = State.CM.find quad fin_wait_2.State.connections in
    let cb = conn.control_block in
    let tt_2msl =
      Some (Timers.timer (Mtime.of_uint64_ns 0L) () (Duration.of_sec 60))
    in
    let cb = { cb with
               rcv_wnd = cb.rcv_wnd - 1;
               rcv_nxt = Sequence.incr cb.rcv_nxt;
               last_ack_sent = Sequence.incr cb.last_ack_sent;
               tt_2msl;
               tt_fin_wait_2 = None;
             }
    in
    let conn' = { conn with tcp_state = Time_wait ; control_block = cb } in
    { fin_wait_2 with connections = State.CM.add quad conn' fin_wait_2.connections }
  in
  let fin_wait_2_wl1 =
    let conn = State.CM.find quad fin_wait_2.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { fin_wait_2 with connections = State.CM.add quad conn' fin_wait_2.connections }
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.incr initial_seq
  and s1' = Sequence.addi initial_seq 2
  and s2 = Sequence.addi initial_seq 70000
  in
  let s'' = Sequence.addi rng_seq 2 in
  let s''' = Sequence.addi rng_seq 3 in
  let s'''' = Sequence.addi rng_seq 4 in
  List.map test_state_incoming_segment
    [
      (* name,                            state, receive seg,                               out state, out segment *)
      "FIN WAIT 2, NOTHING" ,        fin_wait_2, rcv_no ~seq:s1 (),                         fin_wait_2, None;
      "FIN WAIT 2, NO, DATA",        fin_wait_2, rcv_no ~seq:s1 ~payload (),                fin_wait_2, None;

      "FIN WAIT 2, ACK",             fin_wait_2, rcv_ack ~seq:s1 ~ack:s''' (),              fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, ACK-",            fin_wait_2, rcv_ack ~seq:s1 ~ack:s'' (),               fin_wait_2, None;
      "FIN WAIT 2, ACK+",            fin_wait_2, rcv_ack ~seq:s1 ~ack:s'''' (),             fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, ACK, DATA",       fin_wait_2, rcv_ack ~seq:s1 ~ack:s''' ~payload (),     fin_wait_2, Some (exp_ack ~seq:s'' ());

      (* TODO again. RST without ACK - drop? *)
      "FIN WAIT 2, RST",             fin_wait_2, rcv_rst ~seq:s1 (),                        tcp_listen, None;
      "FIN WAIT 2, RST, DATA",       fin_wait_2, rcv_rst ~seq:s1 ~payload (),               tcp_listen, None;
      "FIN WAIT 2, RST SEQ0",        fin_wait_2, rcv_rst ~seq:s0 (),                        fin_wait_2, None;
      "FIN WAIT 2, RST SEQ+",        fin_wait_2, rcv_rst ~seq:s1' (),                       fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, RST SEQ70k",      fin_wait_2, rcv_rst ~seq:s2 (),                        fin_wait_2, None;
      "FIN WAIT 2, RST ACK",         fin_wait_2, rcv_rst_ack ~seq:s1 ~ack:s''' (),          tcp_listen, None;
      "FIN WAIT 2, RST ACK, DATA",   fin_wait_2, rcv_rst_ack ~seq:s1 ~ack:s''' ~payload (), tcp_listen, None;
      "FIN WAIT 2, RST ACK SEQ0",    fin_wait_2, rcv_rst_ack ~seq:s0 ~ack:s''' (),          fin_wait_2, None;
      "FIN WAIT 2, RST ACK SEQ+",    fin_wait_2, rcv_rst_ack ~seq:s1' ~ack:s''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, RST ACK SEQ70k",  fin_wait_2, rcv_rst_ack ~seq:s2 ~ack:s''' (),          fin_wait_2, None;
      "FIN WAIT 2, RST ACK+",        fin_wait_2, rcv_rst_ack ~seq:s1 ~ack:s'''' (),         tcp_listen, None;
      "FIN WAIT 2, RST ACK+ SEQ0",   fin_wait_2, rcv_rst_ack ~seq:s0 ~ack:s'''' (),         fin_wait_2, None;
      "FIN WAIT 2, RST ACK+ SEQ+",   fin_wait_2, rcv_rst_ack ~seq:s1' ~ack:s'''' (),        fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, RST ACK+ SEQ70k", fin_wait_2, rcv_rst_ack ~seq:s2 ~ack:s'''' (),         fin_wait_2, None;
      "FIN WAIT 2, RST ACK-",        fin_wait_2, rcv_rst_ack ~seq:s1 ~ack:s'' (),           tcp_listen, None;
      "FIN WAIT 2, RST ACK- SEQ0",   fin_wait_2, rcv_rst_ack ~seq:s0 ~ack:s'' (),           fin_wait_2, None;
      "FIN WAIT 2, RST ACK- SEQ+",   fin_wait_2, rcv_rst_ack ~seq:s1' ~ack:s'' (),          fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, RST ACK- SEQ70k", fin_wait_2, rcv_rst_ack ~seq:s2 ~ack:s'' (),           fin_wait_2, None;

      "FIN WAIT 2, SYN",             fin_wait_2, rcv_syn ~seq:s1 (),                        fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN, DATA",       fin_wait_2, rcv_syn ~seq:s1 ~payload (),               fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN SEQ0",        fin_wait_2, rcv_syn ~seq:s0 (),                        fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN SEQ+",        fin_wait_2, rcv_syn ~seq:s1' (),                       fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN SEQ70k",      fin_wait_2, rcv_syn ~seq:s2 (),                        fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK",         fin_wait_2, rcv_syn_ack ~seq:s1 ~ack:s''' (),          fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK, DATA",   fin_wait_2, rcv_syn_ack ~seq:s1 ~ack:s''' ~payload (), fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK SEQ0",    fin_wait_2, rcv_syn_ack ~seq:s0 ~ack:s''' (),          fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK SEQ+",    fin_wait_2, rcv_syn_ack ~seq:s1' ~ack:s''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK SEQ70k",  fin_wait_2, rcv_syn_ack ~seq:s2 ~ack:s''' (),          fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK+",        fin_wait_2, rcv_syn_ack ~seq:s1 ~ack:s'''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK+ SEQ0",   fin_wait_2, rcv_syn_ack ~seq:s0 ~ack:s'''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK+ SEQ+",   fin_wait_2, rcv_syn_ack ~seq:s1' ~ack:s'''' (),        fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK+ SEQ70k", fin_wait_2, rcv_syn_ack ~seq:s2 ~ack:s'''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK-",        fin_wait_2, rcv_syn_ack ~seq:s1 ~ack:s'' (),           fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK- SEQ0",   fin_wait_2, rcv_syn_ack ~seq:s0 ~ack:s'' (),           fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK- SEQ+",   fin_wait_2, rcv_syn_ack ~seq:s1' ~ack:s'' (),          fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, SYN ACK- SEQ70k", fin_wait_2, rcv_syn_ack ~seq:s2 ~ack:s'' (),           fin_wait_2, Some (exp_ack ~seq:s'' ());

      "FIN WAIT 2, FIN",             fin_wait_2, rcv_fin ~seq:s1 (),                        fin_wait_2, None;
      "FIN WAIT 2, FIN, DATA",       fin_wait_2, rcv_fin ~seq:s1 ~payload (),               fin_wait_2, None;
      "FIN WAIT 2, FIN SEQ0",        fin_wait_2, rcv_fin ~seq:s0 (),                        fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN SEQ+",        fin_wait_2, rcv_fin ~seq:s1' (),                       fin_wait_2, None;
      "FIN WAIT 2, FIN SEQ70k",      fin_wait_2, rcv_fin ~seq:s2 (),                        fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK",         fin_wait_2, rcv_fin_ack ~seq:s1 ~ack:s''' (),          fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK, DATA",   fin_wait_2, rcv_fin_ack ~seq:s1 ~ack:s''' ~payload (), fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK SEQ0",    fin_wait_2, rcv_fin_ack ~seq:s0 ~ack:s''' (),          fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK SEQ+",    fin_wait_2, rcv_fin_ack ~seq:s1' ~ack:s''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK SEQ70k",  fin_wait_2, rcv_fin_ack ~seq:s2 ~ack:s''' (),          fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK+",        fin_wait_2, rcv_fin_ack ~seq:s1 ~ack:s'''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK+ SEQ0",   fin_wait_2, rcv_fin_ack ~seq:s0 ~ack:s'''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK+ SEQ+",   fin_wait_2, rcv_fin_ack ~seq:s1' ~ack:s'''' (),        fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK+ SEQ70k", fin_wait_2, rcv_fin_ack ~seq:s2 ~ack:s'''' (),         fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK-",        fin_wait_2, rcv_fin_ack ~seq:s1 ~ack:s'' (),           time_wait, Some (exp_ack ~seq:s'' ~ack:s1' ());
      "FIN WAIT 2, FIN ACK- SEQ0",   fin_wait_2, rcv_fin_ack ~seq:s0 ~ack:s'' (),           fin_wait_2, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK- SEQ+",   fin_wait_2, rcv_fin_ack ~seq:s1' ~ack:s'' (),          fin_wait_2_wl1, Some (exp_ack ~seq:s'' ());
      "FIN WAIT 2, FIN ACK- SEQ70k", fin_wait_2, rcv_fin_ack ~seq:s2 ~ack:s'' (),           fin_wait_2, Some (exp_ack ~seq:s'' ());
    ]

let to_closing ~now =
  let fw1 = to_fin_wait_1 ~now in
  let seg = { basic_seg with
              flag = Some `Fin ;
              seq = Sequence.incr initial_seq ;
              ack = Some rng_seq }
  in
  let c, _ = Input.handle_segment fw1 (Mtime.of_uint64_ns 0L) quad seg in
  let conn = State.CM.find quad c.connections in
  assert (conn.tcp_state = Closing);
  c

let test_closing =
  let closing = to_closing ~now:(Mtime.of_uint64_ns 0L) in
  let time_wait =
    let conn = State.CM.find quad closing.State.connections in
    let cb = conn.control_block in
    let tt_2msl =
      Some (Timers.timer (Mtime.of_uint64_ns 0L) () (Duration.of_sec 60))
    in
    let cb = { cb with
               snd_una = Sequence.incr cb.snd_una;
               snd_wl1 = Sequence.incr cb.snd_wl1;
               snd_wl2 = Sequence.incr cb.snd_wl2;
               snd_wnd = 0;
               snd_cwnd = 2680;
               rcv_wnd = cb.rcv_wnd + 1;
               tt_rexmt = None;
               tt_2msl;
               t_rttinf = rttinf1;
               t_rttseg = None;
             }
    in
    let conn' = { conn with tcp_state = Time_wait ; control_block = cb } in
    { closing with connections = State.CM.add quad conn' closing.connections }
  in
  let time_wait_wl1 =
    let conn = State.CM.find quad time_wait.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { time_wait with connections = State.CM.add quad conn' time_wait.connections }
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.addi initial_seq 2
  and s1' = Sequence.addi initial_seq 3
  and s2 = Sequence.addi initial_seq 70000
  in
  let s' = Sequence.addi rng_seq 1 in
  let s'' = Sequence.addi rng_seq 2 in
  let s''' = Sequence.addi rng_seq 3 in
  let s'''' = Sequence.addi rng_seq 4 in
  List.map test_state_incoming_segment
    [
      (* name,                      state, receive seg,                               out state, out segment *)
      "CLOSING, NOTHING" ,        closing, rcv_no ~seq:s1 (),                         closing, None;
      "CLOSING, NO, DATA",        closing, rcv_no ~seq:s1 ~payload (),                closing, None;

      "CLOSING, ACK",             closing, rcv_ack ~seq:s1 ~ack:s''' (),              closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, ACK-",            closing, rcv_ack ~seq:s1 ~ack:s'' (),               time_wait, None;
      "CLOSING, ACK+",            closing, rcv_ack ~seq:s1 ~ack:s'''' (),             closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, ACK, DATA",       closing, rcv_ack ~seq:s1 ~ack:s''' ~payload (),     closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());

      (* TODO again. RST without ACK - drop? *)
      "CLOSING, RST",             closing, rcv_rst ~seq:s1 (),                        tcp_listen, None;
      "CLOSING, RST, DATA",       closing, rcv_rst ~seq:s1 ~payload (),               tcp_listen, None;
      "CLOSING, RST SEQ0",        closing, rcv_rst ~seq:s0 (),                        closing, None;
      "CLOSING, RST SEQ+",        closing, rcv_rst ~seq:s1' (),                       closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, RST SEQ70k",      closing, rcv_rst ~seq:s2 (),                        closing, None;
      "CLOSING, RST ACK",         closing, rcv_rst_ack ~seq:s1 ~ack:s''' (),          tcp_listen, None;
      "CLOSING, RST ACK, DATA",   closing, rcv_rst_ack ~seq:s1 ~ack:s''' ~payload (), tcp_listen, None;
      "CLOSING, RST ACK SEQ0",    closing, rcv_rst_ack ~seq:s0 ~ack:s''' (),          closing, None;
      "CLOSING, RST ACK SEQ+",    closing, rcv_rst_ack ~seq:s1' ~ack:s''' (),         closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, RST ACK SEQ70k",  closing, rcv_rst_ack ~seq:s2 ~ack:s''' (),          closing, None;
      "CLOSING, RST ACK+",        closing, rcv_rst_ack ~seq:s1 ~ack:s'''' (),         tcp_listen, None;
      "CLOSING, RST ACK+ SEQ0",   closing, rcv_rst_ack ~seq:s0 ~ack:s'''' (),         closing, None;
      "CLOSING, RST ACK+ SEQ+",   closing, rcv_rst_ack ~seq:s1' ~ack:s'''' (),        closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, RST ACK+ SEQ70k", closing, rcv_rst_ack ~seq:s2 ~ack:s'''' (),         closing, None;
      "CLOSING, RST ACK-",        closing, rcv_rst_ack ~seq:s1 ~ack:s'' (),           tcp_listen, None;
      "CLOSING, RST ACK- SEQ0",   closing, rcv_rst_ack ~seq:s0 ~ack:s'' (),           closing, None;
      "CLOSING, RST ACK- SEQ+",   closing, rcv_rst_ack ~seq:s1' ~ack:s'' (),          closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, RST ACK- SEQ70k", closing, rcv_rst_ack ~seq:s2 ~ack:s'' (),           closing, None;

      "CLOSING, SYN",             closing, rcv_syn ~seq:s1 (),                        closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN, DATA",       closing, rcv_syn ~seq:s1 ~payload (),               closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN SEQ0",        closing, rcv_syn ~seq:s0 (),                        closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, SYN SEQ+",        closing, rcv_syn ~seq:s1' (),                       closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN SEQ70k",      closing, rcv_syn ~seq:s2 (),                        closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, SYN ACK",         closing, rcv_syn_ack ~seq:s1 ~ack:s''' (),          closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN ACK, DATA",   closing, rcv_syn_ack ~seq:s1 ~ack:s''' ~payload (), closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN ACK SEQ0",    closing, rcv_syn_ack ~seq:s0 ~ack:s''' (),          closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, SYN ACK SEQ+",    closing, rcv_syn_ack ~seq:s1' ~ack:s''' (),         closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN ACK SEQ70k",  closing, rcv_syn_ack ~seq:s2 ~ack:s''' (),          closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, SYN ACK+",        closing, rcv_syn_ack ~seq:s1 ~ack:s'''' (),         closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN ACK+ SEQ0",   closing, rcv_syn_ack ~seq:s0 ~ack:s'''' (),         closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, SYN ACK+ SEQ+",   closing, rcv_syn_ack ~seq:s1' ~ack:s'''' (),        closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN ACK+ SEQ70k", closing, rcv_syn_ack ~seq:s2 ~ack:s'''' (),         closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, SYN ACK-",        closing, rcv_syn_ack ~seq:s1 ~ack:s'' (),           closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN ACK- SEQ0",   closing, rcv_syn_ack ~seq:s0 ~ack:s'' (),           closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, SYN ACK- SEQ+",   closing, rcv_syn_ack ~seq:s1' ~ack:s'' (),          closing, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "CLOSING, SYN ACK- SEQ70k", closing, rcv_syn_ack ~seq:s2 ~ack:s'' (),           closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());

      "CLOSING, FIN",             closing, rcv_fin ~seq:s1 (),                        closing, None;
      "CLOSING, FIN, DATA",       closing, rcv_fin ~seq:s1 ~payload (),               closing, None;
      "CLOSING, FIN SEQ0",        closing, rcv_fin ~seq:s0 (),                        closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN SEQ+",        closing, rcv_fin ~seq:s1' (),                       closing, None;
      "CLOSING, FIN SEQ70k",      closing, rcv_fin ~seq:s2 (),                        closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK",         closing, rcv_fin_ack ~seq:s1 ~ack:s''' (),          closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK, DATA",   closing, rcv_fin_ack ~seq:s1 ~ack:s''' ~payload (), closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK SEQ0",    closing, rcv_fin_ack ~seq:s0 ~ack:s''' (),          closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK SEQ+",    closing, rcv_fin_ack ~seq:s1' ~ack:s''' (),         closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK SEQ70k",  closing, rcv_fin_ack ~seq:s2 ~ack:s''' (),          closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK+",        closing, rcv_fin_ack ~seq:s1 ~ack:s'''' (),         closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK+ SEQ0",   closing, rcv_fin_ack ~seq:s0 ~ack:s'''' (),         closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK+ SEQ+",   closing, rcv_fin_ack ~seq:s1' ~ack:s'''' (),        closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK+ SEQ70k", closing, rcv_fin_ack ~seq:s2 ~ack:s'''' (),         closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK-",        closing, rcv_fin_ack ~seq:s1 ~ack:s'' (),           time_wait, None;
      "CLOSING, FIN ACK- SEQ0",   closing, rcv_fin_ack ~seq:s0 ~ack:s'' (),           closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "CLOSING, FIN ACK- SEQ+",   closing, rcv_fin_ack ~seq:s1' ~ack:s'' (),          time_wait_wl1, None;
      "CLOSING, FIN ACK- SEQ70k", closing, rcv_fin_ack ~seq:s2 ~ack:s'' (),           closing, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
    ]

let to_time_wait ~now =
  let fw1 = to_fin_wait_1 ~now in
  let seg = { basic_seg with
              flag = Some `Fin ;
              seq = Sequence.incr initial_seq ;
              ack = Some (Sequence.addi rng_seq 2) }
  in
  let tw, _ = Input.handle_segment fw1 (Mtime.of_uint64_ns 0L) quad seg in
  let conn = State.CM.find quad tw.connections in
  assert (conn.tcp_state = Time_wait);
  tw

let test_time_wait =
  let time_wait = to_time_wait ~now:(Mtime.of_uint64_ns 0L) in
  let time_wait_wl1 =
    let conn = State.CM.find quad time_wait.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
               rcv_wnd = cb.rcv_wnd + 1 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { time_wait with connections = State.CM.add quad conn' time_wait.connections }
  in
  let time_wait_wl1' =
    let conn = State.CM.find quad time_wait.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.addi cb.snd_wl1 2 ;
               rcv_wnd = cb.rcv_wnd + 1 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { time_wait with connections = State.CM.add quad conn' time_wait.connections }
  in
  let syn_rcvd irs =
    let conn = State.CM.find quad time_wait.State.connections in
    let cb = conn.control_block in
    let rttinf = { cb.t_rttinf with
                   t_rttupdated = 0 ;
                   tf_srtt_valid = false ;
                   t_srtt = Duration.of_sec 3 ;
                   t_rttvar = 0L ;
                   t_lastrtt = None ;
                   t_lastshift = None }
    in
    let timer = Subr.start_tt_rexmt (Mtime.of_uint64_ns 0L) 0 false State.initial_cb.t_rttinf in
    let rcv_nxt = Sequence.incr irs in
    let rcv_adv = Sequence.addi irs (cb.rcv_wnd + 2) in
    let cb = { cb with
               snd_una = rng_seq ;
               snd_max = Sequence.incr rng_seq ;
               snd_nxt = Sequence.incr rng_seq ;
               snd_wl1 = Sequence.zero ;
               snd_wl2 = Sequence.zero ;
               snd_cwnd = 2144 ;
               rcv_wnd = cb.rcv_wnd + 1 ;
               rcv_nxt ;
               irs ;
               rcv_adv ;
               last_ack_sent = rcv_nxt ;
               tt_rexmt = timer ;
               tt_2msl = None ;
               t_rttseg = Some (Mtime.of_uint64_ns 0L, rng_seq) ;
               t_rttinf = rttinf }
    in
    let conn' = { conn with
                  control_block = cb ;
                  tcp_state = Syn_received ;
                  cantrcvmore = false ;
                  cantsndmore = false }
    in
    { time_wait with connections = State.CM.add quad conn' time_wait.connections }
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.addi initial_seq 2
  and s1' = Sequence.addi initial_seq 3
  and s1'' = Sequence.addi initial_seq 4
  and s2 = Sequence.addi initial_seq 70000
  in
  let s'' = Sequence.addi rng_seq 2 in
  let s''' = Sequence.addi rng_seq 3 in
  let s'''' = Sequence.addi rng_seq 4 in
  List.map test_state_incoming_segment
    [
      (* name,                          state, receive seg,                               out state, out segment *)
      "TIME WAIT, NOTHING" ,        time_wait, rcv_no ~seq:s1 (),                         time_wait, None;
      "TIME WAIT, NO, DATA",        time_wait, rcv_no ~seq:s1 ~payload (),                time_wait, None;

      "TIME WAIT, ACK",             time_wait, rcv_ack ~seq:s1 ~ack:s''' (),              time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, ACK-",            time_wait, rcv_ack ~seq:s1 ~ack:s'' (),               time_wait_wl1, None;
      "TIME WAIT, ACK+",            time_wait, rcv_ack ~seq:s1 ~ack:s'''' (),             time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, ACK, DATA",       time_wait, rcv_ack ~seq:s1 ~ack:s''' ~payload (),     time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());

      (* TODO again. RST without ACK - drop? *)
      "TIME WAIT, RST",             time_wait, rcv_rst ~seq:s1 (),                        tcp_listen, None;
      "TIME WAIT, RST, DATA",       time_wait, rcv_rst ~seq:s1 ~payload (),               tcp_listen, None;
      "TIME WAIT, RST SEQ0",        time_wait, rcv_rst ~seq:s0 (),                        time_wait, None;
      "TIME WAIT, RST SEQ+",        time_wait, rcv_rst ~seq:s1' (),                       time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, RST SEQ70k",      time_wait, rcv_rst ~seq:s2 (),                        time_wait, None;
      "TIME WAIT, RST ACK",         time_wait, rcv_rst_ack ~seq:s1 ~ack:s''' (),          tcp_listen, None;
      "TIME WAIT, RST ACK, DATA",   time_wait, rcv_rst_ack ~seq:s1 ~ack:s''' ~payload (), tcp_listen, None;
      "TIME WAIT, RST ACK SEQ0",    time_wait, rcv_rst_ack ~seq:s0 ~ack:s''' (),          time_wait, None;
      "TIME WAIT, RST ACK SEQ+",    time_wait, rcv_rst_ack ~seq:s1' ~ack:s''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, RST ACK SEQ70k",  time_wait, rcv_rst_ack ~seq:s2 ~ack:s''' (),          time_wait, None;
      "TIME WAIT, RST ACK+",        time_wait, rcv_rst_ack ~seq:s1 ~ack:s'''' (),         tcp_listen, None;
      "TIME WAIT, RST ACK+ SEQ0",   time_wait, rcv_rst_ack ~seq:s0 ~ack:s'''' (),         time_wait, None;
      "TIME WAIT, RST ACK+ SEQ+",   time_wait, rcv_rst_ack ~seq:s1' ~ack:s'''' (),        time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, RST ACK+ SEQ70k", time_wait, rcv_rst_ack ~seq:s2 ~ack:s'''' (),         time_wait, None;
      "TIME WAIT, RST ACK-",        time_wait, rcv_rst_ack ~seq:s1 ~ack:s'' (),           tcp_listen, None;
      "TIME WAIT, RST ACK- SEQ0",   time_wait, rcv_rst_ack ~seq:s0 ~ack:s'' (),           time_wait, None;
      "TIME WAIT, RST ACK- SEQ+",   time_wait, rcv_rst_ack ~seq:s1' ~ack:s'' (),          time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, RST ACK- SEQ70k", time_wait, rcv_rst_ack ~seq:s2 ~ack:s'' (),           time_wait, None;

      "TIME WAIT, SYN",             time_wait, rcv_syn ~seq:s1 (),                        time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN, DATA",       time_wait, rcv_syn ~seq:s1 ~payload (),               time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN SEQ0",        time_wait, rcv_syn ~seq:s0 (),                        time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN SEQ+",        time_wait, rcv_syn ~seq:s1' (),                       syn_rcvd s1', Some (exp_syn_ack ~ack:s1'' ());
      "TIME WAIT, SYN SEQ70k",      time_wait, rcv_syn ~seq:s2 (),                        syn_rcvd s2, Some (exp_syn_ack ~ack:(Sequence.of_int32 70043l) ());
      "TIME WAIT, SYN ACK",         time_wait, rcv_syn_ack ~seq:s1 ~ack:s''' (),          time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK, DATA",   time_wait, rcv_syn_ack ~seq:s1 ~ack:s''' ~payload (), time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK SEQ0",    time_wait, rcv_syn_ack ~seq:s0 ~ack:s''' (),          time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK SEQ+",    time_wait, rcv_syn_ack ~seq:s1' ~ack:s''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK SEQ70k",  time_wait, rcv_syn_ack ~seq:s2 ~ack:s''' (),          time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK+",        time_wait, rcv_syn_ack ~seq:s1 ~ack:s'''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK+ SEQ0",   time_wait, rcv_syn_ack ~seq:s0 ~ack:s'''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK+ SEQ+",   time_wait, rcv_syn_ack ~seq:s1' ~ack:s'''' (),        time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK+ SEQ70k", time_wait, rcv_syn_ack ~seq:s2 ~ack:s'''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK-",        time_wait, rcv_syn_ack ~seq:s1 ~ack:s'' (),           time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK- SEQ0",   time_wait, rcv_syn_ack ~seq:s0 ~ack:s'' (),           time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK- SEQ+",   time_wait, rcv_syn_ack ~seq:s1' ~ack:s'' (),          time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, SYN ACK- SEQ70k", time_wait, rcv_syn_ack ~seq:s2 ~ack:s'' (),           time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());

      "TIME WAIT, FIN",             time_wait, rcv_fin ~seq:s1 (),                        time_wait, None;
      "TIME WAIT, FIN, DATA",       time_wait, rcv_fin ~seq:s1 ~payload (),               time_wait, None;
      "TIME WAIT, FIN SEQ0",        time_wait, rcv_fin ~seq:s0 (),                        time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN SEQ+",        time_wait, rcv_fin ~seq:s1' (),                       time_wait, None;
      "TIME WAIT, FIN SEQ70k",      time_wait, rcv_fin ~seq:s2 (),                        time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK",         time_wait, rcv_fin_ack ~seq:s1 ~ack:s''' (),          time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK, DATA",   time_wait, rcv_fin_ack ~seq:s1 ~ack:s''' ~payload (), time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK SEQ0",    time_wait, rcv_fin_ack ~seq:s0 ~ack:s''' (),          time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK SEQ+",    time_wait, rcv_fin_ack ~seq:s1' ~ack:s''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK SEQ70k",  time_wait, rcv_fin_ack ~seq:s2 ~ack:s''' (),          time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK+",        time_wait, rcv_fin_ack ~seq:s1 ~ack:s'''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK+ SEQ0",   time_wait, rcv_fin_ack ~seq:s0 ~ack:s'''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK+ SEQ+",   time_wait, rcv_fin_ack ~seq:s1' ~ack:s'''' (),        time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK+ SEQ70k", time_wait, rcv_fin_ack ~seq:s2 ~ack:s'''' (),         time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK-",        time_wait, rcv_fin_ack ~seq:s1 ~ack:s'' (),           time_wait_wl1, None;
      "TIME WAIT, FIN ACK- SEQ0",   time_wait, rcv_fin_ack ~seq:s0 ~ack:s'' (),           time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "TIME WAIT, FIN ACK- SEQ+",   time_wait, rcv_fin_ack ~seq:s1' ~ack:s'' (),          time_wait_wl1', None;
      "TIME WAIT, FIN ACK- SEQ70k", time_wait, rcv_fin_ack ~seq:s2 ~ack:s'' (),           time_wait, Some (exp_ack ~seq:s'' ~ack:s1 ());
    ]

let to_close_wait ~now =
  let est = to_established ~now in
  let seg = { basic_seg with
              flag = Some `Fin ;
              seq = Sequence.incr initial_seq ;
              ack = Some (Sequence.incr rng_seq) }
  in
  let cw, _ = Input.handle_segment est (Mtime.of_uint64_ns 0L) quad seg in
  let conn = State.CM.find quad cw.connections in
  assert (conn.tcp_state = Close_wait);
  cw

let test_close_wait =
  let close_wait = to_close_wait ~now:(Mtime.of_uint64_ns 0L) in
  let close_wait_wl1 =
    let conn = State.CM.find quad close_wait.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
               snd_wnd = 0 ;
               rcv_wnd = cb.rcv_wnd + 1 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { close_wait with connections = State.CM.add quad conn' close_wait.connections }
  in
  let close_wait_wl1' =
    let conn = State.CM.find quad close_wait.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
               snd_wnd = 0 ;
               rcv_wnd = cb.rcv_wnd - 1 ;
               rcv_nxt = Sequence.incr cb.rcv_nxt ;
               last_ack_sent = Sequence.incr cb.last_ack_sent ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { close_wait with connections = State.CM.add quad conn' close_wait.connections }
  in
  let close_wait_wl1'' =
    let conn = State.CM.find quad close_wait.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.addi cb.snd_wl1 2;
               snd_wnd = 0 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { close_wait with connections = State.CM.add quad conn' close_wait.connections }
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.addi initial_seq 2
  and s1' = Sequence.addi initial_seq 3
  and s2 = Sequence.addi initial_seq 70000
  in
  let s' = Sequence.addi rng_seq 1 in
  let s'' = Sequence.addi rng_seq 2 in
  let s''' = Sequence.addi rng_seq 3 in
  List.map test_state_incoming_segment
    [
      (* name,                            state, receive seg,                              out state, out segment *)
      "CLOSE WAIT, NOTHING" ,        close_wait, rcv_no ~seq:s1 (),                        close_wait, None;
      "CLOSE WAIT, NO, DATA",        close_wait, rcv_no ~seq:s1 ~payload (),               close_wait, None;

      "CLOSE WAIT, ACK",             close_wait, rcv_ack ~seq:s1 ~ack:s'' (),              close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, ACK-",            close_wait, rcv_ack ~seq:s1 ~ack:s' (),               close_wait_wl1, None;
      "CLOSE WAIT, ACK+",            close_wait, rcv_ack ~seq:s1 ~ack:s''' (),             close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, ACK, DATA",       close_wait, rcv_ack ~seq:s1 ~ack:s'' ~payload (),     close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());

      (* TODO again. RST without ACK - drop? *)
      "CLOSE WAIT, RST",             close_wait, rcv_rst ~seq:s1 (),                       tcp_listen, None;
      "CLOSE WAIT, RST, DATA",       close_wait, rcv_rst ~seq:s1 ~payload (),              tcp_listen, None;
      "CLOSE WAIT, RST SEQ0",        close_wait, rcv_rst ~seq:s0 (),                       close_wait, None;
      "CLOSE WAIT, RST SEQ+",        close_wait, rcv_rst ~seq:s1' (),                      close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, RST SEQ70k",      close_wait, rcv_rst ~seq:s2 (),                       close_wait, None;
      "CLOSE WAIT, RST ACK",         close_wait, rcv_rst_ack ~seq:s1 ~ack:s'' (),          tcp_listen, None;
      "CLOSE WAIT, RST ACK, DATA",   close_wait, rcv_rst_ack ~seq:s1 ~ack:s'' ~payload (), tcp_listen, None;
      "CLOSE WAIT, RST ACK SEQ0",    close_wait, rcv_rst_ack ~seq:s0 ~ack:s'' (),          close_wait, None;
      "CLOSE WAIT, RST ACK SEQ+",    close_wait, rcv_rst_ack ~seq:s1' ~ack:s'' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, RST ACK SEQ70k",  close_wait, rcv_rst_ack ~seq:s2 ~ack:s'' (),          close_wait, None;
      "CLOSE WAIT, RST ACK+",        close_wait, rcv_rst_ack ~seq:s1 ~ack:s''' (),         tcp_listen, None;
      "CLOSE WAIT, RST ACK+ SEQ0",   close_wait, rcv_rst_ack ~seq:s0 ~ack:s''' (),         close_wait, None;
      "CLOSE WAIT, RST ACK+ SEQ+",   close_wait, rcv_rst_ack ~seq:s1' ~ack:s''' (),        close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, RST ACK+ SEQ70k", close_wait, rcv_rst_ack ~seq:s2 ~ack:s''' (),         close_wait, None;
      "CLOSE WAIT, RST ACK-",        close_wait, rcv_rst_ack ~seq:s1 ~ack:s' (),           tcp_listen, None;
      "CLOSE WAIT, RST ACK- SEQ0",   close_wait, rcv_rst_ack ~seq:s0 ~ack:s' (),           close_wait, None;
      "CLOSE WAIT, RST ACK- SEQ+",   close_wait, rcv_rst_ack ~seq:s1' ~ack:s' (),          close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, RST ACK- SEQ70k", close_wait, rcv_rst_ack ~seq:s2 ~ack:s' (),           close_wait, None;

      "CLOSE WAIT, SYN",             close_wait, rcv_syn ~seq:s1 (),                       close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN, DATA",       close_wait, rcv_syn ~seq:s1 ~payload (),              close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN SEQ0",        close_wait, rcv_syn ~seq:s0 (),                       close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN SEQ+",        close_wait, rcv_syn ~seq:s1' (),                      close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN SEQ70k",      close_wait, rcv_syn ~seq:s2 (),                       close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK",         close_wait, rcv_syn_ack ~seq:s1 ~ack:s'' (),          close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK, DATA",   close_wait, rcv_syn_ack ~seq:s1 ~ack:s'' ~payload (), close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK SEQ0",    close_wait, rcv_syn_ack ~seq:s0 ~ack:s'' (),          close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK SEQ+",    close_wait, rcv_syn_ack ~seq:s1' ~ack:s'' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK SEQ70k",  close_wait, rcv_syn_ack ~seq:s2 ~ack:s'' (),          close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK+",        close_wait, rcv_syn_ack ~seq:s1 ~ack:s''' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK+ SEQ0",   close_wait, rcv_syn_ack ~seq:s0 ~ack:s''' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK+ SEQ+",   close_wait, rcv_syn_ack ~seq:s1' ~ack:s''' (),        close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK+ SEQ70k", close_wait, rcv_syn_ack ~seq:s2 ~ack:s''' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK-",        close_wait, rcv_syn_ack ~seq:s1 ~ack:s' (),           close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK- SEQ0",   close_wait, rcv_syn_ack ~seq:s0 ~ack:s' (),           close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK- SEQ+",   close_wait, rcv_syn_ack ~seq:s1' ~ack:s' (),          close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, SYN ACK- SEQ70k", close_wait, rcv_syn_ack ~seq:s2 ~ack:s' (),           close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());

      "CLOSE WAIT, FIN",             close_wait, rcv_fin ~seq:s1 (),                       close_wait, None;
      "CLOSE WAIT, FIN, DATA",       close_wait, rcv_fin ~seq:s1 ~payload (),              close_wait, None;
      "CLOSE WAIT, FIN SEQ0",        close_wait, rcv_fin ~seq:s0 (),                       close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN SEQ+",        close_wait, rcv_fin ~seq:s1' (),                      close_wait, None;
      "CLOSE WAIT, FIN SEQ70k",      close_wait, rcv_fin ~seq:s2 (),                       close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK",         close_wait, rcv_fin_ack ~seq:s1 ~ack:s'' (),          close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK, DATA",   close_wait, rcv_fin_ack ~seq:s1 ~ack:s'' ~payload (), close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK SEQ0",    close_wait, rcv_fin_ack ~seq:s0 ~ack:s'' (),          close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK SEQ+",    close_wait, rcv_fin_ack ~seq:s1' ~ack:s'' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK SEQ70k",  close_wait, rcv_fin_ack ~seq:s2 ~ack:s'' (),          close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK+",        close_wait, rcv_fin_ack ~seq:s1 ~ack:s''' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK+ SEQ0",   close_wait, rcv_fin_ack ~seq:s0 ~ack:s''' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK+ SEQ+",   close_wait, rcv_fin_ack ~seq:s1' ~ack:s''' (),        close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK+ SEQ70k", close_wait, rcv_fin_ack ~seq:s2 ~ack:s''' (),         close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK-",        close_wait, rcv_fin_ack ~seq:s1 ~ack:s' (),           close_wait_wl1', Some (exp_ack ~seq:s' ~ack:s1' ());
      "CLOSE WAIT, FIN ACK- SEQ0",   close_wait, rcv_fin_ack ~seq:s0 ~ack:s' (),           close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK- SEQ+",   close_wait, rcv_fin_ack ~seq:s1' ~ack:s' (),          close_wait_wl1'', Some (exp_ack ~seq:s' ~ack:s1 ());
      "CLOSE WAIT, FIN ACK- SEQ70k", close_wait, rcv_fin_ack ~seq:s2 ~ack:s' (),           close_wait, Some (exp_ack ~seq:s' ~ack:s1 ());
    ]

let test_last_ack =
  let to_last_ack ~now =
    let cw = to_close_wait ~now in
    match User.close cw (Mtime.of_uint64_ns 0L) quad with
    | Ok (la, _, _) ->
      let conn = State.CM.find quad la.connections in
      assert (conn.tcp_state = Last_ack);
      la
    | Error _ -> assert false
  in
  let last_ack = to_last_ack ~now:(Mtime.of_uint64_ns 0L) in
  let last_ack_wl1 =
    let conn = State.CM.find quad last_ack.State.connections in
    let cb = conn.control_block in
    let timer = Subr.start_tt_persist (Mtime.of_uint64_ns 0L) 0 State.initial_cb.t_rttinf in
    let cb = { cb with
               snd_nxt = Sequence.addi cb.snd_nxt (-1);
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
               snd_wnd = 0 ;
               rcv_wnd = cb.rcv_wnd + 1 ;
               tt_rexmt = timer ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { last_ack with connections = State.CM.add quad conn' last_ack.connections }
  in
  let last_ack_wl1' =
    let conn = State.CM.find quad last_ack.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.incr cb.snd_wl1 ;
               snd_wnd = 0 ;
               rcv_wnd = cb.rcv_wnd - 1 ;
               rcv_nxt = Sequence.incr cb.rcv_nxt ;
               last_ack_sent = Sequence.incr cb.last_ack_sent ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { last_ack with connections = State.CM.add quad conn' last_ack.connections }
  in
  let last_ack_wl1'' =
    let conn = State.CM.find quad last_ack.State.connections in
    let cb = conn.control_block in
    let cb = { cb with
               snd_wl1 = Sequence.addi cb.snd_wl1 2 ;
               snd_wnd = 0 ;
             }
    in
    let conn' = { conn with control_block = cb } in
    { last_ack with connections = State.CM.add quad conn' last_ack.connections }
  in
  let payload = String.make 20 '\000' in
  let s0 = Sequence.zero
  and s1 = Sequence.addi initial_seq 2
  and s1' = Sequence.addi initial_seq 3
  and s2 = Sequence.addi initial_seq 70000
  in
  let s' = Sequence.addi rng_seq 1 in
  let s'' = Sequence.addi rng_seq 2 in
  let s''' = Sequence.addi rng_seq 3 in
  List.map test_state_incoming_segment
    [
      (* name,                        state, receive seg,                              out state, out segment *)
      "LAST ACK, NOTHING" ,        last_ack, rcv_no ~seq:s1 (),                        last_ack, None;
      "LAST ACK, NO, DATA",        last_ack, rcv_no ~seq:s1 ~payload (),               last_ack, None;

      "LAST ACK, ACK",             last_ack, rcv_ack ~seq:s1 ~ack:s'' (),              tcp_listen, None;
      "LAST ACK, ACK-",            last_ack, rcv_ack ~seq:s1 ~ack:s' (),               last_ack_wl1, None;
      "LAST ACK, ACK+",            last_ack, rcv_ack ~seq:s1 ~ack:s''' (),             last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, ACK, DATA",       last_ack, rcv_ack ~seq:s1 ~ack:s'' ~payload (),     tcp_listen, None;

      (* TODO again. RST without ACK - drop? *)
      "LAST ACK, RST",             last_ack, rcv_rst ~seq:s1 (),                       tcp_listen, None;
      "LAST ACK, RST, DATA",       last_ack, rcv_rst ~seq:s1 ~payload (),              tcp_listen, None;
      "LAST ACK, RST SEQ0",        last_ack, rcv_rst ~seq:s0 (),                       last_ack, None;
      "LAST ACK, RST SEQ+",        last_ack, rcv_rst ~seq:s1' (),                      last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, RST SEQ70k",      last_ack, rcv_rst ~seq:s2 (),                       last_ack, None;
      "LAST ACK, RST ACK",         last_ack, rcv_rst_ack ~seq:s1 ~ack:s'' (),          tcp_listen, None;
      "LAST ACK, RST ACK, DATA",   last_ack, rcv_rst_ack ~seq:s1 ~ack:s'' ~payload (), tcp_listen, None;
      "LAST ACK, RST ACK SEQ0",    last_ack, rcv_rst_ack ~seq:s0 ~ack:s'' (),          last_ack, None;
      "LAST ACK, RST ACK SEQ+",    last_ack, rcv_rst_ack ~seq:s1' ~ack:s'' (),         last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, RST ACK SEQ70k",  last_ack, rcv_rst_ack ~seq:s2 ~ack:s'' (),          last_ack, None;
      "LAST ACK, RST ACK+",        last_ack, rcv_rst_ack ~seq:s1 ~ack:s''' (),         tcp_listen, None;
      "LAST ACK, RST ACK+ SEQ0",   last_ack, rcv_rst_ack ~seq:s0 ~ack:s''' (),         last_ack, None;
      "LAST ACK, RST ACK+ SEQ+",   last_ack, rcv_rst_ack ~seq:s1' ~ack:s''' (),        last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, RST ACK+ SEQ70k", last_ack, rcv_rst_ack ~seq:s2 ~ack:s''' (),         last_ack, None;
      "LAST ACK, RST ACK-",        last_ack, rcv_rst_ack ~seq:s1 ~ack:s' (),           tcp_listen, None;
      "LAST ACK, RST ACK- SEQ0",   last_ack, rcv_rst_ack ~seq:s0 ~ack:s' (),           last_ack, None;
      "LAST ACK, RST ACK- SEQ+",   last_ack, rcv_rst_ack ~seq:s1' ~ack:s' (),          last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, RST ACK- SEQ70k", last_ack, rcv_rst_ack ~seq:s2 ~ack:s' (),           last_ack, None;

      "LAST ACK, SYN",             last_ack, rcv_syn ~seq:s1 (),                       last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN, DATA",       last_ack, rcv_syn ~seq:s1 ~payload (),              last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN SEQ0",        last_ack, rcv_syn ~seq:s0 (),                       last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, SYN SEQ+",        last_ack, rcv_syn ~seq:s1' (),                      last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN SEQ70k",      last_ack, rcv_syn ~seq:s2 (),                       last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, SYN ACK",         last_ack, rcv_syn_ack ~seq:s1 ~ack:s'' (),          last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN ACK, DATA",   last_ack, rcv_syn_ack ~seq:s1 ~ack:s'' ~payload (), last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN ACK SEQ0",    last_ack, rcv_syn_ack ~seq:s0 ~ack:s'' (),          last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, SYN ACK SEQ+",    last_ack, rcv_syn_ack ~seq:s1' ~ack:s'' (),         last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN ACK SEQ70k",  last_ack, rcv_syn_ack ~seq:s2 ~ack:s'' (),          last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, SYN ACK+",        last_ack, rcv_syn_ack ~seq:s1 ~ack:s''' (),         last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN ACK+ SEQ0",   last_ack, rcv_syn_ack ~seq:s0 ~ack:s''' (),         last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, SYN ACK+ SEQ+",   last_ack, rcv_syn_ack ~seq:s1' ~ack:s''' (),        last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN ACK+ SEQ70k", last_ack, rcv_syn_ack ~seq:s2 ~ack:s''' (),         last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, SYN ACK-",        last_ack, rcv_syn_ack ~seq:s1 ~ack:s' (),           last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN ACK- SEQ0",   last_ack, rcv_syn_ack ~seq:s0 ~ack:s' (),           last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, SYN ACK- SEQ+",   last_ack, rcv_syn_ack ~seq:s1' ~ack:s' (),          last_ack, Some (exp_ack ~seq:s'' ~ack:s1 ());
      "LAST ACK, SYN ACK- SEQ70k", last_ack, rcv_syn_ack ~seq:s2 ~ack:s' (),           last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());

      "LAST ACK, FIN",             last_ack, rcv_fin ~seq:s1 (),                       last_ack, None;
      "LAST ACK, FIN, DATA",       last_ack, rcv_fin ~seq:s1 ~payload (),              last_ack, None;
      "LAST ACK, FIN SEQ0",        last_ack, rcv_fin ~seq:s0 (),                       last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN SEQ+",        last_ack, rcv_fin ~seq:s1' (),                      last_ack, None;
      "LAST ACK, FIN SEQ70k",      last_ack, rcv_fin ~seq:s2 (),                       last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK",         last_ack, rcv_fin_ack ~seq:s1 ~ack:s'' (),          tcp_listen, None;
      "LAST ACK, FIN ACK, DATA",   last_ack, rcv_fin_ack ~seq:s1 ~ack:s'' ~payload (), tcp_listen, None;
      "LAST ACK, FIN ACK SEQ0",    last_ack, rcv_fin_ack ~seq:s0 ~ack:s'' (),          last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK SEQ+",    last_ack, rcv_fin_ack ~seq:s1' ~ack:s'' (),         tcp_listen, None;
      "LAST ACK, FIN ACK SEQ70k",  last_ack, rcv_fin_ack ~seq:s2 ~ack:s'' (),          last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK+",        last_ack, rcv_fin_ack ~seq:s1 ~ack:s''' (),         last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK+ SEQ0",   last_ack, rcv_fin_ack ~seq:s0 ~ack:s''' (),         last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK+ SEQ+",   last_ack, rcv_fin_ack ~seq:s1' ~ack:s''' (),        last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK+ SEQ70k", last_ack, rcv_fin_ack ~seq:s2 ~ack:s''' (),         last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK-",        last_ack, rcv_fin_ack ~seq:s1 ~ack:s' (),           last_ack_wl1', Some (exp_fin_ack ~seq:s' ~ack:s1' ());
      "LAST ACK, FIN ACK- SEQ0",   last_ack, rcv_fin_ack ~seq:s0 ~ack:s' (),           last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK- SEQ+",   last_ack, rcv_fin_ack ~seq:s1' ~ack:s' (),          last_ack_wl1'', Some (exp_fin_ack ~seq:s' ~ack:s1 ());
      "LAST ACK, FIN ACK- SEQ70k", last_ack, rcv_fin_ack ~seq:s2 ~ack:s' (),           last_ack, Some (exp_fin_ack ~seq:s' ~ack:s1 ());
    ]

let run_timers tcp now n =
  let rec go tcp drops outs = function
    | 0 -> tcp, List.rev drops, List.rev outs
    | n ->
      let tcp, drops', outs' = timer tcp now in
      go tcp (List.rev_append drops' drops) (List.rev_append outs' outs)
        (pred n)
  in
  go tcp [] [] n

let test_window_probe =
  (* NOTE(dinosaure): here, we are the receiver and our receive buffer fills
     up ([rcv_wnd] = 0, it becomes full). The peer is in persist mode and sends
     zero-window probes (one byte past our window, thus unacceptable). Such a
     probe must be answered with an immediate ACK: it is the only way for the
     client to discover that our window has reopened once the user drained
     [rcvq] (the window update sent by [recv] can get lost). Dropping the probe
     silently can lead to a deadlock: the server must send a window update
     packet but this one can be lost (for whatever reason). If this packet is
     lost and if we drop window probe packets, the client will never know when
     the window has reopened and it will never retry to send back bytes. On the
     other side, the receiver will always wait bytes from the client. It's a
     deadlock!

     Here, we simulate such situation and expect an ACK when we send a
     window-probe packet. We also ensure that RST packets are still dropped (the
     initial behavior) in order to prevent the "blind-reset" attack (see RFC
     5961 § 3.2). *)
  let handle tcp now seg =
    let data = Segment.encode_and_checksum now ~src:your_ip ~dst:my_ip seg in
    handle_buf ~validate_checksum:true tcp now ~src:your_ip ~dst:my_ip data
  in
  let _0ns = Mtime.of_uint64_ns 0L in
  let established_and_filled () =
    let tcp = start_listen (empty (Fun.const ()) "") listen_port in
    let syn = { basic_seg with flag = Some `Syn ; seq = initial_seq } in
    (* SYN ([out] should be SYN+ACK) *)
    let tcp, _ev, _out = handle tcp _0ns syn in
    let ack = { basic_seg with seq = Sequence.incr initial_seq ;
                               ack = Some (Sequence.incr rng_seq) ;
                               window = 1 lsl 16 - 1 } in
    (* ACK (we should be in the [Established] mode) *)
    let tcp, evs, _out = handle tcp _0ns ack in
    let id =
      List.fold_left (fun acc -> function
          | `Established (id, _) -> Some id
          | _ -> acc)
        None evs
    in
    let id = match id with
      | Some x -> x
      | None -> Alcotest.fail "expected an ESTABLISHED event"
    in
    let window = 1 lsl 16 - 1 in
    let data = { basic_seg with seq = Sequence.incr initial_seq ;
                                ack = Some (Sequence.incr rng_seq) ;
                                window = 1 lsl 16 - 1 ;
                                payload_len = window ;
                                payload = [ String.make window 'A' ] } in
    (* NOTE(dinosaure): [data] carries far more than 2 MSS (like a GRO segment):
       it must be ACKed at once, without waiting for the delayed ACK timer. This
       ACK tells us how much space is left in [rcvq]. *)
    let tcp, _ev, out = handle tcp _0ns data in
    let left = match out with
      | [ (_, _, seg) ] -> seg.Segment.window
      | _ -> Alcotest.fail "expected an immediate ACK for the data" in
    let _200ms = Mtime.of_uint64_ns (Duration.of_ms 200) in
    let tcp, drops, out = run_timers tcp _200ms 10 in
    Alcotest.(check int) "no connection is dropped" 0 (List.length drops);
    Alcotest.(check int) "no delayed ACK" 0 (List.length out);
    (* fill the rest of the receive buffer: [rcv_wnd] falls to zero *)
    let tcp = match left with
      | 0 -> tcp
      | left ->
        let data = { data with seq = Sequence.addi initial_seq (1 + window) ;
                               payload_len = left ;
                               payload = [ String.make left 'B' ] } in
        let tcp, _ev, _out = handle tcp _200ms data in
        tcp
    in
    (* NOTE(dinosaure): calculate our next sequence number for our probe *)
    let filled = window + left in
    let probe_seq = Sequence.addi initial_seq (1 + filled) in
    tcp, id, probe_seq, filled
  in
  let probe seq = { basic_seg with seq ;
                                   ack = Some (Sequence.incr rng_seq) ;
                                   window = 1 lsl 16 - 1 ;
                                   payload_len = 1 ; payload = [ "X" ] } in
  let _400ms = Mtime.of_uint64_ns (Duration.of_ms 400) in
  let probe_is_acked () =
    let tcp, id, probe_seq, filled = established_and_filled () in
    (* first probe *)
    let tcp, _ev, out = handle tcp _400ms (probe probe_seq) in
    begin match out with
     | [ (_, _, seg) ] ->
       Alcotest.(check bool) "ACK"
         true (seg.Segment.ack <> None && seg.Segment.flag = None);
       Alcotest.(check int) "window-zero"
         0 seg.Segment.window;
       Alcotest.(check (option sequence)) "unacceptable probe"
         (Some probe_seq) seg.Segment.ack;
     | _ -> Alcotest.fail "expected ACK" end;
    (* read everything *)
    let tcp = match recv tcp _400ms id with
      | Ok (tcp, bufs, _, _out) ->
        Alcotest.(check int) "rcvq" filled
          (String.length (String.concat "" bufs));
        tcp
      | Error _ -> Alcotest.fail "no pending data"
    in
    (* second probe *)
    let tcp, _ev, _out = handle tcp _400ms (probe probe_seq) in
    match recv tcp _400ms id with
    | Ok (_, bufs, _, _) ->
      Alcotest.(check string) "probe" "X" (String.concat "" bufs)
    | Error _ -> Alcotest.fail "probe dropped"
  in
  let rst_out_of_window_is_dropped () =
    let tcp, id, probe_seq, _filled = established_and_filled () in
    (* RST packet *)
    let rst = { basic_seg with flag = Some `Rst ;
                               seq = Sequence.addi probe_seq 4242 } in
    let tcp, _ev, out = handle tcp _400ms rst in
    Alcotest.(check int) "no reply" 0 (List.length out);
    match recv tcp _400ms id with
    | Ok _ -> ()
    | Error _ -> Alcotest.fail "connection deleted"
  in
  [ "zero-window probe is acked", `Quick,
    probe_is_acked
  ; "out-of-window RST is dropped", `Quick,
    rst_out_of_window_is_dropped ]

let handle ~now tcp seg =
  let data = Segment.encode_and_checksum now ~src:your_ip ~dst:my_ip seg in
  handle_buf ~validate_checksum:true tcp now ~src:your_ip ~dst:my_ip data

let established ~now () =
  let ctr = ref 0 in
  let fetch_and_incr () = incr ctr; !ctr in
  let tcp = start_listen (empty fetch_and_incr "") listen_port in
  let syn = { basic_seg with flag = Some `Syn ; seq = initial_seq } in
  (* SYN ([out] should be SYN+ACK) *)
  let tcp, _ev, _out = handle ~now tcp syn in
  let ack = { basic_seg with seq = Sequence.incr initial_seq ;
                             ack = Some (Sequence.incr rng_seq) ;
                             window = 1 lsl 16 - 1 } in
  (* ACK (we should be in the [Established] mode) *)
  let tcp, evs, _out = handle ~now tcp ack in
  let id =
    List.fold_left (fun acc -> function
        | `Established (id, _) -> Some id
        | _ -> acc)
      None evs
  in
  let id =
    match id with
    | Some x -> x
    | None -> Alcotest.fail "expected an ESTABLISHED event"
  in
  let tcp, rcv_cond = match recv tcp now id with
    | Ok (tcp, _, cond, _) -> tcp, cond
    | Error _ -> Alcotest.fail "recv failed"
  in
  let tcp, snd_cond = match send tcp now id "" with
    | Ok (tcp, _, cond, _) -> tcp, cond
    | Error _ -> Alcotest.fail "send failed"
  in
  tcp, id, rcv_cond, snd_cond

let test_teardown =
  let now = Mtime.of_uint64_ns 0L in
  let fin = { basic_seg with flag = Some `Fin ; push = true ;
                             seq = Sequence.incr initial_seq ;
                             ack = Some (Sequence.incr rng_seq) ;
                             window = 1 lsl 16 - 1 ;
                             payload_len = 4 ; payload = [ "bye!" ] }
  and rst = { basic_seg with flag = Some `Rst ;
                             seq = Sequence.incr initial_seq }
  in
  let fin_on_established () =
    (* NOTE(dinosaure): the aim here is to demonstrate that a client can
       'half-close' a connection. In other words, the client signals that it
       will no longer send any bytes, but the server can still send data. We
       must also ensure that the 'conditions' are properly released.

       [C]: Client
       [S]: Server
       [s]: state of the server

       C: SYN ->            ACK -> FIN ->
       S:        SYN+ACK ->     |               ACK ->
       s:                       | [ESTABLISHED]     | [CLOSE_WAIT] *)
    let tcp, id, rcv_cond, _snd_cond = established ~now () in
    (* FIN ([out] should be ACK) *)
    let tcp, evs, _out = handle ~now tcp fin in
    let woken =
      List.fold_left (fun acc -> function
          | `Received (_, _, n) -> n :: acc
          | `Send (_, n) -> n :: acc
          | _ -> acc)
        [] evs
    in
    Alcotest.(check (list int)) "the reader is woken up" [ rcv_cond ] woken;
    (* NOTE(dinosaure: The reader drains the pending data, and must observes
       [Eof] then. *)
    let tcp = match recv tcp now id with
      | Ok (tcp, bufs, _, _) ->
        Alcotest.(check string) "bye!"
          "bye!" (String.concat "" bufs) ;
        tcp
      | Error _ -> Alcotest.fail "expected recv to deliver the pending data"
    in
    let tcp = match recv tcp now id with
      | Error `Eof -> tcp
      | Ok _ -> Alcotest.fail "expected eof"
      | Error _ -> Alcotest.fail "expected eof"
    in
    (* NOTE(dinosaure): half-close: the connection is still usable for sending
       bytes by the server. *)
    match send tcp now id "ok" with
    | Ok (_, 2, _, _) -> ()
    | Ok _ -> Alcotest.fail "impossible to send data in CLOSE_WAIT"
    | Error _ -> Alcotest.fail "impossible to send data in CLOSE_WAIT" in
  let rst_on_established () =
    (* NOTE(dinosaure): the aim here is to show that we are correctly consuming
       our conditions despite an [RST] being sent by the client. *)
    let tcp, id, rcv_cond, snd_cond = established ~now () in
    let tcp, evs, _out = handle ~now tcp rst in
    let woken =
      List.fold_left (fun acc -> function
          | `Drop (_, conds) -> conds
          | _ -> acc)
        [] evs
    in
    Alcotest.(check (list int)) "all waiters are woken up with eof"
      [ rcv_cond ; snd_cond ] woken;
    match recv tcp now id with
    | Error `Not_found -> ()
    | _ -> Alcotest.fail "unexpected connection"
  in
  let ack_never_shrinks_snd_wnd_below_zero () =
    (* A shrunken advertised window followed by an ACK that covers more
       in-flight bytes than the current window must not drive snd_wnd
       negative: snd_wnd counts window space, so it floors at zero. *)
    let now = Mtime.of_uint64_ns 0L in
    let tcp0 = State.empty (fun () -> ()) "" in
    let isn = Sequence.of_int32 1000l in
    let snd_max = Sequence.addi isn 5000 in
    let cb = { State.initial_cb with
      State.snd_una = isn ;
      snd_max ;
      snd_nxt = snd_max ;
      snd_wnd = 1000 ;
      (* window update must not fire: pretend the last update came from a
         later segment, so the stale advertised window is kept *)
      snd_wl1 = Sequence.addi State.initial_cb.State.rcv_nxt 100 ;
      rcv_wnd = 1000 }
    in
    (* pretend we sent 5000 bytes (sndq tracks unacked data) *)
    let sndq = Rope.of_string (String.make 5000 'x') in
    let conn =
      State.conn_state now (fun () -> ())
        ~rcvbufsize:65535 ~sndbufsize:32768 State.Established cb
    in
    let conn = { conn with State.sndq } in
    let tcp0 =
      { tcp0 with State.connections = State.CM.add quad conn tcp0.State.connections }
    in
    (* ACK all 5000 bytes while the window stays shrunk at 1000 *)
    let seg = { basic_seg with seq = cb.State.rcv_nxt ;
                               ack = Some snd_max ; window = 1000 } in
    let tcp, _out = Input.handle_segment tcp0 now quad seg in
    let conn' = State.CM.find quad tcp.State.connections in
    Alcotest.(check int) "snd_wnd floored at zero" 0 conn'.State.control_block.State.snd_wnd
  in
  let fin_after_one_byte () =
    (* An echo server exchanging exactly one byte, then closing: snd_nxt is
       iss + 2 (SYN + 1 byte) when our FIN is first emitted. It must not be
       mistaken for a FIN retransmission (sent at snd_nxt - 1, on top of the
       data byte), otherwise the peer never acks it.

       C: SYN ->         ACK -> "p" ->           ACK+FIN ->       ACK ->
       S:     SYN+ACK ->              "p" ->               FIN ->
       s:                     [ESTABLISHED]       [CLOSE_WAIT] [LAST_ACK] [CLOSED] *)
    let tcp, id, _rcv_cond, _snd_cond = established ~now () in
    let data = { basic_seg with push = true ;
                                seq = Sequence.incr initial_seq ;
                                ack = Some (Sequence.incr rng_seq) ;
                                window = 1 lsl 16 - 1 ;
                                payload_len = 1 ; payload = [ "p" ] } in
    let tcp, _evs, _out = handle ~now tcp data in
    let tcp = match recv tcp now id with
      | Ok (tcp, bufs, _, _) ->
        Alcotest.(check string) "received one byte" "p" (String.concat "" bufs);
        tcp
      | Error _ -> Alcotest.fail "expected recv to deliver the byte"
    in
    let tcp = match send tcp now id "p" with
      | Ok (tcp, 1, _, _) -> tcp
      | _ -> Alcotest.fail "expected send to enqueue one byte"
    in
    let fin_ack = { basic_seg with flag = Some `Fin ;
                                   seq = Sequence.addi initial_seq 2 ;
                                   ack = Some (Sequence.addi rng_seq 2) ;
                                   window = 1 lsl 16 - 1 } in
    let tcp, _evs, _out = handle ~now tcp fin_ack in
    let tcp = match recv tcp now id with
      | Error `Eof -> tcp
      | _ -> Alcotest.fail "expected eof"
    in
    let tcp, outs = match close tcp now id with
      | Ok (tcp, _, outs) -> tcp, outs
      | Error _ -> Alcotest.fail "close failed"
    in
    let fins =
      List.filter_map (fun (_, _, seg) ->
          if seg.Segment.flag = Some `Fin then Some seg.Segment.seq else None)
        outs
    in
    Alcotest.(check (list sequence)) "FIN is sent after the data byte"
      [ Sequence.addi rng_seq 2 ] fins;
    let ack = { basic_seg with seq = Sequence.addi initial_seq 3 ;
                               ack = Some (Sequence.addi rng_seq 3) ;
                               window = 1 lsl 16 - 1 } in
    let tcp, _evs, _out = handle ~now tcp ack in
    Alcotest.(check int) "connection is closed once our FIN is acked"
      0 (num_connections tcp)
  in
  [ "FIN in Established signals, does not drop", `Quick, fin_on_established
  ; "RST in Established drops and wakes all waiters", `Quick, rst_on_established
  ; "ACK covering more than snd_wnd floors at zero", `Quick, ack_never_shrinks_snd_wnd_below_zero
  ; "FIN after exchanging exactly one byte", `Quick, fin_after_one_byte ]

let test_edge =
  let now = Mtime.of_uint64_ns 0L in
  let fin_at_the_right_edge_of_the_window () =
    (* NOTE(dinosaure): the client sends data which fill exactly our advertised
       window, with the FIN on the same segment. The FIN consumes one sequence
       number past the right edge of the window: once accepted, [rcv_nxt] is
       [rcv_adv + 1]. The window already advertised ([rcv_adv - rcv_nxt]) must
       be considered as 0 and not as [2^32 - 1] (an unsigned subtraction):
       otherwise, [rcv_adv] becomes [rcv_nxt - 1] and every following segment
       is unacceptable, even a pure ACK with [seq = rcv_nxt]. The ACK of our
       data is never processed, [snd_una] never advances and we retransmit
       forever.

       C: SYN ->            ACK ->                       data+FIN ->     ACK ->
       S:        SYN+ACK ->       data (window = w) ->               ACK
       s:                       | [ESTABLISHED]                     | [CLOSE_WAIT] *)
    let tcp, id, _rcv_cond, _snd_cond = established ~now () in
    (* the client sends some data first: our advertised window is then smaller
       than 65535 and not clamped, so it is exactly [rcv_adv - rcv_nxt] *)
    let first = 1000 in
    let data = { basic_seg with seq = Sequence.incr initial_seq ;
                                ack = Some (Sequence.incr rng_seq) ;
                                window = 1 lsl 16 - 1 ;
                                payload_len = first ;
                                payload = [ String.make first 'Z' ] } in
    let tcp, _evs, _out = handle ~now tcp data in
    (* the server sends some data, its segment advertises our window *)
    let tcp, window, snd_max = match send tcp now id "hello" with
      | Ok (tcp, 5, _, [ (_, _, seg) ]) ->
        tcp, seg.Segment.window, Sequence.addi seg.Segment.seq 5
      | Ok _ -> Alcotest.fail "expected one segment with our data"
      | Error _ -> Alcotest.fail "send failed"
    in
    (* the client fills exactly this window and closes *)
    let data_and_fin = { basic_seg with flag = Some `Fin ;
                                        seq = Sequence.addi initial_seq (1 + first) ;
                                        ack = Some (Sequence.incr rng_seq) ;
                                        window = 1 lsl 16 - 1 ;
                                        payload_len = window ;
                                        payload = [ String.make window 'A' ] } in
    let tcp, _evs, out = handle ~now tcp data_and_fin in
    let rcv_nxt = Sequence.addi initial_seq (first + window + 2) in
    begin match out with
      | [ (_, _, seg) ] ->
        Alcotest.(check (option sequence)) "data and FIN are acked"
          (Some rcv_nxt) seg.Segment.ack;
        (* with an unsigned subtraction, the window becomes 65535 (clamped) *)
        Alcotest.(check bool) "the advertised window does not grow" true
          (seg.Segment.window < window)
      | _ -> Alcotest.fail "expected an ACK for the data and the FIN" end;
    (* the client acks our data: this ACK must be acceptable (an unacceptable
       segment is answered with an ACK) *)
    let ack = { basic_seg with seq = rcv_nxt ; ack = Some snd_max ;
                               window = 1 lsl 16 - 1 } in
    let tcp, _evs, out = handle ~now tcp ack in
    Alcotest.(check int) "nothing to reply" 0 (List.length out);
    (* our data is acked: nothing is retransmitted once the RTO expires *)
    let _10s = Mtime.of_uint64_ns (Duration.of_sec 10) in
    let _tcp, drops, out = run_timers tcp _10s 10 in
    Alcotest.(check int) "no connection is dropped" 0 (List.length drops);
    let retransmitted =
      List.exists (fun (_, _, seg) -> seg.Segment.payload_len > 0) out in
    Alcotest.(check bool) "no retransmission" false retransmitted
  in
  [ "FIN at the right edge of the window keeps ACKs acceptable", `Quick,
    fin_at_the_right_edge_of_the_window ]

let tests =
  test_closed @
  test_listen @
  test_syn_sent @
  test_syn_rcvd @
  test_established @
  test_fin_wait_1 @
  test_fin_wait_2 @
  test_closing @
  test_time_wait @
  test_close_wait @
  test_last_ack @
  test_window_probe @ test_teardown @ test_edge
