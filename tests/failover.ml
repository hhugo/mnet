module NDPv6 = IPv6.NDPv6
module N = IPv6.Neighbors
module R = IPv6__Routers
open Test

let mac = Macaddr.of_string_exn "02:00:00:00:00:01"
let r1 = Ipaddr.V6.of_string_exn "fe80::1"
let r2 = Ipaddr.V6.of_string_exn "fe80::2"
let remote = Ipaddr.V6.of_string_exn "2001:db8::1"
let s = 1_000_000_000
let pkt = { NDPv6.Packet.len= 100; fn= ignore }

let ra ~preference src =
  let ra =
    {
      R.RA.current_hop_limit= 64
    ; preference
    ; router_lifetime= 1800
    ; reachable_time= None
    ; retrans_timer= None
    ; slla= None
    ; lmtu= None
    ; prefix= []
    }
  in
  `RA (src, Ipaddr.V6.link_nodes, ra)

let na src =
  let tlla = Some (Ipaddr.V6.multicast_to_mac src) in
  let na =
    { N.NA.router= true; solicited= true; override= true; target= src; tlla }
  in
  `NA (src, src, na)

let next_hop t =
  match NDPv6.next_hop !t remote with
  | Ok (t', next_hop, _) ->
      t := t';
      Some next_hop
  | Error _ -> None

let test00 =
  let description = {text|A dead router is not used anymore|text} in
  Test.test ~title:"test00" ~description @@ fun () ->
  let t = ref (NDPv6.make ~now:0 ~lmtu:1500 ~mac NDPv6.EUI64 |> fst) in
  let tick now ev = t := fst (NDPv6.tick !t ~now:(now * s) ev) in
  let send now next_hop =
    t := fst (NDPv6.send !t ~now:(now * s) ~dst:remote next_hop [ pkt ])
  in
  tick 2 `Tick;
  tick 2 (ra ~preference:1 r1);
  tick 2 (ra ~preference:0 r2);
  (* both routers answer, [r1] is preferred *)
  send 2 r1;
  send 2 r2;
  tick 2 (na r1);
  tick 2 (na r2);
  check (next_hop t = Some r1);
  (* [r1] does not answer anymore *)
  for now = 3 to 40 do
    tick now `Tick
  done;
  check (next_hop t = Some r1);
  send 40 r1;
  for now = 41 to 55 do
    tick now `Tick
  done;
  check (next_hop t = Some r2)

let () =
  let ({ Test.directory } as runner) =
    Test.runner (Filename.concat (Sys.getcwd ()) "_tests")
  in
  Format.printf "Run tests into %s\n%!" directory;
  Format.printf "test01: %!";
  Test.run runner test00;
  Format.printf "ok\n%!"
