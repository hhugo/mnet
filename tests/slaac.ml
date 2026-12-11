module NDPv6 = IPv6.NDPv6
module R = IPv6__Routers
module P = IPv6__Prefixes
open Test

let mac = Macaddr.of_string_exn "02:00:00:00:00:01"
let router = Ipaddr.V6.of_string_exn "fe80::1"
let s = 1_000_000_000

let ra ~preferred ~valid =
  let prefix =
    {
      P.Pfx.on_link= true
    ; autonomous= true
    ; valid_lifetime= Some valid
    ; preferred_lifetime= Some preferred
    ; prefix= Ipaddr.V6.Prefix.of_string_exn "2001:db8::/64"
    }
  in
  let ra =
    {
      R.RA.current_hop_limit= 64
    ; preference= 0
    ; router_lifetime= 1800
    ; reachable_time= None
    ; retrans_timer= None
    ; slla= None
    ; lmtu= None
    ; prefix= [ prefix ]
    }
  in
  `RA (router, Ipaddr.V6.link_nodes, ra)

let has_global t =
  let fn cidr = not Ipaddr.V6.Prefix.(mem (address cidr) link) in
  List.exists fn (NDPv6.addresses t)

let test00 =
  let description = {text|Advertisements keep our address alive|text} in
  Test.test ~title:"test00" ~description @@ fun () ->
  let t = ref (NDPv6.make ~now:0 ~lmtu:1500 ~mac NDPv6.EUI64 |> fst) in
  let tick now ev = t := fst (NDPv6.tick !t ~now:(now * s) ev) in
  (* an advertisement every 5s, the address is preferred for 10s *)
  for now = 1 to 60 do
    if now mod 5 = 0 then tick now (ra ~preferred:10 ~valid:20);
    tick now `Tick;
    if now > 7 then check (has_global !t)
  done;
  (* without advertisements, the address expires *)
  for now = 61 to 100 do
    tick now `Tick
  done;
  check (not (has_global !t))

let () =
  let ({ Test.directory } as runner) =
    Test.runner (Filename.concat (Sys.getcwd ()) "_tests")
  in
  Format.printf "Run tests into %s\n%!" directory;
  Format.printf "test01: %!";
  Test.run runner test00;
  Format.printf "ok\n%!"
