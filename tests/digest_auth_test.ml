open Devkit

let fail fmt = Printf.ksprintf (fun s -> prerr_endline ("FAIL: " ^ s); exit 1) fmt

let req headers =
  { Httpev_common.addr = Unix.ADDR_INET (Unix.inet_addr_loopback, 1234); url = "/x"; path = "/x"; args = [];
    conn = 0.; recv = 0.; meth = `GET; headers; body = ""; version = (1, 1); id = 0; socket = Unix.stdin;
    line = "GET /x HTTP/1.1"; blocking = None; encoding = Httpev_common.Identity }

let () =
  let auth = Digest_auth.init ~realm:"r" ~user:"u" ~password:"p" () in
  let nonce, opaque =
    match Digest_auth.check auth (req []) with
    | `Unauthorized (_, v) -> (match String.split_on_char '"' v with [ _; _; _; _; _; n; _; o; _ ] -> n, o | _ -> fail "challenge %S" v)
    | `Ok -> fail "ok without credentials"
  in
  let h l = Digest.to_hex (Digest.string (String.concat ":" l)) in
  let response = h [ h [ "u"; "r"; "p" ]; nonce; "00000001"; "c"; "auth"; h [ "GET"; "/x" ] ] in
  let v =
    Printf.sprintf {|Digest username="u", realm="r", nonce="%s", uri="/x", qop=auth, nc=00000001, cnonce="c", response="%s", opaque="%s"|}
      nonce response opaque
  in
  (match Digest_auth.check auth (req [ "authorization", v ]) with `Ok -> () | `Unauthorized _ -> fail "valid credentials rejected");
  let big = "Digest " ^ String.concat "," (List.init 66_000 (fun _ -> "a=")) in
  let t = Sys.time () in
  (match Digest_auth.check auth (req [ "authorization", big ]) with `Unauthorized _ -> () | `Ok -> fail "big header accepted");
  let dt = Sys.time () -. t in
  if dt > 1. then fail "big header took %.1fs" dt;
  print_endline "ok"
