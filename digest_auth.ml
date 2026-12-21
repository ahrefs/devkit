open Printf
open Prelude
open Httpev_common

type t = { mutable stamp : Time.t; mutable index : int; realm : string; user : string; password : string; }

type digest_request = {
    name:string;
    crealm:string;
    nonce:string;
    uri:string;
    qop:[`Auth | `Authi | `Unknown];
    nc:string;
    cnonce:string;
    response:string;
    opaque:string;
}

module Parse = struct (* awful *)

(** Split on [,], dropping every space, double quote, CR and LF (not just at the ends); empty tokens are skipped. *)
let tokens s =
  let buf = Buffer.create 64 in
  let acc = ref [] in
  let flush () = if Buffer.length buf > 0 then (acc := Buffer.contents buf :: !acc; Buffer.clear buf) in
  String.iter (function ',' -> flush () | ' ' | '"' | '\n' | '\r' -> () | c -> Buffer.add_char buf c) s;
  flush ();
  List.rev !acc

let pair_separated_by_equal str =
  match String.index_opt str '=' with
  | None -> Exn.fail "symbol = not found in %s" str
  | Some i -> String.sub str 0 i, String.sub str (i+1) (String.length str - i - 1)

let digest_request_from_string s =
   if String.length s < 6 then Exn.fail "Digest string too short";
   let s1 = String.sub s 0 6 in
   if String.lowercase_ascii s1 <> "digest" then Exn.fail "Authorization fail - non-digest trying to connect";
   let str = String.sub s 6 ((String.length s) - 6) in
   let resultlist = List.map pair_separated_by_equal (tokens str) in
   let get k = try List.assoc k resultlist with Not_found -> "" in
   {
      name     = get "username";
      crealm   = get "realm";
      nonce    = get "nonce";
      uri      = get "uri";
      qop      = (match get "qop" with "auth" -> `Auth | "auth-int" -> `Authi | _ -> `Unknown);
      nc       = get "nc";
      cnonce   = get "cnonce";
      response = get "response";
      opaque   = get "opaque";
   }

let _string_from_digest_request p =
   let s = "Digest username=\""^p.name^"\", realm=\""^p.crealm^"\", nonce=\""^p.nonce^"\", uri=\""^p.uri^"\", qop=" in
   let a = match p.qop with
           | `Auth -> s^"auth"
           | `Authi -> s^"auth-int"
           | `Unknown -> s^"unknown" in
   let a2 = a^", nc="^p.nc^", cnonce=\""^p.cnonce^"\", response=\""^p.response^"\", opaque=\""^p.opaque^"\"" in
   a2

end (* Parse *)

let md5_hex_string = Digest.(to_hex $ string)
let hash l = md5_hex_string @@ String.concat ":" l

let digest_opaque = md5_hex_string @@ Action.random_bytes 64

let init ~realm ~user ~password () = { realm; user; password; stamp = Time.now (); index = 1; }

let check t req =
  if Time.now () -. t.stamp > 300. then
  begin
    t.stamp <- Time.now ();
    t.index <- t.index + 1;
  end;
  let nonce = hash [Unix.string_of_inet_addr @@ client_ip req; string_of_float t.stamp; string_of_int t.index] in
  try
     let dig = List.assoc "authorization" req.headers |> Parse.digest_request_from_string in
     match dig.nonce = nonce with
     | false -> raise Not_found
     | true -> (* Nonce is ok, checking another params *)
        let ha1 = hash [t.user; t.realm; t.password] in
        let ha2 = hash [show_method req.meth; dig.uri] in
        let response =
          match dig.qop with
          | `Authi |`Auth -> hash [ha1; dig.nonce; dig.nc; dig.cnonce; "auth"; ha2]
          | `Unknown -> hash [ha1; dig.nonce; ha2]
        in
        if dig.opaque <> digest_opaque || dig.response <> response then raise Not_found;
        `Ok
  with
  | _ ->
    let v = sprintf "Digest realm=\"%s\", qop=\"auth\", nonce=\"%s\", opaque=\"%s\"" t.realm nonce digest_opaque in
    `Unauthorized ("WWW-Authenticate", v)
