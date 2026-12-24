open OUnit
open Printf
open ExtLib
open Ocamlnet_lite

module U = ExtUnix.Specific

open Devkit

let tests = ref []
let test name f = let open OUnit in tests := (name >:: f) :: !tests

let strl = Stre.list

let () = test "HtmlStream" begin fun () ->
  Printexc.record_backtrace true;
  let module HS = HtmlStream in
  let test_parse_and_show ?(use_show =  HS.show_raw') s s' =
  try
    let s'' = Control.wrapped_output (IO.output_string ()) (fun io -> HS.parse (IO.nwrite_string io $use_show) s) in if s' = s'' then () else
      failwith (sprintf "%s ==> %s (got %s)" s s' s'')
  with
  | Failure s -> assert_failure s
  | exn -> assert_failure (sprintf "%s ==> %s (exn %s)\n%s" s s' (Exn.str exn) (Printexc.get_backtrace ()))
  in
  let (==>) = test_parse_and_show in
  "<q>dsds<qq>" ==> "<q>dsds<qq>";
  "<>" ==> "";
  "< q>" ==> "<q>";
  "<q>" ==> "<q>";
  "<q><b>dsad</b></Q><Br/><a a a>" ==> "<q><b>dsad</b></q><br></br><a a='' a=''>";
  "<q x= a=2><q x a=2><q a=2/><q AAaa=2 />" ==> "<q x='a=2'><q x='' a='2'><q a='2/'><q aaaa='2'></q>";
  "dAs<b a=\"d'dd\" b='q&q\"qq'></q a=2></><a'a>" ==> "dAs<b a='d'dd' b='q&q\"qq'></q></>";
  "dsad<v" ==> "dsad";
  "dsa" ==> "dsa";
  "" ==> "";
  "<" ==> "";
(*
  "<a q=>" ==> "<a q=''>";
  "<a q='>" ==> "<a q='>'>";
*)
  "<a b='&amp;'>&amp;</a>" ==> "<a b='&amp;'>&amp;</a>";
  "<a b='&'>&</a>" ==> "<a b='&'>&</a>";
  let show_event =
    let open HS in
    function
    | Tag (name, _) -> sprintf "(OPEN-TAG:%S)" name
    | Text t -> sprintf "(TEXT:%d)" (String.length (Raw.project t))
    | Close name -> sprintf "(CLOSE-TAG:%S)" name
    | Script (_, s) -> sprintf "(SCRIPT:%d)" (String.length s)
    | Style (_, s) -> sprintf "(STYLE:%d)" (String.length s)
  in
  (* `<title>` elements are parsed in Raw mode: *)
  test_parse_and_show ~use_show:show_event
    "<span><span>12345</span></span>12345<title>Some weird title <a b='&'>&</a> <span class=unmatched></title>"
    {|(OPEN-TAG:"span")(OPEN-TAG:"span")(TEXT:5)(CLOSE-TAG:"span")(CLOSE-TAG:"span")(TEXT:5)(OPEN-TAG:"title")(TEXT:54)(CLOSE-TAG:"title")|};
end

let () = test "iequal" begin fun () ->
  let t = let n = ref 0 in fun x -> assert_bool (sprintf "testcase %d" !n) x; incr n in
  let fail = t $ not in
  t (Stre.iequal "dSaDAS" "dsadas");
  t (Stre.iequal "dsadas" "dsadas");
  t (Stre.iequal "../@423~|" "../@423~|");
  t (Stre.iequal "" "");
  t (Stre.iequal "привет" "привет");
  t (Stre.iequal "hello" "HELLO");
  fail (Stre.iequal "hello" "hello!");
  fail (Stre.iequal "hello1" "hello!");
end

let () = test "Nix.read_pidfile" begin fun () ->
  let f = ref "" in
  let pid = 42 in
  Control.with_open_out_temp_txt (fun (tmp, oc) -> f := tmp; Printf.fprintf oc "%d\n" pid);
  assert_equal (Nix.read_pidfile !f) pid
end

let () = test "Stre.iexists" begin fun () ->
  let f = Stre.iexists in
  let t = let n = ref 0 in fun x -> assert_bool (sprintf "testcase %d" !n) x; incr n in
  let fail = t $ not in
  t (f "xxxxdSaDAS" "dsadas");
  t (f "dSaDASxxxx" "dsadas");
  t (f "dSaDAS" "dsadas");
  t (f "xxxxdSaDASxxxx" "dsadas");
  t (f "xxxxdSaDAS" "DsAdAs");
  t (f "dSaDAS" "DsAdAs");
  t (f "xxxxdSaDASxxxx" "DsAdAs");
  t (f "dSaDASxxxx" "DsAdAs");
  t (f "xxxxdSaDAS" "");
  t (f "" "");
  t (f "12;dsaпривет" "привет");
  t (f "12;dsaпривет__324" "привет");
  fail (f "" "DsAdAs");
  fail (f "hello" "hellu");
  fail (f "hello" "hello!");
  fail (f "xxxxhello" "hello!");
  fail (f "helloxxx" "hello!");
  fail (f "hellox!helloXxx" "hello!");
  fail (f "" "x");
  fail (f "xyXZZx!x_" "xx");
end

let () = test "Stre.splitc" begin fun () ->
  let t = assert_equal ~printer:(fun (a,b) -> sprintf "(%S,%S)" a b) in
  t ("a","b") (Stre.splitc "a.b" '.');
  t ("ab","") (Stre.splitc "ab." '.');
  t ("","ab") (Stre.splitc ".ab" '.');
  t ("","a.b") (Stre.splitc ".a.b" '.');
  t ("a","b") (Stre.rsplitc "a.b" '.');
  t ("ab","") (Stre.rsplitc "ab." '.');
  t ("","ab") (Stre.rsplitc ".ab" '.');
  t (".a","b") (Stre.rsplitc ".a.b" '.');
  t ("a.b","") (Stre.rsplitc "a.b." '.');
end

let () = test "Stre.nsplitc" begin fun () ->
  let t input expected = assert_equal ~printer:(strl (sprintf "%S")) expected (Stre.nsplitc input ',') in
  t "" [];
  t "foo" ["foo"];
  t "," [""; ""];
  t ",foo," [""; "foo"; ""];
  t "foo,,bar" ["foo"; ""; "bar"]
end

let () = test "Stre.before" begin fun () ->
  let t = assert_equal ~printer:id in
  t "" (Stre.before "abc" "");
  t "" (Stre.before "abc" "a");
  t "ab" (Stre.before "abc" "c");
  t "abc" (Stre.before "abc" "d");
  t "abc" (Stre.after "abc" "");
  t "bc" (Stre.after"abc" "a");
  t "" (Stre.after "abc" "c");
  t "" (Stre.after "abc" "d");
  let invariant s sub =
    let a = Stre.before s sub in
    let b = Stre.after s sub in
    t ~msg:(sprintf "invariant1 %S %S" s sub) s (a ^ (if Stre.exists s sub then sub else "")  ^ b);
    t ~msg:(sprintf "invariant2a %S %S" s sub) a (Stre.before (a ^ sub ^ b) sub);
    t ~msg:(sprintf "invariant2b %S %S" s sub) b (Stre.after (a ^ sub ^ b) sub);
    assert_equal ~msg:(sprintf "divide %S %S" s sub) (a,b) (Stre.divide s sub);
  in
  invariant "abc" "a";
  invariant "abc" "b";
  invariant "abc" "c";
  invariant "abc" "d";
  invariant "abc" "";
end

let () = test "Stre.by_words" begin fun () ->
  let t = let n = ref 0 in fun x -> assert_bool (sprintf "testcase %d" !n) x; incr n in
  let f a l = t (Stre.split Stre.by_words a = l) in
  f ("a" ^ String.make 10 '_' ^ "b") ["a"; "b"];
  f ("a" ^ String.make 1024 ' ' ^ "b") ["a"; "b"];
  f ("a" ^ String.make 10240 ' ' ^ "b") ["a"; "b"];
  f "проверка unicode!  www.ahrefs.com:работает " [ "проверка"; "unicode"; "www.ahrefs.com"; "работает"; ];
  let make sep n s = String.concat sep @@ List.make n s in
  f (make " " 10 @@ make "" 10240 "\239\191\189") [];
end

let () = test "Network.string_of_ipv4" begin fun () ->
  let t n s =
    assert_equal ~printer:Int32.to_string n (Network.int32_of_ipv4 @@ Network.ipv4_of_string_null s);
    assert_equal ~printer:id (Network.string_of_ipv4 @@ Network.ipv4_of_int32 n) s
  in
  t 0l "0.0.0.0";
  t 1l "0.0.0.1";
  t 16777216l "1.0.0.0";
  t 2130706433l "127.0.0.1";
  t 16777343l "1.0.0.127";
  t 0xFFFFFFFFl "255.255.255.255";
  t 257l "0.0.1.1"
end

let () = test "Network.ipv4_matches" begin fun () ->
  let t ip mask ok =
    try
      assert_equal ok (Network.ipv4_matches (Network.ipv4_of_string_null ip) (Network.cidr_of_string_exn mask))
    with
      _ -> assert_failure (Printf.sprintf "%s %s %B" ip mask ok)
  in
  t "127.0.0.1" "127.0.0.0/8" true;
  t "127.0.1.1" "127.0.0.0/8" true;
  t "128.0.0.1" "127.0.0.0/8" false;
  t "192.168.0.1" "192.168.0.0/16" true;
  t "192.168.1.0" "192.168.0.0/16" true;
  t "192.169.0.1" "192.168.0.0/16" false;
  t "0.0.0.0" "0.0.0.0/8" true;
  t "0.123.45.67" "0.0.0.0/8" true;
  t "10.0.0.1" "0.0.0.0/8" false;
  t "172.16.0.1" "172.16.0.0/12" true;
  t "172.20.10.1" "172.16.0.0/12" true;
  t "172.30.0.1" "172.16.0.0/12" true;
  t "172.32.0.1" "172.16.0.0/12" false;
  t "172.15.0.1" "172.16.0.0/12" false;
  t "172.1.0.1" "172.16.0.0/12" false;
  t "255.255.255.255" "255.255.255.255/32" true;
  t "255.255.255.254" "255.255.255.255/32" false
end

let () = test "Time.show_duration" begin fun () ->
  let t ?cut n s = assert_equal ~printer:id s (Time.show_duration ?cut n) in
  t (Time.days 365) "1 year";
  t (Time.days 10) "10 days";
  t 3601. "1 hour 1 second";
  t ~cut:2 3601. "1 hour";
  t 93784. "1 day 2 hours 3 minutes 4 seconds";
end

let () = test "Time.basic_string" begin fun () ->
  let t n s = assert_equal ~printer:id s (Time.basic_gmt_string n) in
  t (U.timegm @@ U.strptime "%Y%m%d %H%M%S" "20200101 123456") "2020-01-01 12:34:56";
  t (U.timegm @@ U.strptime "%Y%m%d %H%M%S" "20190101 123456") "2019-01-01 12:34:56";
  t (U.timegm @@ U.strptime "%Y%m%d %H%M%S" "20090101 123456") "2009-01-01 12:34:56";
end

let () = test "Time.compact_duration" begin fun () ->
  let t n s =
    (* FIXME epsilon compare *)
    assert_equal ~printer:string_of_float n (Devkit_ragel.parse_compact_duration s);
  in
  let tt n s =
    t n s;
    assert_equal ~printer:id s (Time.compact_duration n);
  in
  let fail s =
    match Time.of_compact_duration s with
    | exception _ -> ()
    | _ -> assert_failure s
  in
  tt 10. "10s";
  t 70. "70s";
  tt 70. "1m10s";
  t 10. "10";
  t 70. "70";
  t 70. "1m10";
  tt 61. "1m01s";
  t 61. "1m1s";
  tt 7200. "2h";
  t 7200. "2h0s";
  t 7200. "1h60m";
  t 7200. "1h60m0s";
  t 7200. "7200s";
  t 7200. "1h3600s";
  t 7200. "1h0m3600s";
  t 7200. "01h0m3600s";
  t 7200. "1h00m3600s";
  t 7200. "1h30m1800s";
  t 7201. "90m1801s";
  t 7201.01 "90m1801.01s";
  t 7201.1 "90m1801.1s";
  t 7200.1 "2h0.1s";
  tt 5356800. "62d";
  t 0.8 "0.8s";
  t 0.432 "432ms";
  t 0.00101 "1.01ms";
  t 1. "1000000000ns";
  t 1.999 "1s999ms";
  t 1.999 "1.1s800.9ms98100000ns";
  t 93784.005000006 "1d2h3m4s5ms6ns";
  fail "1ms2s";
  fail "1s2";
end

let () = test "Action.stable_partition" begin fun () ->
  let t l n result =
    assert_equal ~msg:(sprintf "stable_partition %d" n) ~printer:(strl (strl string_of_int)) result (Action.stable_partition n l)
  in
  t [] 0 [[]];
  t [] 1 [[]];
  t [] 2 [[];[]];
  t [] 3 [[];[];[]];
  t [1] 1 [[1]];
  t [1;2;3] 2 [[1;2];[3]];
  t [1;2;3;4;5;6;7;8] 3 [[1;2;3];[4;5;6];[7;8]];
  t [1;1;1;2;2;2;3;3;3;4;4;4;5;5;6;6] 6 [[1;1;1];[2;2;2];[3;3;3];[4;4;4];[5;5];[6;6]];
  let t l n =
    assert_equal ~msg:(sprintf "stable_partition %d" n) ~printer:(strl string_of_int) l Action.(stable_unpartition @@ stable_partition n l);
    assert_equal ~msg:(sprintf "distribute %d" n) ~printer:(strl string_of_int) l Action.(undistribute @@ distribute n l)
  in
  t [1;2;3] 0;
  t [1;2;3] 1;
  t [] 0;
  t [] 1;
  for _ = 1 to 10 do
    t (List.init (Random.int 10_000) id) (Random.int 100)
  done;
end

let () = test "Action.chunk" begin fun () ->
  let t l n result =
    let printer = strl (strl string_of_int) in
    assert_equal ~msg:(sprintf "chunk %d" n) ~printer result (List.map List.rev @@ Action.chunk n l);
    assert_equal ~msg:(sprintf "chunk_a %d" n) ~printer result (List.map Array.to_list @@ Action.chunk_a n @@ Array.of_list l);
  in
  t [] 1 [];
  t [] 2 [];
  t [] 3 [];
  t [1] 1 [[1]];
  t [1;2;3] 2 [[1;2];[3]];
  t [1;2;3;4;5;6;7;8] 3 [[1;2;3];[4;5;6];[7;8]];
  t [1;2;3;4;5;6] 3 [[1;2;3];[4;5;6]];
  t [1;1;1;2;2;2;3;3;3;4;4;4;5;5;6;6] 6 [[1;1;1;2;2;2];[3;3;3;4;4;4];[5;5;6;6]];
end

let () = test "Enum.align" begin fun () ->
  let e1 = List.enum [1;3;6;] in
  let e2 = List.enum [2;4;5;7;8;] in
  let l = List.of_enum @@ Enum.align compare e1 e2 in
  let expect = [1;2;3;4;5;6;7;8;] in
  OUnit.assert_equal ~printer:(strl string_of_int) expect l
end

let () = test "Enum.group_assoc" begin fun () ->
  OUnit.assert_equal ~msg:"1"
    ["ds", 3; "dsa", 7; "ds", 11; ]
    (List.of_enum @@ Enum.group_assoc (=) (+) 0 @@ List.enum ["ds",1; "ds",2; "dsa",3; "dsa",4; "ds", 1; "ds", 10]);
  OUnit.assert_equal ~msg:"2"
    []
    (List.of_enum @@ Enum.group_assoc (=) (+) 0 @@ List.enum []);
end

let () = test "Enum.join" @@ fun () ->
  let printer = strl (uncurry @@ (sprintf "%s, %s" $$ Option.map_default string_of_int "NONE")) in
  let t ?left ?right ?multi e1 e2 expect =
    Enum.join ?left ?right ?multi compare (List.enum e1) (List.enum e2) |> List.of_enum |>
    OUnit.assert_equal ~printer expect
  in
  t ~left:true ~right:true [1;2;3;4;] [0;2;4;8;] [ None, Some 0; Some 1, None; Some 2, Some 2; Some 3, None; Some 4, Some 4; None, Some 8; ];
  t ~left:true ~right:true [0;1;2;3;] [4;5;6;7;] [ Some 0, None; Some 1, None; Some 2, None; Some 3, None; None, Some 4; None, Some 5; None, Some 6; None, Some 7; ];
  t ~left:true ~right:true [4;5;6;7;] [0;1;2;3;] [ None, Some 0; None, Some 1; None, Some 2; None, Some 3; Some 4, None; Some 5, None; Some 6, None; Some 7, None; ];
  t ~left:true ~right:true [0;1;2;3;] [0;3;] [ Some 0, Some 0; Some 1, None; Some 2, None; Some 3, Some 3; ];
  t ~left:true ~right:true [1;] [0;1;1;1;2;] [ None, Some 0; Some 1, Some 1; Some 1, Some 1; Some 1, Some 1; None, Some 2; ];
  t ~left:true ~right:true [1;] [0;1;1;] [ None, Some 0; Some 1, Some 1; Some 1, Some 1; ];
  t ~left:true ~right:true [1;2;] [0;1;1;] [ None, Some 0; Some 1, Some 1; Some 1, Some 1; Some 2, None; ];
  t ~left:true ~right:true ~multi:true [1;2;] [2;2;3;] [ Some 1, None; Some 2, Some 2; Some 2, Some 2; None, Some 3; ];
  t ~left:true ~right:true ~multi:false [1;2;] [2;2;3;] [ Some 1, None; Some 2, Some 2; None, Some 2; None, Some 3; ];
  ()

let () = test "Enum.join*" @@ fun () ->
  let printer = strl (function `Left x -> sprintf "L %d" x | `Right x -> sprintf "R %d" x | `Both (x,y) -> sprintf "(%d,%d)" x y) in
  let t join e1 e2 expect =
    let expect = List.map (function None, None -> assert false | None, Some x -> `Right x | Some x, None -> `Left x | Some x, Some y -> `Both (x,y)) expect in
    join Factor.Int.compare id (List.enum e1) (List.enum e2) |> List.of_enum |>
    OUnit.assert_equal ~printer expect
  in
  t Enum.join_full_multi_by_key [1;2;3;4;] [0;2;4;8;] [ None, Some 0; Some 1, None; Some 2, Some 2; Some 3, None; Some 4, Some 4; None, Some 8; ];
  t Enum.join_full_multi_by_key [0;1;2;3;] [4;5;6;7;] [ Some 0, None; Some 1, None; Some 2, None; Some 3, None; None, Some 4; None, Some 5; None, Some 6; None, Some 7];
  t Enum.join_full_multi_by_key [4;5;6;7;] [0;1;2;3;] [ None, Some 0; None, Some 1; None, Some 2; None, Some 3; Some 4, None; Some 5, None; Some 6, None; Some 7, None];
  t Enum.join_full_multi_by_key [0;1;2;3;] [0;3;] [ Some 0, Some 0; Some 1, None; Some 2, None; Some 3, Some 3; ];
  t Enum.join_full_multi_by_key [1;] [0;1;1;1;2;] [ None, Some 0; Some 1, Some 1; Some 1, Some 1; Some 1, Some 1; None, Some 2; ];
  t Enum.join_full_multi_by_key [1;] [0;1;1;] [ None, Some 0; Some 1, Some 1; Some 1, Some 1; ];
  t Enum.join_full_multi_by_key [1;2;] [0;1;1;] [ None, Some 0; Some 1, Some 1; Some 1, Some 1; Some 2, None; ];
  t Enum.join_full_multi_by_key [1;2;] [2;2;3;] [ Some 1, None; Some 2, Some 2; Some 2, Some 2; None, Some 3; ];
  t Enum.join_full_multi_by_key [2;2;3;] [1;2;] [ None, Some 1; Some 2, Some 2; Some 2, None; Some 3, None; ];
  t Enum.join_full_by_key       [1;2;] [2;2;3;] [ Some 1, None; Some 2, Some 2; None, Some 2; None, Some 3; ];
  ()

let () = test "Enum.uniq" begin fun () ->
  OUnit.assert_equal ~msg:"1" ~printer:(strl id)
    ["ds"; "dsa"; "ds"; ]
    (List.of_enum @@ Enum.uniq (=) @@ List.enum ["ds"; "ds"; "dsa"; "dsa"; "ds"; "ds"]);
  OUnit.assert_equal ~msg:"2"
    []
    (List.of_enum @@ Enum.uniq (=) @@ List.enum []);
  OUnit.assert_equal ~msg:"3" ~printer:(strl string_of_int)
    [1;20;1;2;3;44]
    (List.of_enum @@ Enum.uniq (fun x y -> x mod 10 = y mod 10) @@ List.enum [1;11;20;100;0;1;2;3;133;44]);
  OUnit.assert_equal ~msg:"4" ~printer:Std.dump
    [(1, 1); (2, 2); (3, 1); (1, 4); (4, 1)]
    (List.of_enum @@ Enum.count_unique (=) @@ List.enum [1;2;2;3;1;1;1;1;4;]);
end

let () = test "Enum.take" begin fun () ->
  let e = Enum.take 3 (Enum.empty ()) in
  OUnit.assert_bool "is_empty" (Enum.is_empty e);
  OUnit.assert_bool "peek None" (Enum.peek e = None);
  let e = Enum.take 3 (List.enum @@ List.init 10 id) in
  OUnit.assert_equal ~printer:(strl string_of_int) [0;1;2] (List.of_enum e)
end

let () = test "Enum.iter_while" begin fun () ->
  let e = List.enum [1;2;3;4;5;6;7;] in
  Enum.iter_while (fun x -> if x = 2 then Enum.iter_while (fun x -> x < 6) e; x < 4) e;
  OUnit.assert_equal ~printer:(strl string_of_int) [6;7] (List.of_enum e)
end

module LRU = struct
  module L = Cache.LRU(struct type t = int let equal = (=) let hash x = x end)

  let () = test "LRU.put simple" begin fun () ->
      let size = 5 in
      let cache = L.create size in
      L.put cache 1 "a";
      assert_equal (L.lru_free cache) (size - 1);
      assert_equal (L.lfu_free cache) size;
      let value = L.get cache 1 in
      assert_equal ~msg:"insert_hashtbl" value "a";
      assert_equal (L.lru_free cache) size;
      assert_equal (L.lfu_free cache) (size - 1);
      L.put cache 1 "b";
      assert_equal (L.lru_free cache) size;
      assert_equal (L.lfu_free cache) (size - 1);
      assert_equal ~msg:"insert_hashtbl" (L.get cache 1) "b"
    end

  let () = test "LRU evict lru" begin fun () ->
      let size = 3 in
      let cache = L.create size in
      L.put cache 1 "a";
      L.put cache 2 "b";
      L.put cache 3 "c";
      assert_equal (L.lru_free cache) 0;
      assert_equal (L.lfu_free cache) 3;
      L.put cache 4 "c";
      assert_equal (L.lru_free cache) 0;
      assert_equal (L.lfu_free cache) 3;
      assert_equal ~printer:(function Some s -> sprintf "some %s" s | None -> "none") (try Some (L.get cache 1) with Not_found -> None) None;
      assert_bool "key 2" (L.mem cache 2);
      assert_bool "key 3" (L.mem cache 3);
      assert_bool "key 4" (L.mem cache 4);
    end

  let () = test "LRU evict lfu" begin fun () ->
      let size = 3 in
      let cache = L.create size in
      L.put cache 1 "a";
      L.put cache 2 "b";
      L.put cache 3 "c";
      assert_equal (L.get cache 1) "a";
      assert_equal (L.lru_free cache) 1;
      assert_equal (L.lfu_free cache) 2;
      L.put cache 4 "d";
      assert_equal (L.lru_free cache) 0;
      assert_equal (L.lfu_free cache) 2;
      let _ = L.get cache 2 in
      let _ = L.get cache 3 in
      assert_equal (L.lru_free cache) 2;
      assert_equal (L.lfu_free cache) 0;
      let _ = L.get cache 2 in
      assert_equal (L.lru_free cache) 2;
      assert_equal (L.lfu_free cache) 0;
      let _ = L.get cache 4 in
      assert_equal (L.lru_free cache) 3;
      assert_equal (L.lfu_free cache) 0;
      assert_bool "key 1 evicted" ( not @@ L.mem cache 1)
    end

  let () = test "LRU bounded" begin fun () ->
      let size = 2 in
      let cache = L.create size in
      for i = 0 to 20 do
        L.put cache i "a";
      done;
      assert_equal (L.lru_free cache) 0;
      assert_equal (L.lfu_free cache) 2;
      assert_equal (L.size cache) 2
    end

  let () = test "LFU keep" begin fun () ->
      let size = 2 in
      let cache = L.create size in
      L.put cache 1 "a";
      L.put cache 2 "b";
      let _ = L.get cache 2 in
      let _ = L.get cache 1 in
      for i = 3 to 6 do
        L.put cache i "b";
        (*let _ = L.get cache (i - 1) in*)
        let _ = L.get cache 1 in
        ()
      done;
      assert_equal (L.lru_free cache) 0;
      assert_equal (L.lfu_free cache) 0;
      assert_bool "key 1 kept" (L.mem cache 1)
    end

  let () = test "LFU remove" begin fun () ->
      let size = 2 in
      let cache = L.create size in
      L.put cache 1 "a";
      L.remove cache 1;
      assert_equal (L.lru_free cache) 2;
      assert_equal (L.lfu_free cache) 2;
      assert_bool "key 1 removed" (not @@ L.mem cache 1);
      L.put cache 2 "b";
      L.put cache 3 "c";
      let _ = L.get cache 2 in
      L.put cache 4 "d";
      L.remove cache 2;
      assert_equal (L.lfu_free cache) 2;
      assert_equal (L.lru_free cache) 0;
      assert_bool "key 2 removed" (not @@ L.mem cache 2);
      assert_bool "key 3 present" (L.mem cache 3)
    end
end

let () = test "Timer.start" begin fun () ->
    let timer = new Action.timer_start 0.5 in
    assert_bool "timer initially not empty" (timer#json = []);
    timer#record "mark" 0.5;
    assert_bool "timer mark not 0" (timer#json = [("mark", `Int 0)]);
    timer#record "mark2" 1.0;
    assert_bool "timer mark2 not 500ms" (timer#json = [("mark", `Int 0); ("mark2", `Int 500)]);
    timer#reset;
    assert_bool "timer not empty" (timer#json = []);
  end

module CONV_Netconversion =
struct
  let upoints s = Netconversion.uarray_of_ustring `Enc_utf8 s
  let ustring a = Netconversion.ustring_of_uarray `Enc_utf8 a
end

let () = test "idn" @@ fun () ->
  let module I = Idn.Make(CONV_Netconversion) in
  I.self_test ()

module Bit_list_test = Bit_struct_list.Make(struct let item_bits = 3 let pp = string_of_int end)

let () = test "bit_struct_list" @@ fun () ->
  let printer l = strl string_of_int l in
  let open Bit_list_test in
  let t l = OUnit.assert_equal ~printer l (to_list @@ inject @@ project @@ of_list l) in
  t [ 0; 1; 2; 3; 4; 5; 6; 7; 6; 5; 4; 3; 2; 1; 0 ];
  t [ 0; 1; 2; 3; 4; 5; 6; 7; 6; 5; 4; 3; 2; 1 ];
  t [ 7; 3; 1; 5; 0; 4; 4; 2; 7; 7; 7; 1; 0; 0; 0; 5; 3; 5 ];
  t [ ];
  t [ 0 ];
  t [ 7 ];
  t [ 7; 1 ];
  t [ 1; 5; 7 ];
  t [ 1; 1; 1; 1 ];
  t [ 2; 3; 2; 0; 5 ];
  t [ 0; 1; 2; 3; 4; 5; 6; 7 ];
  ()

let () = test "Web.htmldecode" @@ fun () ->
  assert_equal (Web.htmldecode "A &lt;p&gt; tag &amp; a &lt;div&gt; tag.") "A <p> tag & a <div> tag.";
  ()

let () = test "Web.htmlencode" @@ fun () ->
  assert_equal (Web.htmlencode "A <p> tag & a <div> tag.") "A &lt;p&gt; tag &amp; a &lt;div&gt; tag.";
  ()

let () = test "Web.htmlencode resize" @@ fun () ->
  assert_equal
    (Web.htmlencode "&&&&&&&&&&&")
    "&amp;&amp;&amp;&amp;&amp;&amp;&amp;&amp;&amp;&amp;&amp;";
  ()

let () = test "Netencoding.Html.encode_utf8 agrees with generic encoder" @@ fun () ->
  let reference =
    Netencoding.Html.encode ~in_enc:`Enc_utf8 ~out_enc:`Enc_utf8 ()
  in
  (* let state = Random.State.make [| 0x51a7; 0x8f8; 1234 |] in *)
  let state = Random.State.make_self_init () in
  let unsafe_chars = "<>\"&\000\001\127" in
  let rec random_scalar () =
    let p = Random.State.int state 0x110000 in
    if (p >= 0xd800 && p < 0xe000) || p = 0xfffe || p = 0xffff then
      random_scalar ()
    else
      p
  in
  let random_codepoint () =
    match Random.State.int state 10 with
    | 0 | 1 ->
        Char.code
          unsafe_chars.[Random.State.int state (String.length unsafe_chars)]
    | 2 | 3 | 4 | 5 -> Random.State.int state 128
    | _ -> random_scalar ()
  in
  let check case codepoints =
    let input = Netconversion.ustring_of_uarray `Enc_utf8 codepoints in
    assert_equal
      ~msg:(sprintf "generated UTF-8 case %d (%d code points)" case
              (Array.length codepoints))
      (reference input)
      (Netencoding.Html.encode_utf8 input)
  in
  check 0
    [| 0x0000; 0x0001; 0x0022; 0x0026; 0x003c; 0x003e; 0x007f; 0x0080;
       0x07ff; 0x0800; 0xd7ff; 0xe000; 0xfffd; 0x10000; 0x10ffff |];
  let fixed_lengths = [ 0; 1; 2; 15; 16; 31; 32; 127; 249; 250; 251; 1000 ] in
  List.iteri
    (fun i len -> check (i + 1) (Array.init len (fun _ -> random_codepoint ())))
    fixed_lengths;
  let n_iter = 500 in
  for _i = 1 to n_iter do
    let len =
      match Random.State.int state 4 with
      | 0 -> Random.State.int state 17
      | 1 -> Random.State.int state 257
      | 2 -> 249 + Random.State.int state 3
      | _ -> Random.State.int state 1025
    in
    check (_i + List.length fixed_lengths)
      (Array.init len (fun _ -> random_codepoint ()))
  done

let () = test "Netencoding.Html.encode_utf8 rejects invalid UTF-8" @@ fun () ->
  assert_raises Netconversion.Malformed_code (fun () ->
      ignore (Netencoding.Html.encode_utf8 "\xC3\x28"))

module Reference_urlencode = struct
  let hex_digits =
    [| '0'; '1'; '2'; '3'; '4'; '5'; '6'; '7'; '8'; '9'; 'A'; 'B'; 'C'; 'D'; 'E'; 'F'; |]
  let to_hex2 k =
    let s = Bytes.create 2 in
    Bytes.set s 0 hex_digits.((k lsr 4) land 15);
    Bytes.set s 1 hex_digits.(k land 15);
    Bytes.unsafe_to_string s

  let url_encoding_re = Netstring_str.regexp "[^A-Za-z0-9_.!*-]"

  let encode ?(plus = true) s =
    Netstring_str.global_substitute url_encoding_re
      (fun r _ ->
        match Netstring_str.matched_string r s with
        | " " when plus -> "+"
        | x ->
            let k = Char.code x.[0] in
            "%" ^ to_hex2 k)
      s
end

let test_urlencode ~plus =
  test (sprintf "Netencoding.Url.encode ~plus:%b" plus) @@ fun () ->
  let state = Random.State.make_self_init () in
  let safe_chars =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789_.!*-"
  in
  let unsafe_chars = " +%/~&=\000\001\127\128\255" in
  let random_char () =
    match Random.State.int state 10 with
    | 0 | 1 | 2 | 3 ->
        safe_chars.[Random.State.int state (String.length safe_chars)]
    | 4 | 5 | 6 ->
        unsafe_chars.[Random.State.int state (String.length unsafe_chars)]
    | _ -> Char.chr (Random.State.int state 256)
  in
  let check case input =
    assert_equal ~printer:(Printf.sprintf "%S")
      ~msg:(sprintf "generated URL-encoding case %d (%d bytes)" case
              (String.length input))
      (Reference_urlencode.encode ~plus input)
      (Netencoding.Url.encode ~plus input)
  in
  check 0 (String.init 256 Char.chr);
  let fixed_lengths = [ 0; 1; 2; 15; 16; 31; 32; 127; 249; 250; 251; 1000 ] in
  List.iteri
    (fun i len -> check (i + 1) (String.init len (fun _ -> random_char ())))
    fixed_lengths;
  let n_iter = 500 in
  for i = 1 to n_iter do
    let len =
      match Random.State.int state 4 with
      | 0 -> Random.State.int state 17
      | 1 -> Random.State.int state 257
      | 2 -> 249 + Random.State.int state 3
      | _ -> Random.State.int state 1025
    in
    check (i + List.length fixed_lengths)
      (String.init len (fun _ -> random_char ()))
  done

let () =
  test_urlencode ~plus:true;
  test_urlencode ~plus:false

let () = test "Web.urldecode" @@ fun () ->
  assert_equal (Web.urldecode "Hello+G%C3%BCnter") "Hello Günter";
  ()

let () = test "Web.urlencode" @@ fun () ->
  assert_equal (Web.urlencode "Hello Günter") "Hello+G%C3%BCnter";
  ()

let () = test "Action.make_config_lines" @@ fun () ->
  let config_lines = [
    "";
    "foobar";
    "# only comment line";
    "arg # a comment";
    "test # comment1 # comment2 ";
    "  test # comment ";
    "foo";
    "  baz";
    "bar  ";
  ] in
  assert_equal ~printer:(Stre.list (Printf.sprintf "%S")) (Action.make_config_lines config_lines) [
    "foobar";
    "arg";
    "test";
    "test";
    "foo";
    "baz";
    "bar"
  ]

let () =
  let open Lwt.Syntax in
  let rec pings f = function
    | [] -> Lwt.return_unit
    | t :: ts ->
        let* () = Lwt_unix.sleep t in
        f ();
        pings f ts
  in
  test "Lwt_util.idle_check" @@ fun () ->
  let accumulator = ref 0 in
  let (s, w) = Lwt_util.idle_check ~interval:0.01 in
  Lwt_main.run (
    Lwt.pick [
      pings (fun () -> incr accumulator; s ()) [0.001; 0.001; 0.001; 1.];
      w
    ]
  );
  assert_equal !accumulator 3;
  let (s, w) = Lwt_util.idle_check ~interval:0.01 in
  Lwt_main.run (
    Lwt.pick [
      pings (fun () -> incr accumulator; s ()) [0.001; 1.];
      w
    ]
  );
  assert_equal !accumulator 4;
  ()

let with_temp_path name f =
  let path = Filename.concat (Filename.get_temp_dir_name ()) name in
  (try Sys.remove path with _ -> ());
  Fun.protect ~finally:(fun () -> try Sys.remove path with _ -> ()) (fun () -> f path)

let () = test "Files.save_as writes to new regular file" @@ fun () ->
  with_temp_path "test_save_as_new.txt" @@ fun path ->
  Files.save_as path (fun oc -> output_string oc "hello\n");
  let content = In_channel.with_open_text path In_channel.input_all in
  assert_equal ~printer:id "hello\n" content

let () = test "Files.save_as overwrites existing regular file" @@ fun () ->
  with_temp_path "test_save_as_overwrite.txt" @@ fun path ->
  Out_channel.with_open_text path (fun oc -> output_string oc "old\n");
  Files.save_as path (fun oc -> output_string oc "new\n");
  let content = In_channel.with_open_text path In_channel.input_all in
  assert_equal ~printer:id "new\n" content

let () = test "Files.save_as no temp file left on success" @@ fun () ->
  with_temp_path "test_save_as_no_temp.txt" @@ fun path ->
  Files.save_as path (fun oc -> output_string oc "data\n");
  let temp = Printf.sprintf "%s.save.%d.%d.tmp" path (U.gettid ()) (Thread.id @@ Thread.self ()) in
  assert_bool "temp file should not exist" (not (Sys.file_exists temp))

let () = test "Files.save_as no temp file left on failure" @@ fun () ->
  with_temp_path "test_save_as_fail.txt" @@ fun path ->
  (try Files.save_as path (fun _oc -> failwith "boom") with Failure _ -> ());
  let temp = Printf.sprintf "%s.save.%d.%d.tmp" path (U.gettid ()) (Thread.id @@ Thread.self ()) in
  assert_bool "temp file should not exist" (not (Sys.file_exists temp));
  assert_bool "target file should not exist" (not (Sys.file_exists path))

let () = test "Files.save_as closes the channel and preserves the target on flush failure" @@ fun () ->
  skip_if (not (Sys.file_exists "/dev/full")) "requires /dev/full";
  with_temp_path "test_save_as_full.txt" @@ fun path ->
  with_temp_path "test_save_as_unrelated.txt" @@ fun unrelated ->
  Out_channel.with_open_text path (fun oc -> output_string oc "old");
  Out_channel.with_open_gen [Open_wronly] 0 "/dev/full" @@ fun full ->
  List.iter (fun flush_in_callback ->
    let saved = ref None in
    (try
       Files.save_as path (fun oc ->
         let fd = Unix.descr_of_out_channel oc in
         Unix.dup2 (Unix.descr_of_out_channel full) fd;
         saved := Some (oc, fd);
         output_string oc "corruption";
         if flush_in_callback then flush oc);
       assert_failure "expected a flush error"
     with Sys_error _ -> ());
    let oc, fd = Option.get !saved in
    (* Reopen the lowest free fd while the failed channel is still reachable. *)
    Out_channel.with_open_bin unrelated (fun other ->
      assert_equal ~msg:"expected descriptor reuse" fd (Unix.descr_of_out_channel other);
      flush_all ());
    assert_equal ~msg:"flush_all wrote to an unrelated file" ~printer:(sprintf "%S")
      "" (In_channel.with_open_bin unrelated In_channel.input_all);
    (match Unix.descr_of_out_channel oc with
     | exception Sys_error _ -> ()
     | _ -> assert_failure "output channel still open after flush failure");
    assert_equal ~printer:id "old" (In_channel.with_open_text path In_channel.input_all)
  ) [true; false]

let () = test "Files.save_as writes to /dev/null without error" @@ fun () ->
  Files.save_as "/dev/null" (fun oc -> output_string oc "discarded\n");
  let temp = Printf.sprintf "/dev/null.save.%d.%d.tmp" (U.gettid ()) (Thread.id @@ Thread.self ()) in
  assert_bool "temp file should not exist" (not (Sys.file_exists temp));
  assert_bool "/dev/null should be a char device" ((Unix.stat "/dev/null").st_kind = Unix.S_CHR)

let () = test "Files.save_as writes to named pipe (FIFO)" @@ fun () ->
  with_temp_path "test_save_as_fifo" @@ fun fifo_path ->
  Unix.mkfifo fifo_path 0o644;
  let received = ref "" in
  let reader = Thread.create (fun () -> received := In_channel.with_open_text fifo_path In_channel.input_all) () in
  Files.save_as fifo_path (fun oc -> output_string oc "fifo data\n");
  Thread.join reader;
  assert_equal ~printer:id "fifo data\n" !received

let () = test "Files.save_as no temp file created for FIFO" @@ fun () ->
  with_temp_path "test_save_as_fifo2" @@ fun fifo_path ->
  Unix.mkfifo fifo_path 0o644;
  let reader = Thread.create (fun () -> ignore (In_channel.with_open_text fifo_path In_channel.input_all)) () in
  Files.save_as fifo_path (fun oc -> output_string oc "data\n");
  Thread.join reader;
  let temp = Printf.sprintf "%s.save.%d.%d.tmp" fifo_path (U.gettid ()) (Thread.id @@ Thread.self ()) in
  assert_bool "temp file should not exist" (not (Sys.file_exists temp))

let () = test "Files.save_as writes through symlink without clobbering it" @@ fun () ->
  with_temp_path "test_save_as_symlink_target.txt" @@ fun target ->
  with_temp_path "test_save_as_symlink_link.txt" @@ fun link ->
  Out_channel.with_open_text target (fun oc -> output_string oc "old\n");
  Unix.symlink target link;
  Files.save_as link (fun oc -> output_string oc "new\n");
  assert_bool "symlink should still be a symlink" ((Unix.lstat link).st_kind = Unix.S_LNK);
  let content = In_channel.with_open_text target In_channel.input_all in
  assert_equal ~printer:id "new\n" content

let () = test "Files.save_as fails on broken symlink" @@ fun () ->
  with_temp_path "test_save_as_symlink_target.txt" @@ fun target ->
  with_temp_path "test_save_as_symlink_link.txt" @@ fun link ->
  Unix.symlink target link;
  try
    Files.save_as link (fun oc -> output_string oc "new\n");
    assert_failure "should fail on broken symlink"
  with Unix.Unix_error(Unix.ENOENT, "realpath", _) -> ()

let () = test "Logfmt" begin fun () ->
  let eq name expected got =
    assert_equal ~msg:name ~printer:(fun s -> sprintf "%S" s) expected got
  in
  eq "empty" "" (Logfmt.to_string []);
  eq "safe" "k=v" (Logfmt.to_string ["k","v"]);
  eq "multiple" "a=1 b=2" (Logfmt.to_string [("a","1");("b","2")]);
  eq "empty value" "k=" (Logfmt.to_string ["k",""]);
  eq "space" {|k="hello world"|} (Logfmt.to_string ["k","hello world"]);
  eq "newline" {|k="a\nb"|} (Logfmt.to_string ["k","a\nb"]);
  eq "quote" {|k="a\"b"|} (Logfmt.to_string ["k","a\"b"]);
  eq "backslash" {|k="a\\b"|} (Logfmt.to_string ["k","a\\b"]);
  eq "utf8" {|k="é"|} (Logfmt.to_string ["k","é"]);
end

let () = test "Logfmt.Parser" begin fun () ->
  let p = Logfmt.Parser.create () in
  let parse s = Logfmt.Parser.parse p s in
  let pairs name expected raw =
    assert_equal ~msg:name
      ~printer:(fun pairs -> sprintf "[%s]" (String.concat "; " (List.map (fun (k,v) -> sprintf "%S=%S" k v) pairs)))
      expected (parse raw)
  in
  pairs "empty string" [] "";
  pairs "spaces only" [] "   ";
  pairs "simple" ["k","v"] "k=v";
  pairs "multiple" [("a","1");("b","2")] "a=1 b=2";
  pairs "extra spaces" [("a","1");("b","2")] "  a=1   b=2  ";
  pairs "empty value" ["k",""] "k=";
  pairs "key only" ["k",""] "k";
  pairs "quoted space" ["k","hello world"] {|k="hello world"|};
  pairs "quoted empty" ["k",""] {|k=""|};
  pairs "escape newline" ["k","a\nb"] {|k="a\nb"|};
  pairs "escape tab" ["k","a\tb"] {|k="a\tb"|};
  pairs "escape carriage return" ["k","a\rb"] {|k="a\rb"|};
  pairs "escape backslash" ["k","a\\b"] {|k="a\\b"|};
  pairs "escape quote" ["k","a\"b"] {|k="a\"b"|};
  pairs "escape hex ctrl-A" ["k","a\x01b"] {|k="a\x01b"|};
  pairs "escape hex backspace" ["k","a\x08b"] {|k="a\x08b"|};
  pairs "utf8 unquoted" ["k","café"] "k=café";
  pairs "utf8 quoted" ["k","café"] {|k="café"|};
  pairs "unclosed quote" ["k","hello"] {|k="hello|};
  pairs "multiple quoted" [("msg","hello world");("n","42")] {|msg="hello world" n=42|};
  (* round-trip: to_string output must parse back to the original pairs *)
  let rt name pairs =
    assert_equal ~msg:("round-trip: " ^ name)
      ~printer:(fun pairs -> sprintf "[%s]" (String.concat "; " (List.map (fun (k,v) -> sprintf "%S=%S" k v) pairs)))
      pairs (parse (Logfmt.to_string pairs))
  in
  rt "safe" ["k","v"];
  rt "space in value" ["k","hello world"];
  rt "newline in value" ["k","a\nb"];
  rt "tab in value" ["k","a\tb"];
  rt "backslash in value" ["k","a\\b"];
  rt "quote in value" ["k","a\"b"];
  rt "ctrl-A" ["k","\x01"];
  rt "backspace" ["k","\x08"];
  rt "all low ctrl chars" ["k", String.init 32 Char.chr];
  rt "utf8" ["k","café"];
  rt "multiple" [("a","1");("b","hello world");("c","a\"b")];
end

let without_logging f =
  let log_output = Atomic.get Log.State.logger_target.output in
  Atomic.set Log.State.logger_target.output (fun level facil s -> !Log.State.hook level facil s);
  Std.finally (fun () -> Atomic.set Log.State.logger_target.output log_output) f ()

let with_log_hook f =
  let buf = Buffer.create 128 in
  let prev = !Log.State.hook in
  Log.State.hook := (fun _ _ s -> Buffer.add_string buf s);
  Std.finally (fun () -> Log.State.hook := prev) f ();
  buf

let () = test "Log.pairs" begin fun () ->
  let prev_utc = !Log.State.utc_timezone in

  (* suppress output *)
  without_logging @@ fun () ->

  Log.State.utc_timezone := true;
  let run () =
    let ts = 1700000000. in (* 2023-11-14 22:13:20 UTC *)
    let log = Log.from "logtest" in
    let check ~msg ~suffix out =
      assert_bool (sprintf "%s: expected suffix %S, got %S" msg suffix out)
        (Stre.ends_with out suffix)
    in
    let run action =
      let out = Buffer.contents (with_log_hook action) in
      assert_bool ("facility in output: " ^ out) (Stre.exists out "[logtest:");
      assert_bool ("ts in output: " ^ out) (Stre.exists out "2023-11-14");
      out
    in
    let out = run (fun () -> log#info ~ts ~pairs:["k","v"] "hello %d" 42) in
    check ~msg:"pairs suffix" ~suffix:" hello 42 k=v\n" out;
    let out = run (fun () -> log#info ~ts "plain") in
    check ~msg:"no pairs" ~suffix:" plain\n" out;
    let out = run (fun () -> log#warn ~ts ~pairs:[("a","1");("quoted","he said \"hi\"")] "m") in
    check ~msg:"escape+multi" ~suffix:({| m a=1 quoted="he said \"hi\""|} ^ "\n") out;
    assert_bool ("warn level: " ^ out) (Stre.exists out "[logtest:warn]")
  in
  Std.finally
    (fun () -> Log.State.utc_timezone := prev_utc)
    run ()
end

let () = test "Log.empty_config" begin fun () ->
  Log.set_loglevels ""
end

let () = test "Log.filter" begin fun () ->
  let log = Log.from "filtertest" in
  let prev_level = log#level in
  log#allow `Warn;
  Std.finally (fun () -> log#allow prev_level) (fun () ->
    let buf = with_log_hook (fun () ->
      log#info "suppressed";
      log#warn "kept"
    ) in
    let out = Buffer.contents buf in
    assert_bool ("only warn survives: " ^ out) (not (Stre.exists out "suppressed"));
    assert_bool ("warn kept: " ^ out) (Stre.exists out "kept")
  ) ()
end

(*
 let () = test "time race" begin fun () ->
  let work i s () =
    for _ = 1 to 1_000_000 do
      let t = Time.gmt_string @@ Time.seconds @@ i * 1_000 in
      if t <> s then Exn.fail "worker %d : expected %s got %s" i s t
    done
  in
  List.init 4 (fun i -> let s = Time.gmt_string @@ Time.seconds @@ i * 1_000 in Domain.spawn (work i s)) |> List.iter Domain.join
end *)

let tests () =
  let (_:test_results) = run_test_tt_main ("devkit" >::: List.rev !tests) in
  ()

let () =
  match Action.args with
  | ["http";port] -> Test_httpev.run (int_of_string port)
  | _ -> tests ()
