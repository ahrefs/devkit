open Devkit

let ( let* ) = Lwt.bind

let request port payloads =
  Lwt_unix.with_timeout 5. @@ fun () ->
  let fd = Lwt_unix.socket PF_INET SOCK_STREAM 0 in
  let* () = Lwt_unix.connect fd (ADDR_INET (Unix.inet_addr_loopback, port)) in
  let oc = Lwt_io.of_fd ~mode:Output fd and ic = Lwt_io.of_fd ~mode:Input fd in
  let* () =
    Lwt_list.iter_s
      (fun s ->
        let* () = Lwt_io.write oc s in
        let* () = Lwt_io.flush oc in
        Lwt_unix.sleep 0.05)
      payloads
  in
  let* reply = Lwt_io.read ic in
  let* () = Lwt_unix.close fd in
  Lwt.return reply

let check name cond reply =
  if not cond then begin
    Printf.eprintf "FAIL %s, got:\n%s\n" name reply;
    exit 1
  end

let () =
  Lwt_main.run
  @@
  let stop, wake = Lwt.wait () in
  let sock = Lwt_unix.socket PF_INET SOCK_STREAM 0 in
  Lwt_unix.setsockopt sock SO_REUSEADDR true;
  let* () = Lwt_unix.bind sock (ADDR_INET (Unix.inet_addr_loopback, 0)) in
  Lwt_unix.listen sock 10;
  let port = match Lwt_unix.getsockname sock with ADDR_INET (_, p) -> p | _ -> assert false in
  let config =
    { Httpev.default with connection = ADDR_INET (Unix.inet_addr_loopback, port); exit_thread = Some stop; max_request_size = 1024 }
  in
  let answer _ (req : Httpev.request) = Httpev.Answer.text req.body in
  let server = Httpev.setup_fd_lwt sock config answer in
  let* huge = request port [ "POST / HTTP/1.0\r\nContent-Length: 4000000000\r\n\r\n" ] in
  check "content-length above max_request_size gets 413" (Stre.exists huge " 413 ") huge;
  let* ok = request port [ "POST / HTTP/1.0\r\nContent-Length: 10\r\n\r\nhello"; "world" ] in
  check "split body is echoed" (Stre.exists ok " 200 " && Stre.exists ok "\r\n\r\nhelloworld") ok;
  Lwt.wakeup wake ();
  let* () = server in
  print_endline "ok";
  Lwt.return_unit
