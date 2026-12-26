open Rescript_language_server_core

let with_file f =
  let path = Filename.temp_file "rescript-lsp-io-" ".tmp" in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () -> f ~path)

let with_input path f =
  Fs.with_file ~path ~flags:[`RDONLY] ~perm:0 (fun file ->
      f (Server.Chan.of_file file))

let%expect_test
    "libuv files preserve binary content and never overwrite an exclusive file"
    =
  with_file (fun ~path ->
      let content = "line\r\n" ^ String.make 150000 'x' ^ "\000end\n" in
      Fs.save ~append:false ~create:(`Or_truncate 0o600) path content;
      Printf.printf "binary contents round-trip: %b\n"
        (Fs.load path = Some content);
      (try Fs.save ~append:false ~create:(`Exclusive 0o600) path "replacement"
       with Fs.Error (`EEXIST, _) -> print_endline "exclusive create rejected");
      Printf.printf "existing contents retained: %b\n"
        (Fs.load path = Some content);
      Fs.save ~append:false ~create:(`Or_truncate 0o600) path "short";
      Printf.printf "truncation removes old contents: %b\n"
        (Fs.load path = Some "short");
      Printf.printf "missing file: %b\n" (Fs.load (path ^ ".missing") = None);
      Printf.printf "directory is not a readable file: %b\n"
        (Fs.load (Filename.dirname path) = None);
      Printf.printf "file exists: %b\n" (Fs.exists ~follow:false path);
      Printf.printf "missing file exists: %b\n"
        (Fs.exists ~follow:true (path ^ ".missing")));
  [%expect
    {|
    binary contents round-trip: true
    exclusive create rejected
    existing contents retained: true
    truncation removes old contents: true
    missing file: true
    directory is not a readable file: true
    file exists: true
    missing file exists: false
    |}]

let notification message =
  Jsonrpc.Packet.Notification (Jsonrpc.Notification.create ~method_:message ())

let%expect_test "libuv transport preserves large packets and adjacent frames" =
  with_file (fun ~path ->
      let packets =
        [notification (String.make 2100000 'x'); notification "next"]
      in
      Fs.with_file ~path ~flags:[`WRONLY; `TRUNC] ~perm:0 (fun file ->
          let output = Server.Chan.output file in
          List.iter
            (fun packet -> Server.Io.await (Server.Lsp_Io.write output packet))
            packets);
      with_input path (fun input ->
          List.iter
            (fun expected ->
              Printf.printf "packet preserved: %b\n"
                (Server.Io.await (Server.Lsp_Io.read input) = Some expected))
            packets;
          Printf.printf "EOF: %b\n"
            (Server.Io.await (Server.Lsp_Io.read input) = None)));
  [%expect
    {|
    packet preserved: true
    packet preserved: true
    EOF: true
    |}]

let%expect_test "libuv transport reads headers across buffer boundaries" =
  with_file (fun ~path ->
      let body = {|{"jsonrpc":"2.0","method":"next"}|} in
      let content =
        "X-Padding: " ^ String.make 65520 'x' ^ "\r\n"
        ^ Printf.sprintf "Content-Length: %d\r\n\r\n%s" (String.length body)
            body
      in
      Fs.save ~append:false ~create:(`Or_truncate 0o600) path content;
      with_input path (fun input ->
          Printf.printf "packet preserved: %b\n"
            (Server.Io.await (Server.Lsp_Io.read input)
            = Some (notification "next"));
          Printf.printf "EOF: %b\n"
            (Server.Io.await (Server.Lsp_Io.read input) = None)));
  [%expect {|
    packet preserved: true
    EOF: true
    |}]

let%expect_test "libuv transport reaches EOF after a truncated body" =
  with_file (fun ~path ->
      Fs.save ~append:false ~create:(`Or_truncate 0o600) path
        "Content-Length: 20\r\n\r\n{}";
      with_input path (fun input ->
          (try ignore (Server.Io.await (Server.Lsp_Io.read input))
           with Lsp.Io.Error message -> print_endline message);
          Printf.printf "EOF: %b\n"
            (Server.Io.await (Server.Lsp_Io.read input) = None)));
  [%expect {|
    unable to read json
    EOF: true
    |}]

let%expect_test "permanent transport errors do not retry the input loop" =
  with_file (fun ~path ->
      let file = Fs.get ~operation:path (Luv.File.Sync.open_ path [`RDONLY]) in
      ignore (Luv.File.Sync.close file);
      try
        Server.input_loop ~input:(Server.Chan.of_file file) ~state:()
          (fun () _ -> failwith "Unexpected packet")
      with Fs.Error (`EBADF, _) -> print_endline "Closed input rejected");
  [%expect {| Closed input rejected |}]
