exception Error of Luv.Error.t * string

let () =
  Printexc.register_printer (function
    | Error (error, operation) ->
      Some (Printf.sprintf "%s: %s" operation (Luv.Error.strerror error))
    | _ -> None)

let get ~operation = function
  | Ok value -> value
  | Error error -> raise (Error (error, operation))

let rec read file buffer =
  match Luv.File.Sync.read file [buffer] with
  | Error `EINTR -> read file buffer
  | result -> get ~operation:"read" result |> Unsigned.Size_t.to_int

let write_all file content =
  let buffer = Luv.Buffer.from_string content in
  let rec loop offset =
    let length = Luv.Buffer.size buffer - offset in
    if length > 0 then
      match
        Luv.File.Sync.write file [Luv.Buffer.sub buffer ~offset ~length]
      with
      | Error `EINTR -> loop offset
      | result ->
        let written = get ~operation:"write" result |> Unsigned.Size_t.to_int in
        if written = 0 then raise (Error (`EIO, "write"));
        loop (offset + written)
  in
  loop 0

let with_file ~path ~flags ~perm f =
  let file =
    Luv.File.Sync.open_ ~mode:[`NUMERIC perm] path flags |> get ~operation:path
  in
  Fun.protect
    ~finally:(fun () -> ignore (Luv.File.Sync.close file))
    (fun () -> f file)

let load path =
  try
    with_file ~path ~flags:[`RDONLY] ~perm:0 (fun file ->
        let buffer = Luv.Buffer.create 65536 in
        let content = Buffer.create 4096 in
        let rec loop () =
          match read file buffer with
          | 0 -> Buffer.contents content
          | length ->
            Buffer.add_string content
              (Luv.Buffer.to_string (Luv.Buffer.sub buffer ~offset:0 ~length));
            loop ()
        in
        Some (loop ()))
  with Error _ -> None

let save ~append ~create path content =
  let perm, flags =
    match create with
    | `Exclusive perm -> (perm, [`WRONLY; `CREAT; `EXCL])
    | `Or_truncate perm -> (perm, [`WRONLY; `CREAT; `TRUNC])
  in
  let flags = if append then `APPEND :: flags else flags in
  with_file ~path ~flags ~perm (fun file -> write_all file content)

let exists ~follow path =
  let stat = if follow then Luv.File.Sync.stat else Luv.File.Sync.lstat in
  Result.is_ok (stat path)
