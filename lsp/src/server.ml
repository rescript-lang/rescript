module Io : sig
  type 'a t = unit -> 'a

  val return : 'a -> 'a t
  val raise : exn -> 'a t
  val await : 'a t -> 'a
  module O : sig
    (* Consumed by the external Lsp.Io.Make functor, outside Reanalyze's scan. *)
    val ( let+ ) : 'a t -> ('a -> 'b) -> 'b t [@@live]
    val ( let* ) : 'a t -> ('a -> 'b t) -> 'b t [@@live]
  end
end = struct
  (* Dispatch is serialized. Deferred calls satisfy Lsp.Io.Make without a
     scheduler or promises; libuv performs the actual blocking I/O. *)
  type 'a t = unit -> 'a

  let await t = t ()
  let return value () = value
  let raise exn () = raise exn

  module O = struct
    let ( let+ ) x f () = f (x ())
    let ( let* ) x f () = f (x ()) ()
  end
end

module Chan : sig
  type input
  type output

  val of_file : Luv.File.t -> input
  val output : Luv.File.t -> output

  val read_line : input -> string option Io.t
  val read_exactly : input -> int -> string option Io.t
  val write : output -> string list -> unit Io.t
end = struct
  type input = {
    file: Luv.File.t;
    buffer: Luv.Buffer.t;
    mutable offset: int;
    mutable length: int;
    mutable eof: bool;
  }

  type output = Luv.File.t

  let of_file file =
    {
      file;
      buffer = Luv.Buffer.create 65536;
      offset = 0;
      length = 0;
      eof = false;
    }

  let output file = file

  let available input =
    if input.offset = input.length && not input.eof then (
      input.length <- Fs.read input.file input.buffer;
      input.offset <- 0;
      input.eof <- input.length = 0);
    input.length - input.offset

  let read_line input () =
    let line = Buffer.create 80 in
    let rec loop () =
      if available input = 0 then
        if Buffer.length line = 0 then None else Some (Buffer.contents line)
      else
        let ch = Luv.Buffer.get input.buffer input.offset in
        input.offset <- input.offset + 1;
        if ch = '\n' then Some (Buffer.contents line)
        else (
          Buffer.add_char line ch;
          loop ())
    in
    loop ()

  let read_exactly input size () =
    let body = Bytes.create size in
    (* Consume only the declared body, keeping prefetched bytes for the next
       header. The fixed read buffer does not limit the size of a message. *)
    let rec loop offset =
      if offset = size then Some (Bytes.unsafe_to_string body)
      else
        let length = min (size - offset) (available input) in
        if length = 0 then None
        else (
          Luv.Buffer.blit_to_bytes
            (Luv.Buffer.sub input.buffer ~offset:input.offset ~length)
            body ~destination_offset:offset;
          input.offset <- input.offset + length;
          loop (offset + length))
    in
    loop 0

  let write output str () = List.iter (Fs.write_all output) str
end

module Lsp_Io = Lsp.Io.Make (Io) (Chan)

let notification_of_jsonrpc notification =
  match Lsp.Client_notification.of_jsonrpc notification with
  | Ok notification -> notification
  | Error error -> raise (Lsp.Io.Error error)

module Request_id = struct
  type t = Jsonrpc.Id.t

  let equal = Jsonrpc.Id.equal
  let hash = Jsonrpc.Id.hash
end

module Request_id_table = Hashtbl.Make (Request_id)

type request_error =
  | Response_error of Jsonrpc.Response.Error.t
  | Decode_error of exn

type response_result =
  | Response_result :
      'a Lsp.Server_request.t * ('a, request_error) result
      -> response_result

type pending_request = Pending : 'a Lsp.Server_request.t -> pending_request

type request_context = {
  mutable next_id: int;
  pending: pending_request Request_id_table.t;
}

type 'a t = {channel: Chan.output; state: 'a; request_context: request_context}

let state t = t.state

let respond server response =
  Io.await @@ Lsp_Io.write server.channel @@ Response response

let notification notification server =
  let notification = Lsp.Server_notification.to_jsonrpc notification in
  Io.await @@ Lsp_Io.write server.channel @@ Notification notification

let request request server =
  let id = `Int server.request_context.next_id in
  server.request_context.next_id <- server.request_context.next_id + 1;
  Request_id_table.add server.request_context.pending id (Pending request);
  let request = Lsp.Server_request.to_jsonrpc_request request ~id in
  try Io.await @@ Lsp_Io.write server.channel @@ Request request
  with exn ->
    Request_id_table.remove server.request_context.pending id;
    raise exn

let handle_response (response : Jsonrpc.Response.t) server =
  match
    Request_id_table.find_opt server.request_context.pending response.id
  with
  | None -> None
  | Some (Pending request) -> (
    Request_id_table.remove server.request_context.pending response.id;
    match response.result with
    | Ok json ->
      let result =
        match Lsp.Server_request.response_of_json request json with
        | response -> Ok response
        | exception exn -> Error (Decode_error exn)
      in
      Some (Response_result (request, result))
    | Error err ->
      let result = Error (Response_error err) in
      Some (Response_result (request, result)))

let log_message_notification ~kind message server =
  notification
    (Lsp.Server_notification.LogMessage
       (Lsp.Types.LogMessageParams.create ~type_:kind ~message))
    server

let show_message_notification ~kind message server =
  notification
    (Lsp.Server_notification.ShowMessage
       (Lsp.Types.ShowMessageParams.create ~type_:kind ~message))
    server

type lifecycle = Awaiting_initialize | Running | Shutdown_requested

let error_response ~id ~code ~message =
  let err = Jsonrpc.Response.Error.make ~code ~message () in
  Jsonrpc.Response.{id; result = Error err}

let is_initialize_request (request : Jsonrpc.Request.t) =
  request.method_ = "initialize"

let is_shutdown_request (request : Jsonrpc.Request.t) =
  request.method_ = "shutdown"

let is_exit_notification (notification : Jsonrpc.Notification.t) =
  notification.method_ = "exit"

let exit_from_lifecycle lifecycle =
  let exit_code =
    match lifecycle with
    | Shutdown_requested -> 0
    | _ -> 1
  in
  exit exit_code

let rec input_loop ~input ~state with_ =
  match Io.await @@ Lsp_Io.read input with
  | Some packet ->
    let state = with_ state packet in
    input_loop ~input ~state with_
  (* Bad packets are recoverable, but retrying a broken descriptor would spin. *)
  | exception (Fs.Error _ as exn) -> raise exn
  | exception _ -> input_loop ~input ~state with_
  | None -> ()

let response_error_of_exn = function
  | Jsonrpc.Response.Error.E error -> error
  | exn ->
    Jsonrpc.Response.Error.make ~code:InternalError
      ~message:"uncaught exception"
      ~data:(`String (Printexc.to_string exn))
      ()

let listen ~input ~output ~on_request ~on_notification ~on_response ~state =
  let lifecycle = ref Awaiting_initialize in
  let handle_request server request =
    match !lifecycle with
    | Awaiting_initialize when not (is_initialize_request request) ->
      respond server
        (error_response ~id:request.id
           ~code:Jsonrpc.Response.Error.Code.ServerNotInitialized
           ~message:"Server has not received an initialize request");
      server.state
    | Running when is_initialize_request request ->
      respond server
        (error_response ~id:request.id
           ~code:Jsonrpc.Response.Error.Code.InvalidRequest
           ~message:"Server has already been initialized");
      server.state
    | Shutdown_requested ->
      respond server
        (error_response ~id:request.id
           ~code:Jsonrpc.Response.Error.Code.InvalidRequest
           ~message:"Server has already received a shutdown request");
      server.state
    | Awaiting_initialize | Running ->
      let result, state =
        try
          match Lsp.Client_request.of_jsonrpc request with
          | Error message ->
            let err =
              Jsonrpc.Response.Error.make ~code:InvalidParams ~message ()
            in
            (Error err, server.state)
          | Ok packed -> on_request packed server
        with exn -> (Error (response_error_of_exn exn), server.state)
      in
      let response = Jsonrpc.Response.{id = request.id; result} in
      respond server response;
      (match response.result with
      | Ok _ when is_initialize_request request -> lifecycle := Running
      | Ok _ when is_shutdown_request request -> lifecycle := Shutdown_requested
      | Ok _ | Error _ -> ());
      state
  in
  let handle_notification server notification =
    if is_exit_notification notification then exit_from_lifecycle !lifecycle
    else
      match !lifecycle with
      | Awaiting_initialize | Shutdown_requested -> server.state
      | Running -> (
        try on_notification (notification_of_jsonrpc notification) server
        with exn ->
          (* A notification has no response ID. Report its failure on stderr,
             keep the current state, and continue with the next message. *)
          Format.eprintf "Uncaught error when handling notification %s: %s@."
            notification.method_ (Printexc.to_string exn);
          server.state)
  in
  let input = Chan.of_file input in
  let channel = Chan.output output in
  let request_context = {next_id = 1; pending = Request_id_table.create 16} in
  input_loop ~input ~state (fun state packet ->
      let server = {channel; state; request_context} in
      match packet with
      | Notification notification -> handle_notification server notification
      | Request request -> handle_request server request
      | Batch_call calls ->
        List.fold_left
          (fun state call ->
            let server = {channel; state; request_context} in
            match call with
            | `Request request -> handle_request server request
            | `Notification notification ->
              handle_notification server notification)
          state calls
      | Response response -> (
        match handle_response response server with
        | Some response -> on_response response server
        | None -> state)
      | Batch_response responses ->
        List.fold_left
          (fun state response ->
            let server = {channel; state; request_context} in
            match handle_response response server with
            | Some response -> on_response response server
            | None -> state)
          state responses)
