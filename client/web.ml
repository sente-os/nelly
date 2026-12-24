module Client = Spindle_client

type request = {
  method_ : Mastodon.Api.method_;
  url : string;
  headers : (string * string) list;
  body : string;
}

type answer = { status : int; links : string option; text : string }

type t = {
  send : request -> (answer, string) result;
  listen :
    url:string ->
    headers:(string * string) list ->
    (name:string -> string -> unit) ->
    string;
}

(* A picture may be sent over a slow line. *)
let send_timeout = Mtime.Span.(2 * min)

(* A server says something at least every half minute, if only that it is
   there. *)
let silence = Mtime.Span.(90 * s)

let make web =
  let client = Guitype_web.client web in
  let send { method_; url; headers; body } =
    let method_ : Spindle_http.Meth.t =
      match method_ with
      | Get -> `GET
      | Post -> `POST
      | Put -> `PUT
      | Delete -> `DELETE
    in
    match
      Client.call client ~timeout:send_timeout ~decompress:true ~headers ~body
        method_ url
    with
    | Ok { status; headers; body; url = _ } ->
        Ok
          {
            status = Spindle_http.Status.to_int status;
            links = List.assoc_opt "link" headers;
            text = body;
          }
    | Error (#Client.error as e) -> Error (Client.error_to_string e)
  in
  let listen ~url ~headers hear =
    match
      Client.events client ~read_timeout:silence ~headers url
        (fun { name; data; id = _; retry_ms = _ } ->
          hear ~name data;
          `Continue)
    with
    | Ok (Finished _ | Stopped _) -> "the server ended it"
    | Ok (Answered { status; _ }) ->
        Printf.sprintf "the server answered %d"
          (Spindle_http.Status.to_int status)
    | Error (#Client.error as e) -> Client.error_to_string e
  in
  { send; listen }
