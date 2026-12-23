(* One request, whoever it is for: what signing in and a signed-in client
   share. *)

module Api = Mastodon.Api
module J = Wiretype

type error =
  [ `Unreachable of string
  | `Refused of string
  | `Signed_out
  | `Unreadable of string ]

let error_to_string = function
  | `Unreachable why -> "The server could not be reached: " ^ why
  | `Refused why -> "The server refused: " ^ why
  | `Signed_out -> "The server no longer knows this sign-in. Sign in again."
  | `Unreadable why -> why

type refusal = { error : string option; error_description : string option }
[@@deriving wiretype]

let refusal status text =
  let said =
    match J.Json.decode refusal_shape text with
    | Ok { error_description = Some why; _ } | Ok { error = Some why; _ } ->
        Some why
    | Ok { error = None; error_description = None }
    | Error (_ : J.Problem.t list) ->
        None
  in
  match (said, status) with
  | Some why, _ -> why
  | None, 429 -> "it was asked too much. Try again in a few minutes."
  | None, 404 -> "it has no such thing."
  | None, _ -> Printf.sprintf "it answered %d." status

let octet_stream : Spindle_http.Media_type.t =
  { type_ = "application"; subtype = "octet-stream"; parameters = [] }

(* Nothing a file holds by chance: it is made of the file's own digest. *)
let boundary contents = "nelly-" ^ Digest.to_hex (Digest.string contents)

let written : Api.body -> ((string * string) list * string, error) result =
  function
  | Empty -> Ok ([], "")
  | Form fields ->
      Ok
        ( [ ("content-type", "application/x-www-form-urlencoded") ],
          Spindle_http.Urlencoded.to_string fields )
  | File { name; type_; contents } -> (
      let boundary = boundary contents in
      let content_type =
        match Spindle_http.Media_type.parse type_ with
        | Ok type_ -> type_
        | Error _ -> octet_stream
      in
      match
        Spindle_http.Multipart.to_string ~boundary
          [
            ( { name = "file"; filename = Some name; content_type; headers = [] },
              contents );
          ]
      with
      | Ok body ->
          Ok
            ( [ ("content-type", "multipart/form-data; boundary=" ^ boundary) ],
              body )
      | Error why -> Error (`Unreadable ("The file could not be sent: " ^ why)))

let ( let* ) = Result.bind

(* A server's answer as it came, one that refuses apart. *)
let ask (web : Web.t) ~server ?token (call : _ Api.call) =
  let* headers, body = written call.body in
  let headers =
    headers
    @ Option.to_list
        (Option.map (fun key -> ("idempotency-key", key)) call.once)
    @ Option.to_list
        (Option.map (fun token -> ("authorization", "Bearer " ^ token)) token)
  in
  match
    web.send { method_ = call.method_; url = server ^ call.path; headers; body }
  with
  | Error why -> Error (`Unreachable why)
  | Ok { status; _ } when status = 401 && Option.is_some token ->
      Error `Signed_out
  | Ok ({ status; _ } as answer) when status >= 200 && status < 300 -> Ok answer
  | Ok { status; text; _ } -> Error (`Refused (refusal status text))

let read (call : _ Api.call) (answer : Web.answer) =
  Result.map_error (fun why -> `Unreadable why) (call.read answer.text)

let call web ~server ?token what =
  let* answer = ask web ~server ?token what in
  read what answer
