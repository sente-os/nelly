module Web = Web
module Sign_in = Sign_in
module Api = Mastodon.Api
module Entity = Mastodon.Entity
module Id = Mastodon.Id

let src = Logs.Src.create "nelly.client" ~doc:"Nelly's Mastodon client"

module Log = (val Logs.src_log src : Logs.LOG)

type error = Session.error

let error_to_string = Session.error_to_string

type t = {
  web : Web.t;
  sleep : Mtime.Span.t -> unit;
  server : string;
  token : string;
}

let ( let* ) = Result.bind

let create ~web ~mono_clock ~server ~token =
  { web; sleep = Eio.Time.Mono.sleep_span mono_clock; server; token }

let pause t span = t.sleep span
let ask t call = Session.ask t.web ~server:t.server ~token:t.token call
let call t what = Session.call t.web ~server:t.server ~token:t.token what

let page t (what : _ Api.page_call) =
  let* { links; text; status = _ } =
    ask t
      {
        method_ = Get;
        path = what.from;
        body = Empty;
        once = None;
        read = Result.ok;
      }
  in
  Result.map_error (fun why -> `Unreadable why) (Api.page what ~links text)

let server t =
  match call t Api.home_server with
  | Ok _ as found -> found
  | Error (`Refused _ | `Unreadable _) -> call t Api.home_server_before_4
  | Error (`Unreachable _ | `Signed_out) as e -> e

(* A video may take a server minutes. *)
let most_looks = 150

let upload t ~name ~type_ ~description contents =
  let sent = Api.upload ~name ~type_ contents in
  let* answer = ask t sent in
  let* { id; _ } = Session.read sent answer in
  let* () =
    if String.equal description "" then Ok ()
    else call t (Api.describe id description)
  in
  (* 202 says it is not ready yet, and so does 206 when asked again. *)
  let rec ready status looks =
    if status = 200 then Ok id
    else if looks = 0 then
      Error (`Refused "it takes too long to make the file ready.")
    else (
      t.sleep Mtime.Span.(2 * s);
      let* { status; _ } = ask t (Api.uploaded id) in
      ready status (looks - 1))
  in
  ready answer.status most_looks

type event =
  | Connected
  | Arrived of Entity.post
  | Changed of Entity.status
  | Deleted of Id.Status.t
  | Notified of Entity.notification

let event ~name data =
  let read what = function
    | Ok event -> Some event
    | Error why ->
        Log.warn (fun m ->
            m "an event of the stream, %s, was passed over: %s" what why);
        None
  in
  match name with
  | "update" -> read name (Result.map (fun p -> Arrived p) (Entity.post data))
  | "status.update" ->
      read name (Result.map (fun s -> Changed s) (Entity.status data))
  | "delete" -> Some (Deleted (Id.Status.of_string (String.trim data)))
  | "notification" ->
      read name (Result.map (fun n -> Notified n) (Entity.notification data))
  | _ -> None

(* Its events come over HTTP at the address its WebSockets are at. *)
let over_http address =
  let after prefix =
    let n = String.length prefix in
    String.sub address n (String.length address - n)
  in
  if String.starts_with ~prefix:"wss://" address then
    "https://" ^ after "wss://"
  else address

let longest_wait = 300

let follow t ~streaming path hear =
  let base = over_http (Option.value streaming ~default:t.server) in
  let rec go wait =
    hear Connected;
    let heard = ref false in
    let why =
      t.web.listen ~url:(base ^ path)
        ~headers:[ ("authorization", "Bearer " ^ t.token) ]
        (fun ~name data ->
          heard := true;
          Option.iter hear (event ~name data))
    in
    let wait = if !heard then 5 else wait in
    Log.info (fun m ->
        m "the stream was lost, and is asked for again in %d s: %s" wait why);
    t.sleep Mtime.Span.(wait * s);
    go (Int.min longest_wait (wait * 2))
  in
  go 5

let directory web = Session.call web ~server:Api.directory_server Api.directory
