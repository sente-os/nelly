module Api = Mastodon.Api

type account = { server : string; token : string; app : Api.app }

let ( let* ) = Result.bind
let longest_line = 8192

let page text =
  Printf.sprintf
    "<!DOCTYPE html><html><head><meta \
     charset=\"utf-8\"><title>Nelly</title></head><body style=\"font: 16px \
     sans-serif; margin: 3em\"><p>%s</p></body></html>"
    text

let answer flow status text =
  let body = page text in
  Eio.Flow.copy_string
    (Printf.sprintf
       "HTTP/1.1 %s\r\n\
        Content-Type: text/html; charset=utf-8\r\n\
        Content-Length: %d\r\n\
        Referrer-Policy: no-referrer\r\n\
        Connection: close\r\n\
        \r\n\
        %s"
       status (String.length body) body)
    flow

(* What the browser came back with: a code, or that the person said no. One
   whose state is not ours was sent by another page, and is passed over. *)
let brought ~state line =
  match String.split_on_char ' ' line with
  | [ "GET"; target; _version ] -> (
      match String.split_on_char '?' target with
      | [ "/signed-in"; query ] -> (
          let fields = Spindle_http.Urlencoded.parse query in
          let field name = List.assoc_opt name fields in
          match (field "state", field "code") with
          | Some s, _ when not (String.equal s state) -> None
          | Some _, Some code -> Some (Ok code)
          | Some _, None -> Some (Error (`Refused "you did not let Nelly in."))
          | None, _ -> None)
      | _ -> None)
  | _ -> None

let heard ~state flow =
  match
    Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:longest_line flow)
  with
  | exception (End_of_file | Eio.Io _ | Eio.Buf_read.Buffer_limit_exceeded) ->
      None
  | line -> (
      let brought = brought ~state line in
      let status, text =
        match brought with
        | Some (Ok _) ->
            ("200 OK", "Nelly is signed in. You can close this page.")
        | Some (Error _) ->
            ("200 OK", "Nelly was not let in. You can close this page.")
        | None -> ("404 Not Found", "There is nothing here.")
      in
      match answer flow status text with
      | () -> brought
      | exception Eio.Io _ -> brought)

(* Each connection is heard beside the others: a browser opens some that it
   sends nothing on, and they would keep the one that matters waiting. *)
let await ~state socket =
  let answered, resolve = Eio.Promise.create () in
  Eio.Fiber.first (fun () -> Eio.Promise.await answered) @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let rec go () =
    Eio.Net.accept_fork ~sw socket ~on_error:(Eio.Switch.fail sw) (fun flow _ ->
        Option.iter
          (fun brought ->
            ignore (Eio.Promise.try_resolve resolve brought : bool))
          (heard ~state flow));
    go ()
  in
  go ()

let hex bytes =
  String.concat ""
    (List.map
       (fun c -> Printf.sprintf "%02x" (Char.code c))
       (List.of_seq (String.to_seq bytes)))

let run ~web ~net ~random ~open_url ~creates server =
  Eio.Switch.run @@ fun sw ->
  match
    Eio.Net.listen ~sw ~backlog:4 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))
  with
  | exception Eio.Io (_, _) ->
      Error (`Unreadable "This computer let no port be opened to sign in by.")
  | socket -> (
      match Eio.Net.listening_addr socket with
      | `Unix _ -> assert false (* A TCP address was asked for above. *)
      | `Tcp (_, port) ->
          let redirect = Printf.sprintf "http://127.0.0.1:%d/signed-in" port in
          let state = hex (random 16) in
          let* app =
            Session.call web ~server
              (Api.register ~name:"Nelly" ~website:"https://getsente.io"
                 ~redirect)
          in
          let* () =
            Result.map_error
              (fun why -> `Unreadable why)
              (open_url (Api.authorize ~server ~redirect ~state ~creates app))
          in
          let* code = await ~state socket in
          let* token =
            Session.call web ~server (Api.token ~redirect ~code app)
          in
          Ok { server; token; app })

type made = Signed_in of account | Elsewhere

let create ~web ~net ~random ~open_url server =
  let* joining =
    match Session.call web ~server Api.joining with
    | Ok _ as said -> said
    (* An older server, or one like Mastodon, does not say. *)
    | Error (`Refused _ | `Unreadable _) ->
        Ok (Mastodon.Entity.On_its_page { reviewed = false; page = None })
    | Error (`Unreachable _ | `Signed_out) as e -> e
  in
  match joining with
  | Closed -> Error (`Refused "it takes no new accounts now.")
  | In_the_browser { reviewed = _ } ->
      let* account = run ~web ~net ~random ~open_url ~creates:true server in
      Ok (Signed_in account)
  | On_its_page { page; reviewed = _ } ->
      let* () =
        Result.map_error
          (fun why -> `Unreadable why)
          (open_url
             (match page with
             | Some page when Mastodon.Rich.is_web page -> page
             | Some _ | None -> Api.sign_up_page server))
      in
      Ok Elsewhere

let out ~web { server; token; app } =
  Session.call web ~server (Api.revoke ~token app)
