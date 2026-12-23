(* The client against a server that is a function, and signing in against a
   browser that is the test, over this computer's own network. *)

module Web = Client.Web
module Api = Mastodon.Api

let case name f = Alcotest.test_case name `Quick f
let text = Alcotest.(check string)
let texts = Alcotest.(check (list string))

let method_ : Api.method_ -> string = function
  | Get -> "GET"
  | Post -> "POST"
  | Put -> "PUT"
  | Delete -> "DELETE"

let answer ?links status text : (Web.answer, string) result =
  Ok { status; links; text }

let no_stream ~url:_ ~headers:_ _hear = "none"

(* What was asked, in order, and a client whose server answers as told. *)
let with_server ?(listen = no_stream) answers f =
  Eio_mock.Backend.run_full @@ fun env ->
  let asked = ref [] in
  let send (r : Web.request) =
    let line = method_ r.method_ ^ " " ^ r.url in
    asked := (line, r) :: !asked;
    answers line
  in
  f
    (Client.create ~web:{ Web.send; listen } ~mono_clock:env#mono_clock
       ~server:"https://e.example" ~token:"secret")
    (fun () -> List.rev !asked)

let said = function
  | Ok _ -> "ok"
  | Error (e : Client.error) -> Client.error_to_string e

let refusals =
  case "what a server says when it refuses" (fun () ->
      let of_ status body =
        with_server
          (fun _ -> answer status body)
          (fun client _ ->
            said
              (Client.call client
                 (Api.delete (Mastodon.Id.Status.of_string "1"))))
      in
      text "done" "ok" (of_ 200 "{}");
      text "its words" "The server refused: Too long"
        (of_ 422 {|{"error":"Too long"}|});
      text "a page of HTML" "The server refused: it answered 502."
        (of_ 502 "<html>");
      text "signed out"
        "The server no longer knows this sign-in. Sign in again."
        (of_ 401 {|{"error":"The access token was revoked"}|}))

let pages =
  case "a page and the one after, each with the token" (fun () ->
      with_server
        (function
          | "GET https://e.example/api/v1/timelines/home?limit=40" ->
              answer 200 "[]"
                ~links:
                  "<https://e.example/api/v1/timelines/home?max_id=1>; \
                   rel=\"next\""
          | _ -> answer 200 "[]")
        (fun client asked ->
          match Client.page client (Api.timeline Home) with
          | Ok { older = Some older; _ } ->
              (match Client.page client older with
              | Ok { older = None; _ } -> ()
              | Ok { older = Some _; _ } | Error _ ->
                  Alcotest.fail "the last page");
              texts "asked"
                [
                  "GET https://e.example/api/v1/timelines/home?limit=40";
                  "GET https://e.example/api/v1/timelines/home?max_id=1";
                ]
                (List.map fst (asked ()));
              List.iter
                (fun (_, (r : Web.request)) ->
                  Alcotest.(check (option string))
                    "token" (Some "Bearer secret")
                    (List.assoc_opt "authorization" r.headers))
                (asked ())
          | Ok { older = None; _ } | Error _ -> Alcotest.fail "the first page"))

let uploads =
  case "a file is waited for until it is ready" (fun () ->
      let looks = ref 0 in
      let media = {|{"id":"5","type":"image"}|} in
      with_server
        (function
          | "POST https://e.example/api/v2/media" -> answer 202 media
          | "GET https://e.example/api/v1/media/5" ->
              incr looks;
              answer (if !looks < 2 then 206 else 200) media
          | _ -> answer 200 "{}")
        (fun client asked ->
          match
            Client.upload client ~name:"a.png" ~type_:"image/png"
              ~description:"A cat" "bytes"
          with
          | Error e -> Alcotest.fail (Client.error_to_string e)
          | Ok id ->
              text "its id" "5" (id :> string);
              texts "asked"
                [
                  "POST https://e.example/api/v2/media";
                  "PUT https://e.example/api/v1/media/5";
                  "GET https://e.example/api/v1/media/5";
                  "GET https://e.example/api/v1/media/5";
                ]
                (List.map fst (asked ()))))

exception Enough

let streams =
  case "the stream is asked for again when it is lost" (fun () ->
      let times = ref 0 and heard = ref [] in
      let listen ~url ~headers:_ hear =
        incr times;
        if !times > 2 then raise Enough;
        text "where" "https://s.example/api/v1/streaming/user" url;
        hear ~name:"delete" "9";
        hear ~name:"update" "nonsense";
        hear ~name:"announcement" "{}";
        "lost"
      in
      with_server ~listen
        (fun _ -> answer 200 "")
        (fun client _ ->
          match
            Client.follow client ~streaming:(Some "wss://s.example")
              "/api/v1/streaming/user" (fun e ->
                heard :=
                  (match e with
                  | Connected -> "connected"
                  | Deleted id -> "deleted " ^ (id :> string)
                  | Arrived _ | Changed _ | Notified _ -> "other")
                  :: !heard)
          with
          | () -> Alcotest.fail "it ended"
          | exception Enough ->
              texts "heard"
                [
                  "connected";
                  "deleted 9";
                  "connected";
                  "deleted 9";
                  "connected";
                ]
                (List.rev !heard)))

(* A browser sent to [url], which comes back as [back] says; what it is
   shown. *)
let browse net ~port target =
  Eio.Switch.run @@ fun sw ->
  let flow =
    Eio.Net.connect ~sw net (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
  in
  Eio.Flow.copy_string ("GET " ^ target ^ " HTTP/1.1\r\nHost: x\r\n\r\n") flow;
  Eio.Buf_read.line (Eio.Buf_read.of_flow ~max_size:10_000 flow)

type how = Signing_in | Making of string  (** What the server says of it. *)

let signs_in ?(how = Signing_in) ~query expected =
  Eio_main.run @@ fun env ->
  let net = Eio.Stdenv.net env in
  Eio.Switch.run @@ fun sw ->
  let web =
    {
      Web.listen = no_stream;
      send =
        (fun { url; body; _ } ->
          match url with
          | "https://e.example/api/v1/apps" ->
              answer 200 {|{"client_id":"id","client_secret":"hidden"}|}
          | "https://e.example/oauth/token" ->
              Alcotest.(check (option string))
                "the code" (Some "the code")
                (List.assoc_opt "code" (Spindle_http.Urlencoded.parse body));
              answer 200 {|{"access_token":"token"}|}
          | "https://e.example/api/v2/instance" -> (
              match how with
              | Making registrations ->
                  answer 200
                    (Printf.sprintf {|{"registrations":{%s}}|} registrations)
              | Signing_in -> Alcotest.fail url)
          | url -> Alcotest.fail url);
    }
  in
  let open_url = function
    | "https://e.example/auth/sign_up" -> Ok ()
    | url ->
        let fields =
          match String.split_on_char '?' url with
          | [ "https://e.example/oauth/authorize"; query ] ->
              Spindle_http.Urlencoded.parse query
          | _ -> Alcotest.fail url
        in
        let field name =
          Option.value (List.assoc_opt name fields) ~default:""
        in
        text "asked for an account"
          (match how with Signing_in -> "" | Making _ -> "create")
          (field "prompt");
        let port =
          Scanf.sscanf (field "redirect_uri") "http://127.0.0.1:%d/signed-in"
            Fun.id
        in
        Eio.Fiber.fork ~sw (fun () ->
            (* As browsers do: a connection nothing is sent on, and an icon. *)
            Eio.Switch.run @@ fun idle ->
            let (_ : _ Eio.Net.stream_socket) =
              Eio.Net.connect ~sw:idle net
                (`Tcp (Eio.Net.Ipaddr.V4.loopback, port))
            in
            text "an icon" "HTTP/1.1 404 Not Found"
              (browse net ~port "/favicon.ico");
            text "another page's" "HTTP/1.1 404 Not Found"
              (browse net ~port "/signed-in?code=bad&state=guess");
            text "ours" "HTTP/1.1 200 OK"
              (browse net ~port
                 ("/signed-in?" ^ query ^ "&state=" ^ field "state")));
        Ok ()
  in
  let random n = String.make n 'r' in
  let server = "https://e.example" in
  match
    match how with
    | Signing_in ->
        Result.map
          (fun account -> Client.Sign_in.Signed_in account)
          (Client.Sign_in.run ~web ~net ~random ~open_url ~creates:false server)
    | Making _ -> Client.Sign_in.create ~web ~net ~random ~open_url server
  with
  | Ok (Signed_in { token; server; app = _ }) ->
      text "signed in" expected (server ^ " " ^ token)
  | Ok Elsewhere -> text "elsewhere" expected "elsewhere"
  | Error e -> text "not signed in" expected (Client.error_to_string e)

let () =
  Alcotest.run "client"
    [
      ("server", [ refusals; pages; uploads; streams ]);
      ( "signing in",
        [
          case "the browser comes back with a code" (fun () ->
              signs_in ~query:"code=the+code" "https://e.example token");
          case "the person says no" (fun () ->
              signs_in ~query:"error=access_denied"
                "The server refused: you did not let Nelly in.");
          case "an account is made, and signed in" (fun () ->
              signs_in ~how:(Making {|"enabled":true,"oauth":true|})
                ~query:"code=the+code" "https://e.example token");
          case "an account is made apart" (fun () ->
              signs_in ~how:(Making {|"enabled":true|}) ~query:"" "elsewhere");
          case "a server that takes nobody" (fun () ->
              signs_in ~how:(Making {|"enabled":false|}) ~query:""
                "The server refused: it takes no new accounts now.");
        ] );
    ]
