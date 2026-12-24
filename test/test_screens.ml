(* Nelly with a server that is a table, used as a person would. *)

module Headless = Guitype.Headless
module Web = Client.Web
module Main_window = Nelly_screens.Main_window
module Source = Nelly_screens.Source

type world = {
  answers : (string, int * string) Hashtbl.t;
      (** By method and path; one not in it is 404. *)
  asked : (string * Web.request) list ref;  (** Newest first. *)
  events : (string * string) Eio.Stream.t;  (** What the stream tells. *)
  opened : string list ref;
  notified : string list ref;
  told : string list ref;  (** What Nelly's server was sent, newest first. *)
  folder : string;
  clock : Eio_mock.Clock.Mono.t;
}

let server = "https://e.example"

let account_json ?(id = "7") name =
  Printf.sprintf
    {|{"id":"%s","username":"%s","acct":"%s","display_name":"%s","avatar":"","note":"<p>About %s</p>"}|}
    id
    (String.lowercase_ascii name)
    (String.lowercase_ascii name)
    name name

let status ?(by = "Ada") ?(by_id = "7") ?(more = "") id words =
  Printf.sprintf
    {|{"id":"%s","created_at":"2026-12-19T12:00:00Z","account":%s,"content":"<p>%s</p>","visibility":"public","url":"https://e.example/%s"%s}|}
    id
    (account_json ~id:by_id by)
    words id more

let list items = "[" ^ String.concat "," items ^ "]"
let home = "GET /api/v1/timelines/home?limit=40"

let first_answers =
  [
    (home, (200, list [ status "2" "Second words"; status "1" "First words" ]));
    ("GET /api/v1/notifications?limit=40", (200, "[]"));
    ( "GET /api/v1/accounts/verify_credentials",
      (200, account_json ~id:"99" "Me") );
    ("GET /api/v2/instance", (200, {|{"title":"E"}|}));
  ]

let method_ : Mastodon.Api.method_ -> string = function
  | Get -> "GET"
  | Post -> "POST"
  | Put -> "PUT"
  | Delete -> "DELETE"

let rec remove path =
  if Sys.is_directory path then (
    Array.iter
      (fun name -> remove (Filename.concat path name))
      (Sys.readdir path);
    Sys.rmdir path)
  else Sys.remove path

let kept : Client.Sign_in.account =
  { server; token = "secret"; app = { client_id = "i"; client_secret = "s" } }

let settings folder = Filename.concat folder "settings"
let nelly folder = Filename.concat (settings folder) "Nelly"

(* Without an item in Deskbar unless a test is of it, so that the window does
   all there is. *)
let alone =
  { Kept.Preferences.notifications = true; deskbar = false; columns = [] }

let run ?(signed_in = true) ?(preferences = alone) ?(sign_in = fun _ -> Ok kept)
    ?(create = fun _ -> Ok Client.Sign_in.Elsewhere) f =
  Eio_main.run @@ fun _env ->
  let folder = Filename.temp_dir "nelly" "screens" in
  Fun.protect ~finally:(fun () -> remove folder) @@ fun () ->
  let world =
    {
      answers = Hashtbl.of_seq (List.to_seq first_answers);
      asked = ref [];
      events = Eio.Stream.create 8;
      opened = ref [];
      notified = ref [];
      told = ref [];
      folder;
      clock = Eio_mock.Clock.Mono.make ();
    }
  in
  List.iter
    (fun name -> Sys.mkdir (Filename.concat folder name) 0o755)
    [ "settings"; "cache" ];
  (if signed_in then
     let account = Kept.Account.make ~folder:(nelly folder) in
     match Kept.Account.keep account (Some kept) with
     | Ok () -> ()
     | Error why -> Alcotest.fail why);
  (match Kept.Preferences.write ~folder:(nelly folder) preferences with
  | Ok () -> ()
  | Error why -> Alcotest.fail why);
  let send (r : Web.request) =
    let n = String.length server in
    let path =
      if String.starts_with ~prefix:server r.url then
        String.sub r.url n (String.length r.url - n)
      else r.url
    in
    let line = method_ r.method_ ^ " " ^ path in
    world.asked := (line, r) :: !(world.asked);
    let status, text =
      Option.value (Hashtbl.find_opt world.answers line) ~default:(404, "")
    in
    Ok { Web.status; links = None; text }
  in
  let listen ~url:_ ~headers:_ hear =
    while true do
      let name, data = Eio.Stream.take world.events in
      hear ~name data
    done;
    ""
  in
  Headless.run
    (Main_window.make
       {
         web = { send; listen };
         sign_in =
           (fun ~opened server ->
             opened (server ^ "/oauth");
             sign_in server);
         create =
           (fun ~opened server ->
             opened (server ^ "/join");
             create server);
         tell_server = (fun name -> world.told := name :: !(world.told));
         download = (fun ~url:_ _ -> Ok Guitype_web.Not_found);
         open_url =
           (fun url ->
             world.opened := url :: !(world.opened);
             Ok ());
         notify =
           (fun ~title text ->
             world.notified := (title ^ ": " ^ text) :: !(world.notified));
         random = (fun n -> String.make n 'r');
       }
       ~now:(fun () ->
         match Ptime.of_rfc3339 "2026-12-19T12:10:00Z" with
         | Ok (t, _, _) -> t
         | Error _ -> Ptime.epoch)
       ~mono_clock:world.clock ~folder:(nelly folder)
       ~cache:(Filename.concat folder "cache"))
    (fun screen -> f world screen)

let contains text part =
  let long = String.length part in
  let rec at i =
    i + long <= String.length text
    && (String.equal (String.sub text i long) part || at (i + 1))
  in
  at 0

let shows screen text =
  let all = Headless.screen screen in
  if not (contains all text) then Alcotest.failf "%S is not in:\n%s" text all

let hides screen text =
  let all = Headless.screen screen in
  if contains all text then Alcotest.failf "%S is in:\n%s" text all

let texts = Alcotest.(check (list string))
let asked world = List.rev_map fst !(world.asked)

let was_asked world line =
  if not (List.mem line (asked world)) then
    Alcotest.failf "%s is not among:\n%s" line
      (String.concat "\n" (asked world))

(* Time passes until what waits for it goes on. *)
let pauses world screen =
  Eio_mock.Clock.Mono.advance world.clock;
  Headless.settle screen

let tells world screen name data =
  Eio.Stream.add world.events (name, data);
  Headless.settle screen

let answers world line status text =
  Hashtbl.replace world.answers line (status, text)

let test ?signed_in ?preferences ?sign_in ?create name f =
  Alcotest.test_case name `Quick (fun () ->
      run ?signed_in ?preferences ?sign_in ?create f)

let opens =
  test "the home timeline is shown" (fun _ screen ->
      shows screen "First words";
      shows screen "Second words";
      shows screen "10 min";
      shows screen "@me")

let waits =
  test "a new post waits until it is asked for" (fun world screen ->
      tells world screen "update" (status "3" "Third words");
      hides screen "Third words";
      Headless.press screen "Show 1 new post";
      shows screen "Third words";
      shows screen "First words";
      hides screen "new post\"")

let changes =
  test "a post edited or deleted elsewhere is so here" (fun world screen ->
      tells world screen "status.update" (status "1" "Better words");
      shows screen "Better words";
      hides screen "First words";
      tells world screen "delete" "1";
      hides screen "Better words";
      shows screen "Second words")

let marks =
  test "a favourite, and one the server refuses" (fun world screen ->
      answers world "POST /api/v1/statuses/2/favourite" 200 "{}";
      Headless.key screen Down;
      Headless.key screen (Char 'f');
      was_asked world "POST /api/v1/statuses/2/favourite";
      answers world "POST /api/v1/statuses/2/reblog" 422
        {|{"error":"Not allowed"}|};
      Headless.key screen (Char 'b');
      shows screen "The server refused: Not allowed")

let threads =
  test "a post opens its thread, and Back leaves it" (fun world screen ->
      answers world "GET /api/v1/statuses/2/context" 200
        (Printf.sprintf {|{"ancestors":[%s],"descendants":[%s]}|}
           (status "0" "What came before")
           (status "4" "An answer" ~by:"Bob" ~by_id:"8"));
      Headless.press screen "Second words";
      shows screen "What came before";
      shows screen "An answer";
      hides screen "First words";
      Headless.press screen "Back";
      shows screen "First words";
      hides screen "An answer")

let search_ada = "GET /api/v2/search?q=ada&resolve=true&limit=20"

let searches =
  test "a search finds people, hashtags and posts; Back and Forward"
    (fun world screen ->
      answers world search_ada 200
        (Printf.sprintf
           {|{"accounts":[%s],"hashtags":[{"name":"haiku"}],"statuses":[%s]}|}
           (account_json ~id:"8" "Bob")
           (status "5" "Found words"));
      Headless.edit screen ~label:"Search" "ada";
      hides screen "Found words";
      shows screen "Searching…";
      pauses world screen;
      hides screen "Searching…";
      shows screen "People";
      shows screen "@bob";
      shows screen "#haiku";
      shows screen "Found words";
      hides screen "First words";
      Headless.press screen "Back";
      shows screen "First words";
      hides screen "Found words";
      Headless.press screen "Forward";
      shows screen "Found words")

let search_ends =
  test "emptying the search goes back to where it began" (fun world screen ->
      answers world search_ada 200
        (Printf.sprintf {|{"statuses":[%s]}|} (status "5" "Found words"));
      Headless.edit screen ~label:"Search" "ada";
      pauses world screen;
      shows screen "Found words";
      Headless.edit screen ~label:"Search" "";
      shows screen "First words";
      hides screen "Found words")

let finds_nothing =
  test "a search that finds nothing says so" (fun world screen ->
      answers world search_ada 200 "{}";
      Headless.edit screen ~label:"Search" "ada";
      pauses world screen;
      shows screen "Nothing found";
      shows screen "No person, hashtag or post has \u{201C}ada\u{201D} in it.")

let warned =
  test "a warning hides a post until it is shown" (fun world screen ->
      answers world home 200
        (list [ status "5" "Hidden words" ~more:{|,"spoiler_text":"Spiders"|} ]);
      Headless.press screen "Refresh";
      shows screen "Spiders";
      hides screen "Hidden words";
      Headless.press screen "Show";
      shows screen "Hidden words";
      Headless.press screen "Hide";
      hides screen "Hidden words")

let profiles =
  test "a name opens a profile, which can be followed" (fun world screen ->
      answers world "GET /api/v1/accounts/7" 200 (account_json "Ada");
      answers world "GET /api/v1/accounts/relationships?id%5B%5D=7" 200
        {|[{"following":false}]|};
      answers world
        "GET /api/v1/accounts/7/statuses?exclude_replies=true&limit=40" 200
        (list [ status "1" "First words" ]);
      answers world "POST /api/v1/accounts/7/follow" 200 "{}";
      Headless.press screen "Ada";
      shows screen "About Ada";
      Headless.press screen "Follow";
      was_asked world "POST /api/v1/accounts/7/follow")

let pictures =
  test "another picture pressed shows in place of the one open"
    (fun world screen ->
      let picture id description =
        Printf.sprintf
          {|{"id":"%s","type":"image","url":"https://e/%s.jpg","description":"%s"}|}
          id id description
      in
      answers world home 200
        (list
           [
             status "5" "Two pictures"
               ~more:
                 (Printf.sprintf {|,"media_attachments":[%s,%s]|}
                    (picture "9" "A cat") (picture "10" "A dog"));
           ]);
      Headless.press screen "Refresh";
      hides screen "palette";
      Headless.press_at screen ~x:0.3 ~y:0.5;
      shows screen "1 of 2";
      shows screen "A cat";
      Headless.close screen "";
      Headless.press_at screen ~x:0.8 ~y:0.5;
      shows screen "2 of 2";
      shows screen "A dog";
      Headless.close screen "";
      hides screen "palette")

let silent =
  test "a profile with no posts says so" (fun world screen ->
      answers world "GET /api/v1/accounts/7" 200 (account_json "Ada");
      answers world "GET /api/v1/accounts/relationships?id%5B%5D=7" 200
        {|[{"following":true}]|};
      answers world
        "GET /api/v1/accounts/7/statuses?exclude_replies=true&limit=40" 200 "[]";
      Headless.press screen "Ada";
      shows screen "Unfollow";
      shows screen "No posts")

let notifies =
  test "a reply is told of, and counted until it is seen" (fun world screen ->
      tells world screen "notification"
        (Printf.sprintf
           {|{"id":"n1","type":"mention","created_at":"2026-12-19T12:09:00Z","account":%s,"status":%s}|}
           (account_json "Ada") (status "6" "Hello there"));
      texts "told" [ "Ada mentioned you: Hello there" ] !(world.notified);
      shows screen "Notifications (1)";
      Headless.select screen "Notifications (1)";
      shows screen "mentioned you";
      shows screen "Hello there";
      hides screen "Notifications (1)")

let fields world =
  match
    List.find_opt
      (fun (line, _) -> String.equal line "POST /api/v1/statuses")
      !(world.asked)
  with
  | Some (_, r) -> Spindle_http.Urlencoded.parse r.body
  | None -> Alcotest.fail "nothing was posted"

let posts =
  test "a post is written and sent" (fun world screen ->
      answers world "POST /api/v1/statuses" 200
        (status "9" "My own words" ~by:"Me" ~by_id:"99");
      Headless.press screen "New post";
      shows screen {|window "New post"|};
      shows screen {|button "Post" disabled|};
      Headless.write screen "My own words";
      shows screen "488";
      Headless.press screen "Post";
      Alcotest.(check (list (pair string string)))
        "sent"
        [ ("status", "My own words"); ("visibility", "public") ]
        (fields world);
      hides screen {|window "New post"|};
      shows screen "My own words")

let replies =
  test "a reply keeps to whom the post was for" (fun world screen ->
      answers world home 200
        (list
           [
             status "5" "Just for you"
               ~more:
                 {|,"mentions":[{"id":"99","acct":"me","url":"u"},{"id":"8","acct":"bob@b.example","url":"v"}]|};
           ]);
      answers world "POST /api/v1/statuses" 200 (status "9" "Yes");
      Headless.press screen "Refresh";
      Headless.key screen Down;
      Headless.key screen (Char 'r');
      shows screen {|window "Reply to Ada"|};
      shows screen "@ada @bob@b.example ";
      Headless.write screen "@ada yes";
      Headless.press screen "Post";
      Alcotest.(check (option string))
        "answers" (Some "5")
        (List.assoc_opt "in_reply_to_id" (fields world)))

let writing_in_front =
  test "a post being written comes to the front" (fun _ screen ->
      Headless.press screen "New post";
      Headless.write screen "Half a thought";
      Headless.press screen "New post";
      shows screen {|window "New post" in front|};
      shows screen "Half a thought")

let discards =
  test "a post not sent is not lost by accident" (fun _ screen ->
      Headless.press screen "New post";
      Headless.write screen "Half a thought";
      Headless.close screen "New post";
      Headless.press screen "Cancel";
      shows screen "Half a thought";
      Headless.close screen "New post";
      Headless.press screen "Discard";
      hides screen "Half a thought")

let refused =
  test "a post refused stays to be mended" (fun world screen ->
      answers world "POST /api/v1/statuses" 422 {|{"error":"Too long"}|};
      Headless.press screen "New post";
      Headless.write screen "Words";
      Headless.press screen "Post";
      shows screen "The server refused: Too long";
      Headless.press screen "OK";
      shows screen {|window "New post"|};
      shows screen "Words")

let fails =
  test "a timeline that fails says why, and is asked for again"
    (fun world screen ->
      answers world home 503 "";
      Headless.press screen "Refresh";
      shows screen "The server refused: it answered 503.";
      shows screen "First words";
      answers world home 200 (list [ status "8" "Back again" ]);
      Headless.press screen "Try again";
      shows screen "Back again";
      hides screen "503")

let directory = "GET https://api.joinmastodon.org/servers"

let servers =
  {|[{"domain":"small.example","description":"Cats","category":"hobby","languages":["en"],"last_week_users":3,"approval_required":true},
     {"domain":"big.example","description":"All","languages":["de"],"last_week_users":91234}]|}

(* Types a server's whole name in the search, and opens its card. *)
let find screen text =
  Headless.edit screen ~label:"Search" text;
  Headless.press screen text

let signs_in =
  test "signing in, once refused" ~signed_in:false
    ~sign_in:
      (let tries = ref 0 in
       fun address ->
         incr tries;
         Alcotest.(check string) "server" server address;
         if !tries = 1 then Error (`Refused "no") else Ok kept)
    (fun world screen ->
      answers world directory 200 servers;
      shows screen "Welcome to Nelly";
      Headless.press screen "Sign in";
      Headless.edit screen ~label:"Search" "@ada@e.example";
      shows screen "Not in the list";
      Headless.press screen "e.example";
      Headless.press screen "Sign in";
      shows screen "The server refused: no";
      Headless.press screen "Sign in";
      shows screen "First words";
      let file = Filename.concat (nelly world.folder) "Account" in
      Alcotest.(check int)
        "the person's alone" 0o600
        ((Unix.stat file).st_perm land 0o777))

let signs_out =
  test "signing out forgets the account" (fun world screen ->
      answers world "POST /oauth/revoke" 200 "{}";
      Headless.press screen "Sign out…";
      Headless.press screen "Sign out";
      shows screen "Welcome to Nelly";
      was_asked world "POST /oauth/revoke";
      Alcotest.(check bool)
        "its file" false
        (Sys.file_exists (Filename.concat (nelly world.folder) "Account")))

let waits_for_browser =
  test "the browser is waited for, and given up" ~signed_in:false
    ~sign_in:(fun _ -> Eio.Fiber.await_cancel ())
    (fun world screen ->
      Headless.press screen "Sign in";
      find screen "e.example";
      Headless.press screen "Sign in";
      shows screen "e.example has opened in your browser";
      Headless.press screen "Open again";
      texts "opened" [ "https://e.example/oauth" ] !(world.opened);
      Headless.press screen "Cancel";
      shows screen "This server is not in the list.")

let joins =
  test "an account is made on a server of the directory" ~signed_in:false
    ~create:(fun address ->
      Alcotest.(check string) "server" "https://big.example" address;
      Ok (Signed_in kept))
    (fun world screen ->
      texts "nobody is asked before" [] (asked world);
      answers world directory 200 servers;
      Headless.press screen "Create an account";
      shows screen "All (2)";
      shows screen "Open to anyone (1)";
      shows screen "Hobbies (1)";
      shows screen "91,234 people \u{00B7} German";
      hides screen "small.example";
      Headless.press screen "big.example";
      shows screen "Open to anyone, at once";
      Headless.press screen "Create an account";
      shows screen "First words")

let joins_elsewhere =
  test "one made on the server's own page is signed in to after"
    ~signed_in:false (fun world screen ->
      answers world directory 200 servers;
      Headless.press screen "Create an account";
      Headless.edit screen ~label:"Search" "cats";
      hides screen "big.example";
      shows screen "English \u{00B7} approval";
      Headless.press screen "small.example";
      shows screen "Its team looks at each new account";
      Headless.press screen "Create an account";
      shows screen "Once your account there is ready";
      shows screen "small.example")

let joins_then_signs_in =
  test "one made in the browser is signed in to when the person says"
    ~signed_in:false
    ~create:(fun _ -> Eio.Fiber.await_cancel ())
    ~sign_in:(fun address ->
      Alcotest.(check string) "server" "https://e.example" address;
      Ok kept)
    (fun _ screen ->
      Headless.press screen "Create an account";
      find screen "e.example";
      Headless.press screen "Create an account";
      shows screen "Make your account there";
      Headless.press screen "I have an account now";
      shows screen "First words")

let joins_unlisted =
  test "with no directory, a server can be typed" ~signed_in:false
    ~create:(fun address ->
      Alcotest.(check string) "server" "https://own.example" address;
      Ok (Signed_in kept))
    (fun _ screen ->
      Headless.press screen "Create an account";
      shows screen "The list of servers could not be loaded";
      find screen "own.example";
      Headless.press screen "Create an account";
      shows screen "First words")

let shelves =
  test "servers are sorted, and found by a language" ~signed_in:false
    (fun world screen ->
      answers world directory 200 servers;
      Headless.press screen "Sign in";
      shows screen "big.example";
      Headless.select screen "Hobbies (1)";
      hides screen "big.example";
      Headless.edit screen ~label:"Search" "german";
      shows screen "big.example";
      hides screen "small.example";
      Headless.edit screen ~label:"Search" "nobody";
      shows screen "No server found")

let live_feeds_off =
  test "a live feed the server has turned off is not offered" ~signed_in:false
    (fun world screen ->
      answers world "GET /api/v2/instance" 200
        {|{"title":"E","configuration":{"timelines_access":{"live_feeds":{"local":"public","remote":"disabled"}}}}|};
      Headless.press screen "Sign in";
      find screen "e.example";
      Headless.press screen "Sign in";
      shows screen "First words";
      shows screen "This server";
      hides screen "All servers")

let local = "GET /api/v1/timelines/public?local=true&limit=40"

let kept_columns world =
  (Kept.Preferences.read ~folder:(nelly world.folder)).columns

let columns =
  test "a column is added, kept and closed" (fun world screen ->
      answers world local 200 (list [ status "20" "Local words" ]);
      Headless.menu_on screen "This server";
      Headless.press screen "Open in new column";
      shows screen "First words";
      shows screen "Local words";
      texts "kept" [ "local" ] (kept_columns world);
      Headless.press screen "Close column";
      hides screen "Local words";
      texts "kept" [] (kept_columns world))

let columns_return =
  test "columns are there again, but for one not known"
    ~preferences:{ alone with columns = [ "nonsense"; "tag cats" ] }
    (fun world screen ->
      was_asked world "GET /api/v1/timelines/tag/cats?limit=40";
      shows screen "#cats")

let most =
  test "no more columns than can be read"
    ~preferences:{ alone with columns = [ "local"; "local"; "local"; "local" ] }
    (fun _ screen ->
      shows screen {|item "Close column"|};
      shows screen {|item "Open page in new column" disabled|})

let lists =
  test "a list is in the sidebar" (fun world screen ->
      answers world "GET /api/v1/lists" 200 {|[{"id":"5","title":"Friends"}]|};
      answers world "GET /api/v1/timelines/list/5?limit=40" 200
        (list [ status "22" "Words of a friend" ]);
      answers world "POST /oauth/revoke" 200 "{}";
      Headless.press screen "Sign out…";
      Headless.press screen "Sign out";
      Headless.press screen "Sign in";
      find screen "e.example";
      Headless.press screen "Sign in";
      Headless.select screen "Friends";
      shows screen "Words of a friend")

let with_item =
  test "with an item in Deskbar, the server tells"
    ~preferences:{ alone with deskbar = true } (fun world screen ->
      texts "started" [ "changed" ] !(world.told);
      tells world screen "notification"
        (Printf.sprintf
           {|{"id":"n1","type":"follow","created_at":"2026-12-19T12:09:00Z","account":%s}|}
           (account_json "Ada"));
      texts "not told twice" [] !(world.notified);
      Headless.select screen "Notifications (1)";
      was_asked world "POST /api/v1/markers";
      Alcotest.(check bool) "seen" true (List.mem "seen" !(world.told));
      world.told := [];
      Headless.press screen "Show in Deskbar";
      texts "to go" [ "changed" ] !(world.told);
      Alcotest.(check bool)
        "kept" false
        (Kept.Preferences.read ~folder:(nelly world.folder)).deskbar)

let sources =
  Alcotest.test_case "what a column shows is kept" `Quick (fun () ->
      List.iter
        (fun (source : Source.t) ->
          let text = Source.to_string source in
          match Source.of_string text with
          | Some again when Source.equal source again -> ()
          | Some _ | None -> Alcotest.fail text)
        [
          Home;
          Notifications;
          Local;
          Federated;
          Mine;
          Favourites;
          Bookmarks;
          List { id = Mastodon.Id.List.of_string "5"; title = "Old  friends" };
          Tag "cats";
          Person { id = Mastodon.Id.Account.of_string "7"; name = "Ada L" };
        ])

let () =
  Alcotest.run "screens"
    [
      ( "reading",
        [
          opens;
          waits;
          changes;
          threads;
          warned;
          profiles;
          pictures;
          silent;
          notifies;
          fails;
        ] );
      ("doing", [ marks; posts; replies; writing_in_front; discards; refused ]);
      ( "signing in",
        [
          signs_in;
          signs_out;
          waits_for_browser;
          joins;
          joins_elsewhere;
          joins_then_signs_in;
          joins_unlisted;
          shelves;
          live_feeds_off;
          searches;
          search_ends;
          finds_nothing;
        ] );
      ("columns", [ columns; columns_return; most; lists; sources ]);
      ("deskbar", [ with_item ]);
    ]
