(* Nelly's server, with a Deskbar and a Mastodon that only write down. *)

module Headless = Guitype.Headless
module Web = Client.Web

type world = {
  counted : unit Eio.Promise.t option ref;
      (** What the count of the unread waits for, if anything. *)
  happened : string list ref;  (** Newest first. *)
  events : (string * string) Eio.Stream.t;
  hear : (string -> unit) ref;
  folder : string;
}

let kept : Client.Sign_in.account =
  {
    server = "https://e.example";
    token = "secret";
    app = { client_id = "i"; client_secret = "s" };
  }

let fine = function Ok () -> () | Error why -> Alcotest.fail why

let keep_account folder account =
  fine (Kept.Account.keep (Kept.Account.make ~folder) account)

let run ?(account = Some kept) f =
  Eio_main.run @@ fun _env ->
  let folder = Filename.temp_dir "nelly" "server" in
  Fun.protect ~finally:(fun () ->
      Array.iter
        (fun name -> Sys.remove (Filename.concat folder name))
        (Sys.readdir folder);
      Sys.rmdir folder)
  @@ fun () ->
  keep_account folder account;
  let world =
    {
      counted = ref None;
      happened = ref [];
      events = Eio.Stream.create 8;
      hear = ref ignore;
      folder;
    }
  in
  let happens what = world.happened := what :: !(world.happened) in
  let send (r : Web.request) =
    let status, text =
      match r.url with
      | "https://e.example/api/v2/instance" -> (200, {|{"title":"E"}|})
      | "https://e.example/api/v1/notifications/unread_count" ->
          Option.iter Eio.Promise.await !(world.counted);
          (200, {|{"count":2}|})
      | _ -> (404, "")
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
    (Watch.make
       {
         web = { send; listen };
         notify = (fun ~title text -> happens (title ^ ": " ^ text));
         add_item = (fun () -> happens "added");
         remove_item = (fun () -> happens "removed");
         show_count = (fun n -> happens (string_of_int n));
         on_message = (fun hear -> world.hear := hear);
         on_quit = ignore;
         quit = (fun () -> happens "quit");
       }
       ~mono_clock:(Eio_mock.Clock.Mono.make ())
       ~folder)
    (fun screen -> f world screen)

let happened world expected =
  Alcotest.(check (list string))
    "happened" expected
    (List.rev !(world.happened));
  world.happened := []

let follow =
  {|{"id":"n1","type":"follow","created_at":"2026-12-19T12:09:00Z","account":{"id":"7","username":"ada","acct":"ada","display_name":"Ada","avatar":""}}|}

let case ?account name f =
  Alcotest.test_case name `Quick (fun () -> run ?account f)

let tells =
  case "what happens is told of, and counted until it is seen"
    (fun world screen ->
      happened world [ "0"; "added"; "2" ];
      Eio.Stream.add world.events ("notification", follow);
      Headless.settle screen;
      happened world [ "3"; "Ada followed you: @ada" ];
      !(world.hear) Watch.seen;
      Headless.settle screen;
      happened world [ "0" ])

let late =
  case "a count asked for before they were read is not taken"
    (fun world screen ->
      let counted, count = Eio.Promise.create () in
      world.counted := Some counted;
      keep_account world.folder (Some { kept with token = "another" });
      !(world.hear) Watch.changed;
      Headless.settle screen;
      !(world.hear) Watch.seen;
      Headless.settle screen;
      world.happened := [];
      Eio.Promise.resolve count ();
      Headless.settle screen;
      happened world [])

let quiet =
  case "with notifications off, it only counts" (fun world screen ->
      world.happened := [];
      fine
        (Kept.Preferences.write ~folder:world.folder
           { notifications = false; deskbar = true; columns = [] });
      Eio.Stream.add world.events ("notification", follow);
      Headless.settle screen;
      happened world [ "3" ])

let nobody =
  case "with nobody signed in, it goes" ~account:None (fun world _ ->
      Alcotest.(check bool) "quit" true (List.mem "quit" !(world.happened));
      Alcotest.(check bool) "no item" false (List.mem "added" !(world.happened)))

let unwanted =
  case "it goes when it is not wanted, or the person signs out"
    (fun world screen ->
      world.happened := [];
      !(world.hear) Watch.changed;
      Headless.settle screen;
      happened world [];
      fine
        (Kept.Preferences.write ~folder:world.folder
           { notifications = true; deskbar = false; columns = [] });
      !(world.hear) Watch.changed;
      Headless.settle screen;
      happened world [ "removed"; "quit" ];
      fine
        (Kept.Preferences.write ~folder:world.folder
           { notifications = true; deskbar = true; columns = [] });
      keep_account world.folder None;
      !(world.hear) Watch.changed;
      Headless.settle screen;
      happened world [ "removed"; "quit" ])

let () =
  Alcotest.run "server" [ ("server", [ tells; late; quiet; nobody; unwanted ]) ]
