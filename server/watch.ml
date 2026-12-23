module R = Guitype.Reactive
module App = Guitype.App
module Api = Mastodon.Api
module Entity = Mastodon.Entity

type computer = {
  web : Client.Web.t;
  notify : title:string -> string -> unit;
  add_item : unit -> unit;
  remove_item : unit -> unit;
  show_count : int -> unit;
  on_message : (string -> unit) -> unit;
  on_quit : (unit -> unit) -> unit;
  quit : unit -> unit;
}

let signature = "application/x-vnd.sente-nelly-server"
let changed = "changed"
let seen = "seen"
let src = Logs.Src.create "nelly.server" ~doc:"What Nelly does in Deskbar"

module Log = (val Logs.src_log src : Logs.LOG)

let same (a : Client.Sign_in.account) (b : Client.Sign_in.account) =
  String.equal a.server b.server && String.equal a.token b.token

let make computer ~mono_clock ~folder () =
  let kept = Kept.Account.make ~folder in
  let account, set_account = R.create_signal ~equals:(Option.equal same) None in
  let count, set_count = R.create_signal ~equals:Int.equal 0 in
  (* How often they were read: a count asked for before is out of date. *)
  let reads = ref 0 in
  let leave () =
    computer.remove_item ();
    computer.quit ()
  in
  let look () =
    let { Kept.Preferences.deskbar; _ } = Kept.Preferences.read ~folder in
    match Kept.Account.read kept with
    | Some account when deskbar -> R.set set_account (Some account)
    | Some _ | None -> leave ()
  in
  let watch (account : Client.Sign_in.account) =
    let client =
      Client.create ~web:computer.web ~mono_clock ~server:account.server
        ~token:account.token
    in
    (* The server's own count, so that what was read elsewhere is read here;
       one that keeps none leaves ours. *)
    let recount () =
      let before = !reads in
      match Client.call client Api.unread with
      | Ok n -> if Int.equal before !reads then R.set set_count n
      | Error e ->
          Log.info (fun m ->
              m "how much is unread was not told: %s" (Client.error_to_string e))
    in
    let hear : Client.event -> unit = function
      | Connected -> App.fork recount
      | Notified n ->
          R.update set_count succ;
          if (Kept.Preferences.read ~folder).notifications then
            let title, text = Entity.told n in
            computer.notify ~title text
      | Arrived _ | Changed _ | Deleted _ -> ()
    in
    App.fork (fun () ->
        let streaming =
          match Client.server client with
          | Ok { streaming; _ } -> streaming
          | Error e ->
              Log.info (fun m ->
                  m "where its events come from was not told: %s"
                    (Client.error_to_string e));
              None
        in
        Option.iter
          (fun path -> Client.follow client ~streaming path hear)
          (Api.stream Home))
  in
  R.create_effect (fun () -> computer.show_count (R.get count));
  R.create_effect (fun () ->
      Option.iter
        (fun account ->
          R.untrack (fun () ->
              R.set set_count 0;
              computer.add_item ();
              watch account))
        (R.get account));
  computer.on_message (fun name ->
      if String.equal name changed then look ()
      else if String.equal name seen then (
        incr reads;
        R.set set_count 0)
      else Log.warn (fun m -> m "a message was not known"));
  computer.on_quit leave;
  look ()
