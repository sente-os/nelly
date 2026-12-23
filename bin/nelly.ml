(* The program: Mastodon, on this computer. *)

open Guitype

let about = About.nelly
let signature = "application/x-vnd.sente-nelly"

let system_folder which =
  match Files.folder which with
  | Ok path -> path
  | Error e ->
      prerr_endline (Files.error_to_string e);
      exit 1

let open_url ~opened url =
  opened url;
  Result.map_error Program.error_to_string (Program.open_url url)

(* A notification that cannot be shown is no reason to stop anybody. *)
let notify ~title text =
  match Notification.show ~title text with
  | Ok () -> ()
  | Error e ->
      Logs.warn (fun m ->
          m "a notification was not shown: %s" (Notification.error_to_string e))

(* Without its server Nelly is as it is with no item in Deskbar. *)
let tell_server name =
  App.fork (fun () ->
      match Program.send Watch.signature ~name [] with
      | Ok () -> ()
      | Error e ->
          Logs.warn (fun m ->
              m "Nelly's server was not told: %s" (Program.delivery_to_string e)))

(* The person is in their browser when they are signed in: back to Nelly. *)
let come_forward answer =
  if not (Program.activate signature) then
    Logs.warn (fun m -> m "Nelly could not be brought to the front");
  answer

let () =
  Log.setup ();
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and mono_clock = Eio.Stdenv.mono_clock env in
  let guitype_web = Guitype_web.create ~sw ~net ~mono_clock ~about in
  let web = Client.Web.make guitype_web in
  let random n =
    let bytes = Cstruct.create n in
    Eio.Flow.read_exact (Eio.Stdenv.secure_random env) bytes;
    Cstruct.to_string bytes
  in
  App.main ~id:signature ~about (fun () ->
      Nelly_screens.Main_window.make
        {
          web;
          sign_in =
            (fun ~opened server ->
              Client.Sign_in.run ~web ~net ~random ~open_url:(open_url ~opened)
                ~creates:false server
              |> Result.map come_forward);
          create =
            (fun ~opened server ->
              Client.Sign_in.create ~web ~net ~random
                ~open_url:(open_url ~opened) server
              |> Result.map (function
                | Client.Sign_in.Signed_in _ as made -> come_forward made
                | Elsewhere as made -> made));
          download =
            (fun ~url path -> Guitype_web.download guitype_web ~url path);
          open_url = open_url ~opened:ignore;
          notify;
          tell_server;
          random;
        }
        ~now:Ptime_clock.now ~mono_clock
        ~folder:(Filename.concat (system_folder Settings) "Nelly")
        ~cache:(system_folder Cache) ())
