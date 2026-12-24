(* Nelly's server: a program without a window, as Haiku's servers are, which
   tells of what happens while Nelly is closed, by notifications and the count
   on Nelly's item in Deskbar. Nelly starts it, and so does login. *)

module App = Guitype.App
module Files = Guitype.Files
module Haiku = Guitype_haiku
module Notification = Guitype.Notification
module Program = Guitype.Program
module Reactive = Guitype.Reactive

(* As package/build.sh installs them. *)
let nelly = "/boot/system/apps/Nelly"
let item = "/boot/system/data/Nelly/Deskbar item"

(* The view's name, by which Deskbar finds it, in package/NellyDeskbar.cpp. *)
let item_name = "Nelly"

(* On Nelly's own folder, where the item in Deskbar watches it. *)
let count_attribute = "nelly:unread"

let warn what = function
  | Ok () -> ()
  | Error why -> Logs.warn (fun m -> m "%s: %s" what why)

let settings () =
  match Files.folder Settings with
  | Ok path -> path
  | Error e ->
      prerr_endline (Files.error_to_string e);
      exit 1

(* The system leaves a program running when its package goes. A live query no
   longer finds this one then; one run from where it was built is never found,
   and stays. *)
let once_uninstalled f =
  let programs =
    Haiku.Query.live
      ~volumes:[ "/boot/system"; "/boot/home/config" ]
      (Const (Some (Printf.sprintf "BEOS:APP_SIG==%S" Watch.signature)))
  in
  let found = ref false in
  Reactive.create_effect (fun () ->
      match Reactive.get programs with
      | _ :: _ -> found := true
      | [] -> if !found then f ())

let () =
  Guitype.Log.setup ();
  let folder = Filename.concat (settings ()) "Nelly" in
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let mono_clock = Eio.Stdenv.mono_clock env in
  let web =
    Client.Web.make
      (Guitype_web.create ~sw ~net:(Eio.Stdenv.net env) ~mono_clock
         ~about:About.nelly)
  in
  let haiku what answer =
    warn what (Result.map_error Haiku.error_to_string answer)
  in
  App.main ~id:Watch.signature ~about:About.nelly (fun () ->
      once_uninstalled App.quit;
      Watch.make
        {
          web;
          notify =
            (fun ~title text ->
              warn "a notification was not shown"
                (Result.map_error Notification.error_to_string
                   (Notification.show ~title ~opens:nelly text)));
          add_item =
            (fun () ->
              haiku "Deskbar has no item"
                (Haiku.Deskbar.add ~name:item_name item));
          remove_item =
            (fun () ->
              haiku "the item is still in Deskbar"
                (Haiku.Deskbar.remove item_name));
          show_count =
            (fun n ->
              haiku "the count is not in Deskbar"
                (Haiku.Attribute.write ~name:count_attribute folder
                   (Int32 (Int32.of_int n))));
          on_message =
            (fun hear ->
              Program.on_message (fun (_ : Program.sender) ~name _ -> hear name));
          on_quit = App.on_quit;
          quit = App.quit;
        }
        ~mono_clock ~folder ())
