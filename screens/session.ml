(* The person signed in, and all that their windows share. *)

module R = Guitype.Reactive
module App = Guitype.App
module Dialog = Guitype.Dialog
module Api = Mastodon.Api
module Entity = Mastodon.Entity

type t = {
  account : Client.Sign_in.account;
  client : Client.t;
  me : Entity.account option R.accessor;  (** Once the server has said. *)
  server : Entity.server option R.accessor;
  posts : Posts.t;
  pictures : Pictures.t;
  now : Ptime.t R.accessor;  (** To the minute. *)
}

let fail why = Dialog.tell ~kind:Stop why

(* From a handler: on with it, and the person told if it fails. *)
let ask t call ~on_ok =
  App.fork (fun () ->
      match Client.call t.client call with
      | Ok answer -> on_ok answer
      | Error e -> fail (Client.error_to_string e))

let is_mine t (account : Entity.account) =
  match R.get t.me with
  | Some me -> Mastodon.Id.Account.equal me.id account.id
  | None -> false

(* Shown at once, and put back if the server will not have it. *)
let toggle t (status : Entity.status) mark =
  let changed = Posts.toggled status mark in
  Posts.changed t.posts changed;
  App.fork (fun () ->
      match
        Client.call t.client
          (Api.mark status.id mark (Posts.is_marked changed mark))
      with
      | Ok () -> ()
      | Error e ->
          Posts.changed t.posts status;
          fail (Client.error_to_string e))
