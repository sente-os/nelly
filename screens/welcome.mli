(** What the window shows while nobody is signed in: making an account, or
    signing in to one. *)

type 'a browser = opened:(string -> unit) -> string -> ('a, Client.error) result
(** Sends the person to a page of the server at the address, in their browser,
    and waits for its answer, however long. [opened] is told the page's own
    address. *)

val make :
  sign_in:Client.Sign_in.account browser ->
  create:Client.Sign_in.made browser ->
  directory:(unit -> (Mastodon.Entity.listing list, Client.error) result) ->
  pictures:Pictures.t ->
  open_url:(string -> unit) ->
  on_signed_in:(Client.Sign_in.account -> unit) ->
  unit ->
  Guitype.View.t
