(** Nelly's window: the columns of posts and of what has happened, the pages
    opened in them, and signing in. *)

type computer = {
  web : Client.Web.t;
  sign_in : Client.Sign_in.account Welcome.browser;
  create : Client.Sign_in.made Welcome.browser;
  download : Pictures.download;
  open_url : string -> (unit, string) result;
  notify : title:string -> string -> unit;
  tell_server : string -> unit;
      (** Sends Nelly's server a message, starting it if it does not run. *)
  random : int -> string;  (** So many bytes that nobody can guess. *)
}
(** What it asks of the computer and the network. *)

val notifications_address : string
(** What Nelly is given to open to show its notifications. *)

val new_post_address : string

val make :
  computer ->
  now:(unit -> Ptime.t) ->
  mono_clock:_ Eio.Time.Mono.t ->
  folder:string ->
  cache:string ->
  unit ->
  unit
(** The windows. [folder] is Nelly's own among the settings, and [cache] the
    folder the system keeps for every program. Made inside {!Guitype.App.run}.
*)
