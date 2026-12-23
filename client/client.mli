(** A server, asked for one person. *)

module Web = Web
module Sign_in = Sign_in

type error = Session.error

val error_to_string : [< error ] -> string
(** The error, in a sentence. *)

type t

val create :
  web:Web.t ->
  mono_clock:_ Eio.Time.Mono.t ->
  server:string ->
  token:string ->
  t
(** [server] is its address, as [https://example.social]. *)

val pause : t -> Mtime.Span.t -> unit
(** Waits that long, on the clock it was made with. *)

val call : t -> 'a Mastodon.Api.call -> ('a, error) result

val page :
  t -> 'a Mastodon.Api.page_call -> ('a Mastodon.Api.page, error) result

val server : t -> (Mastodon.Entity.server, error) result
(** What the server allows, asked as its version has it. *)

val upload :
  t ->
  name:string ->
  type_:string ->
  description:string ->
  string ->
  (Mastodon.Id.Media.t, error) result
(** Sends a file's contents to go with a post, and waits until the server has
    made it ready. *)

(** What a server tells of as it happens. *)
type event =
  | Connected
      (** What happened before it is not told: at first, and each time the
          stream was lost. *)
  | Arrived of Mastodon.Entity.post  (** In the home timeline. *)
  | Changed of Mastodon.Entity.status
  | Deleted of Mastodon.Id.Status.t
  | Notified of Mastodon.Entity.notification

val follow : t -> streaming:string option -> string -> (event -> unit) -> unit
(** Hears the events of a {!Mastodon.Api.stream} for as long as its fiber runs,
    at the address [streaming] if the server says one, and tries again, less and
    less often, when the stream is lost. *)

val directory : Web.t -> (Mastodon.Entity.listing list, error) result
(** The servers that take new people, for one who has no account yet. *)
