(** The window a post is written in. *)

type start = {
  answers : Mastodon.Entity.status option;  (** The post it replies to. *)
}

val make :
  Session.t ->
  random:(int -> string) ->
  start ->
  on_posted:(Mastodon.Entity.post -> unit) ->
  on_close:(unit -> unit) ->
  unit
(** [random n] is [n] bytes nobody else has, by which the server knows a post
    sent twice. *)
