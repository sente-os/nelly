(** Posts as they are now, wherever they are shown: what the person did to one,
    and what the server told of one since a list was read, show in every list at
    once. *)

module Entity := Mastodon.Entity
module Id := Mastodon.Id

type t

val make : unit -> t

val now : t -> Entity.status -> Entity.status option
(** The post as it is now, or [None] once it is deleted. Followed as a signal.
*)

val changed : t -> Entity.status -> unit
(** The server told of it anew. *)

val deleted : t -> Id.Status.t -> unit

val toggled : Entity.status -> Mastodon.Api.mark -> Entity.status
(** The post with the mark put or taken away, and counted. *)

val is_marked : Entity.status -> Mastodon.Api.mark -> bool

type shown = { revealed : bool; uncovered : bool }

val shown : t -> Entity.status -> shown
(** What the person has uncovered of it. Followed as a signal. *)

val show : t -> Entity.status -> shown -> unit
