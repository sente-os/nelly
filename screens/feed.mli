(** A list the server gives a page at a time, newest first, which grows at both
    ends: older ones as the person gets to them, and newer ones when the person
    asks to see them, so that what they read does not move. *)

type 'a t
type state = Loading | Ready | Failed of string

val make :
  key:('a -> string) ->
  ask:('a Mastodon.Api.page_call -> ('a Mastodon.Api.page, Client.error) result) ->
  'a Mastodon.Api.page_call ->
  'a t
(** Asks for nothing yet. *)

val items : 'a t -> 'a list

val state : 'a t -> state
(** Of what was last asked. These, and {!waiting}, are followed as signals. *)

val waiting : 'a t -> int
(** How many newer ones have come and are not among the {!items}. *)

val reload : 'a t -> unit
(** Asks for the newest, in place of all there are. *)

val catch_up : 'a t -> unit
(** Asks for the newest, and has those that are new wait; {!reload}s while there
    are none. *)

val arrive : 'a t -> 'a -> unit
(** One the server told of, to wait. *)

val show_waiting : 'a t -> unit

val older : 'a t -> unit
(** Asks for the page after the last, unless one is asked for already or there
    is none. After a failure it asks for nothing until {!retry}. *)

val retry : 'a t -> unit

(** {1 Where it is scrolled to} *)

val seen : 'a t -> Guitype.Drawing.rect option
(** What was last seen of it, for a page made again to go back to. *)

val saw : 'a t -> Guitype.Drawing.rect -> unit
