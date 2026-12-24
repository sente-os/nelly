(** A post, laid out once for its width and then drawn wherever it is scrolled
    to. *)

module Entity := Mastodon.Entity

(** What is pressed in one. *)
type press =
  | Open of Entity.status
  | Open_profile of Entity.account
  | Open_link of Entity.link
  | Reveal of Entity.status  (** Shows what its warning hides, or hides it. *)
  | Uncover of Entity.status  (** Shows the pictures it covers. *)
  | View of Entity.media list * int
  | Reply of Entity.status
  | Toggle of Entity.status * Mastodon.Api.mark
  | More of Entity.status

type said = {
  event : Entity.event;
  account : Entity.account;
  at : Ptime.t option;  (** Where it is not the post's own time. *)
}
(** What is said over a post, or in place of one. *)

(** What a search finds besides posts, and what parts them. *)
type found = Person of Entity.account | Hashtag of string | Heading of string

type row = {
  key : string;  (** Its own among the rows it is with. *)
  said : said option;
  status : Entity.status option;
  found : found option;  (** In place of the rest. *)
}

type shown = { revealed : bool; uncovered : bool; large : bool }
(** Whether what its warning hides is shown, and its pictures; and whether it is
    the one its page is about. *)

type t

val make : em:float -> width:float -> shown -> row -> t
val height : t -> float

val draw :
  t ->
  size:Guitype.Drawing.size ->
  picture:(string -> string option) ->
  now:Ptime.t ->
  chosen:bool ->
  top:float ->
  press Guitype.Drawing.t list
(** The post on its card, with its top at [top], marked if it is [chosen].
    [picture] is the file of the picture at an address, once it is here. *)

val card : t -> size:Guitype.Drawing.size -> top:float -> Guitype.Drawing.rect
(** Where its card is, which has a gap over it. *)

val can_be_boosted : Entity.status -> bool

(** {1 The colours it is drawn in} *)

val ink : Guitype.Drawing.color
val muted : Guitype.Drawing.color

val line : Guitype.Drawing.color
(** Between two parts of a page. *)

val under : Guitype.Drawing.color
(** Where a picture is still to come. *)
