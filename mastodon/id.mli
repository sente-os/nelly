(** What a server names a thing by: a text of its own, which says nothing. Each
    kind of thing has a type of its own, so that one is never asked for by
    another's. *)

module type S = sig
  type t = private string

  val of_string : string -> t
  val equal : t -> t -> bool
end

module Account : S
module Status : S
module Media : S
module Notification : S

module List : S
(** Of accounts, which the person made. *)
