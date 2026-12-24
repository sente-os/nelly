module type S = sig
  type t = private string

  val of_string : string -> t
  val equal : t -> t -> bool
end

module Text = struct
  type t = string

  let of_string = Fun.id
  let equal = String.equal
end

module Account : S = Text
module Status : S = Text
module Media : S = Text
module Notification : S = Text
module List : S = Text
