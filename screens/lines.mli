(** Styled text broken into lines, to draw in a canvas: a paragraph of guitype's
    has links that cannot be pressed and no pictures in it. *)

type t

val make : within:float -> size:float -> Mastodon.Rich.block list -> t
(** The blocks at [size] pixels, no line wider than [within]. *)

val height : t -> float

val draw :
  t ->
  picture:(string -> Guitype.Drawing.picture option) ->
  color:Guitype.Drawing.color ->
  muted:Guitype.Drawing.color ->
  left:float ->
  top:float ->
  on_link:(string -> 'a) ->
  'a Guitype.Drawing.t list
(** The lines, each link an area with what [on_link] gives for its address, and
    each emoji the [picture] at its address, or its name until there is one. *)

val line :
  picture:(string -> Guitype.Drawing.picture option) ->
  ?bold:bool ->
  color:Guitype.Drawing.color ->
  size:float ->
  within:float ->
  left:float ->
  middle:float ->
  Mastodon.Rich.inline list ->
  float * 'a Guitype.Drawing.t list
(** One line, cut at [within], the middle of its capitals at [middle]; and how
    wide it is. *)

val width :
  ?bold:bool -> ?face:Guitype.Drawing.face -> size:float -> string -> float
(** {!Guitype.Drawing.text_width}, remembered. *)

val centred :
  t ->
  color:Guitype.Drawing.color ->
  center:float ->
  top:float ->
  'a Guitype.Drawing.t list
(** The words of a plain text, each line with its middle at [center]. *)

val first_line : within:float -> size:float -> string -> string * string
(** What of the text fits a first line of so many pixels, and the rest. *)
