(** Rows of posts, one under another, in one canvas that draws those that are
    seen: to be put in a {!Guitype.Scroll}. *)

val make :
  rows:(unit -> Post_view.row list) ->
  ?nothing:(unit -> string) ->
  ?about:string ->
  posts:Posts.t ->
  pictures:Pictures.t ->
  now:(unit -> Ptime.t) ->
  ?seen:Guitype.Drawing.rect ->
  ?on_seen:(Guitype.Drawing.rect -> unit) ->
  ?on_near_end:(unit -> unit) ->
  ?on_focus:(unit -> unit) ->
  on_press:(Post_view.press -> unit) ->
  unit ->
  Guitype.View.t
(** [rows], [nothing], what is said where there are no rows, and [now] are
    followed. The row whose key is [about] is written larger, and scrolled to at
    first, unless the page is scrolled to [seen], where it was left.
    [on_near_end] is called while the last rows are nearly seen.

    The up and down arrows go from post to post, Enter opens the one chosen, and
    R, B, F and D reply to it, boost it, make it a favourite and bookmark it.
    Page Up and Page Down, Home and End scroll. *)
