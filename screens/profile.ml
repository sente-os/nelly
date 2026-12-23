(* Who an account is, over its posts. *)

module R = Guitype.Reactive
module Drawing = Guitype.Drawing
module Canvas = Guitype.Canvas
module Entity = Mastodon.Entity

type press = Follow | Link of string

(* A third as high as it is wide, as Mastodon asks for the picture to be. *)
let banner ({ em; width; _ } : Drawing.size) =
  Float.max 7. (Float.min 18. (width /. em /. 3.))

let avatar = 6.
let margin = 1.

let follow_text : Entity.relationship -> string = function
  | { following = true; _ } -> "Unfollow"
  | { requested = true; _ } -> "Cancel request"
  | { followed_by = true; _ } -> "Follow back"
  | { following = false; requested = false; followed_by = false } -> "Follow"

let counts (a : Entity.account) =
  let n = Servers.thousands in
  Printf.sprintf "%s posts \u{00B7} %s following \u{00B7} %s followers"
    (n a.posts) (n a.following) (n a.followers)

let note ({ em; width; _ } : Drawing.size) (a : Entity.account) =
  Lines.make ~within:(width -. (2. *. margin *. em)) ~size:em a.note

(* The note's top, in the font's size. *)
let note_top size = banner size +. (avatar /. 2.) +. 4.6

let height account (size : Drawing.size) =
  note_top size +. (Lines.height (note size (account ())) /. size.em) +. 3.

let draw ~picture ~account ~relationship
    ({ em; width; read; _ } as size : Drawing.size) =
  let (a : Entity.account) = account () in
  let ink = Post_view.ink and muted = Post_view.muted in
  let shown ?height address =
    Option.bind (picture address) (fun file -> read ?height file)
  in
  let left = em *. margin and tall = Float.round (em *. banner size) in
  let whole : Drawing.rect =
    { left = 0.; top = 0.; right = width +. 1.; bottom = tall }
  in
  let side = Float.round (em *. avatar) in
  let top = Float.round (tall -. (side /. 2.)) in
  let face : Drawing.rect =
    { left; top; right = left +. side; bottom = top +. side }
  in
  let around : Drawing.rect =
    {
      left = face.left -. 3.;
      top = face.top -. 3.;
      right = face.right +. 3.;
      bottom = face.bottom +. 3.;
    }
  in
  let filled color rect = Drawing.fill color (Drawing.rounded rect) in
  let name_middle = top +. side +. (em *. 1.2) in
  let within = width -. (2. *. left) in
  let _, name =
    Lines.line ~picture:shown ~bold:true ~color:ink ~size:(em *. 1.5) ~within
      ~left ~middle:name_middle
      (Mastodon.Rich.inlines ~emojis:a.emojis a.name)
  in
  let lines = note size a in
  let note_top = em *. note_top size in
  let button =
    match relationship () with
    | None -> []
    | Some relationship ->
        let said = follow_text relationship in
        let wide = Float.round (Lines.width ~size:em said +. (em *. 2.)) in
        let top = tall +. (em *. 0.7) in
        let frame : Drawing.rect =
          {
            left = width -. left -. wide;
            top;
            right = width -. left;
            bottom = top +. Float.round (em *. 2.);
          }
        in
        [
          Drawing.button frame;
          Drawing.text ~align:Center Panel_text ~size:em
            { x = frame.left +. (wide /. 2.); y = top +. em }
            said;
          Drawing.area frame Follow;
        ]
  in
  filled Document (Scene.whole size)
  ::
  (match Option.bind a.header (shown ~height:(width /. 3. *. 2.)) with
  | Some p -> [ Drawing.picture p whole ]
  | None -> Scene.draw ~nelly:false whole)
  @ [ filled Document around ]
  @ (match shown ~height:(2. *. side) a.avatar with
    | Some p -> [ Drawing.picture p face ]
    | None -> [ filled Post_view.under face ])
  @ name
  @ [
      Drawing.text ~within muted ~size:em
        { x = left; y = name_middle +. (em *. 1.6) }
        ("@" ^ a.handle
        ^ (if a.bot then " \u{00B7} automated" else "")
        ^ if a.locked then " \u{00B7} approves followers" else "");
    ]
  @ button
  @ Lines.draw lines ~picture:shown ~color:ink ~muted ~left ~top:note_top
      ~on_link:(fun address -> Link address)
  @ [
      Drawing.text ~within muted ~size:em
        { x = left; y = note_top +. Lines.height lines +. (em *. 1.4) }
        (counts a);
      filled Post_view.line
        {
          left = 0.;
          top = size.height -. 1.;
          right = width +. 1.;
          bottom = size.height;
        };
    ]

(* [relationship] is [None] until it is known, and of the person's own. *)
let make ~pictures ~account ~relationship ~on_press () =
  Canvas.make ~width:(Const 24.)
    ~height:(Const (height account))
    ~draw:
      (Const (draw ~picture:(Pictures.file pictures) ~account ~relationship))
    ~on_press ()
