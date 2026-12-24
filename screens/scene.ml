(* Nelly's country: hills with windows standing on them, for servers, and
   letters going from one to another as paper planes. It is drawn as its window
   is sized, so it is sharp at any size. *)

module Drawing = Guitype.Drawing

let rgb hex : Drawing.color = Rgb (Guitype.Color.of_hex hex)

(* Nelly's own icon. *)
let elephant : Drawing.icon = Type "application/x-vnd.sente-nelly"
let ink = rgb 0x22313a
let white = rgb 0xffffff
let sky_top = rgb 0x6fb1dc
let sky_foot = rgb 0xfbeed3

type hill = {
  color : Drawing.color;
  middle : float;  (** Of the height, from the top. *)
  swell : float;  (** Of the height. *)
  waves : float;  (** Across the width. *)
  from : float;  (** Of a wave. *)
}

let far =
  { color = rgb 0xc3dcd6; middle = 0.6; swell = 0.075; waves = 1.6; from = 0.1 }

let middle =
  { color = rgb 0x9ccabb; middle = 0.7; swell = 0.07; waves = 1.2; from = 0.62 }

let near =
  { color = rgb 0x6fb09a; middle = 0.79; swell = 0.05; waves = 1.; from = 0.15 }

let front =
  { color = rgb 0x3f8c74; middle = 0.9; swell = 0.04; waves = 0.8; from = 0.95 }

(* How far down a hill's top is, at [x] of the way across. *)
let top_of hill x =
  let turn = 2. *. Float.pi *. ((x *. hill.waves) +. hill.from) in
  hill.middle
  -. (hill.swell *. (Float.sin turn +. (0.35 *. Float.sin (turn *. 2.3))))

let steps = 80

let hill_path (r : Drawing.rect) hill =
  let width = r.right -. r.left and height = r.bottom -. r.top in
  let top i =
    let x = Float.of_int i /. Float.of_int steps in
    Drawing.
      { x = r.left +. (x *. width); y = r.top +. (top_of hill x *. height) }
  in
  Drawing.polygon
    (({ x = r.left; y = r.bottom } : Drawing.point)
     :: List.init (steps + 1) top
    @ [ { x = r.right; y = r.bottom } ])

let box ~left ~top ~width ~height : Drawing.rect =
  { left; top; right = left +. width; bottom = top +. height }

let cloud (at : Drawing.point) size =
  List.map
    (fun (x, y, radius) ->
      Drawing.fill white
        (Drawing.circle
           { x = at.x +. (x *. size); y = at.y +. (y *. size) }
           ~radius:(radius *. size)))
    [
      (-0.55, 0.12, 0.26);
      (-0.2, -0.08, 0.36);
      (0.25, 0., 0.32);
      (0.6, 0.14, 0.22);
    ]
  @ [
      Drawing.fill white
        (Drawing.rounded ~radius:(0.13 *. size)
           (box
              ~left:(at.x -. (0.78 *. size))
              ~top:(at.y +. (0.12 *. size))
              ~width:(1.58 *. size) ~height:(0.26 *. size)));
    ]

let tree (foot : Drawing.point) size color =
  let line = Float.max 1. (size *. 0.05) in
  let crown =
    Drawing.circle
      { foot with y = foot.y -. (size *. 0.68) }
      ~radius:(size *. 0.32)
  in
  [
    Drawing.stroke ~ends:Round ink ~width:(size *. 0.09)
      [ Move_to foot; Line_to { foot with y = foot.y -. (size *. 0.5) } ];
    Drawing.fill color crown;
    Drawing.stroke ink ~width:line crown;
  ]

(* A window with a post in it, standing on the ground: a server. *)
let window (foot : Drawing.point) size face =
  let line = Float.max 1. (size *. 0.035) in
  let width = size *. 1.15 and height = size *. 0.8 in
  let left = foot.x -. (width /. 2.) and top = foot.y -. height in
  let frame = box ~left ~top ~width ~height in
  let tab =
    box ~left
      ~top:(top -. (size *. 0.18))
      ~width:(size *. 0.55) ~height:(size *. 0.18)
  in
  let part x y w h =
    box
      ~left:(left +. (x *. size))
      ~top:(top +. (y *. size))
      ~width:(w *. size) ~height:(h *. size)
  in
  let outlined color rect =
    [
      Drawing.fill color (Drawing.rounded rect);
      Drawing.stroke ink ~width:line (Drawing.rounded rect);
    ]
  in
  let written x y w =
    Drawing.fill (rgb 0xb4bec4)
      (Drawing.rounded ~radius:(size *. 0.03) (part x y w 0.07))
  in
  outlined (rgb 0xffcb2e) tab
  @ outlined (rgb 0xe4e4e4) frame
  @ outlined (rgb 0xfff3b8)
      (box
         ~left:(tab.left +. (size *. 0.05))
         ~top:(tab.top +. (size *. 0.05))
         ~width:(size *. 0.085) ~height:(size *. 0.085))
  @ [
      Drawing.fill white (Drawing.rounded (part 0.07 0.07 1.01 0.66));
      Drawing.fill face
        (Drawing.rounded ~radius:(size *. 0.03) (part 0.14 0.15 0.22 0.22));
      written 0.43 0.16 0.38;
      written 0.43 0.29 0.55;
      written 0.14 0.45 0.84;
      written 0.14 0.58 0.6;
    ]

(* A paper plane flying to the right, [turn] radians from level. *)
let plane (at : Drawing.point) size turn =
  let p x y : Drawing.point =
    {
      x = at.x +. (size *. ((x *. Float.cos turn) -. (y *. Float.sin turn)));
      y = at.y +. (size *. ((x *. Float.sin turn) +. (y *. Float.cos turn)));
    }
  in
  let sheet color corners =
    let path = Drawing.polygon corners in
    [
      Drawing.fill color path;
      Drawing.stroke ~ends:Round ink ~width:(Float.max 1. (size *. 0.05)) path;
    ]
  in
  let nose = p 0.6 (-0.05) in
  sheet (rgb 0xb9cbd6) [ nose; p (-0.28) 0.14; p (-0.2) 0.42 ]
  @ sheet white [ nose; p (-0.6) (-0.3); p (-0.28) 0.14 ]
  @ sheet (rgb 0xe9f0f4) [ nose; p (-0.08) 0.2; p 0.12 0.36 ]

let along (a : Drawing.point) (b : Drawing.point) (c : Drawing.point) t :
    Drawing.point =
  let u = 1. -. t in
  let at a b c = (u *. u *. a) +. (2. *. u *. t *. b) +. (t *. t *. c) in
  { x = at a.x b.x c.x; y = at a.y b.y c.y }

(* A letter on its way: dots along a curve through [over], and the plane where
   it is by now. *)
let flight a over c ~size ~now =
  let n = 22 in
  let dots =
    List.filter_map
      (fun i ->
        let t = Float.of_int i /. Float.of_int n in
        if Float.compare t (now -. 0.07) > 0 then None
        else
          Some
            (Drawing.fill
               (Faded (white, 0.9))
               (Drawing.circle (along a over c t) ~radius:(size *. 0.055))))
      (List.init n Fun.id)
  in
  let here = along a over c now and next = along a over c (now +. 0.02) in
  dots @ plane here size (Float.atan2 (next.y -. here.y) (next.x -. here.x))

(* The country in the frame, with Nelly in it if told. *)
let draw ~nelly (r : Drawing.rect) =
  let width = r.right -. r.left and height = r.bottom -. r.top in
  let on hill x : Drawing.point =
    {
      x = r.left +. (x *. width);
      y = r.top +. ((top_of hill x +. 0.012) *. height);
    }
  in
  let ground hill = Drawing.fill hill.color (hill_path r hill) in
  let at x y : Drawing.point =
    { x = r.left +. (x *. width); y = r.top +. (y *. height) }
  in
  let unit = Float.min height (width *. 0.6) in
  let above (p : Drawing.point) by : Drawing.point =
    { p with y = p.y -. (by *. unit) }
  in
  let sky =
    Drawing.gradient r
      ({ x = r.left; y = r.top }, sky_top)
      ({ x = r.left; y = r.top +. (0.7 *. height) }, sky_foot)
  in
  let a = on far 0.13 and b = on middle 0.36 and c = on far 0.77 in
  [
    sky;
    Drawing.fill (rgb 0xfff6d8)
      (Drawing.circle (at 0.8 0.2) ~radius:(0.075 *. unit));
  ]
  @ cloud (at 0.16 0.17) (0.13 *. unit)
  @ cloud (at 0.55 0.1) (0.09 *. unit)
  @ cloud (at 0.92 0.33) (0.1 *. unit)
  @ window a (0.12 *. unit) (rgb 0xe2725b)
  @ window c (0.13 *. unit) (rgb 0x4f86c6)
  @ [ ground far ]
  @ tree (on middle 0.05) (0.1 *. unit) (rgb 0x5fa58c)
  @ window b (0.17 *. unit) (rgb 0x8a6fc0)
  @ tree (on middle 0.46) (0.11 *. unit) (rgb 0x5fa58c)
  @ tree (on middle 0.94) (0.12 *. unit) (rgb 0x5fa58c)
  @ [ ground middle ]
  @ tree (on near 0.21) (0.16 *. unit) (rgb 0x4b9a7e)
  @ tree (on near 0.26) (0.12 *. unit) (rgb 0x4b9a7e)
  @ window (on near 0.92) (0.2 *. unit) (rgb 0xe9a93c)
  @ [ ground near ]
  @ flight (above a 0.13) (at 0.24 0.12) (above b 0.2) ~size:(0.075 *. unit)
      ~now:0.62
  @ flight (above b 0.2) (at 0.62 0.02) (above c 0.15) ~size:(0.095 *. unit)
      ~now:0.55
  @ [ ground front ]
  @
  if nelly then
    let side = Float.round (0.5 *. unit) in
    let foot = on front 0.57 in
    [
      Drawing.icon elephant
        (box
           ~left:(Float.round (foot.x -. (side /. 2.)))
           ~top:(Float.round (foot.y +. (0.09 *. height) -. side))
           ~width:side ~height:side);
    ]
  else []

let whole ({ width; height; _ } : Drawing.size) =
  box ~left:0. ~top:0. ~width ~height

(* What a server shows of itself, in the frame: nothing while it is fetched,
   and the country if it has none. *)
let or_picture ~pictures ~read address frame =
  match address with
  | None -> draw ~nelly:true frame
  | Some address -> (
      match Pictures.file pictures address with
      | Some file -> (
          match read file with
          | Some picture -> [ Drawing.picture picture frame ]
          | None -> [ Drawing.fill Post_view.under (Drawing.rounded frame) ])
      | None when Pictures.is_coming pictures address ->
          [ Drawing.fill Post_view.under (Drawing.rounded frame) ]
      | None -> draw ~nelly:true frame)
