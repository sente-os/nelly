(* The small pictures of what can be done to a post, drawn in a square around
   a point: the system has icons for none of them. Those every app draws are
   guitype's, Fluent's; reply, boost and bookmark are Nelly's alone. *)

module Drawing = Guitype.Drawing

let at (centre : Drawing.point) size x y : Drawing.point =
  { x = centre.x +. (x *. size); y = centre.y +. (y *. size) }

let line size = Float.max 1. (size /. 10.)

let stroke color size path =
  Drawing.stroke ~ends:Round color ~width:(line size) path

let polyline = function
  | [] -> []
  | first :: rest ->
      Drawing.Move_to first :: List.map (fun p -> Drawing.Line_to p) rest

(* An arrow back to the left. *)
let reply color centre size =
  let p = at centre size in
  [
    stroke color size
      (polyline [ p (-0.1) (-0.4); p (-0.45) (-0.05); p (-0.1) 0.3 ]);
    stroke color size
      [
        Move_to (p (-0.45) (-0.05));
        Line_to (p 0.1 (-0.05));
        Curve_to (p 0.35 (-0.05), p 0.45 0.1, p 0.45 0.4);
      ];
  ]

(* Two arrows, one after the other. *)
let boost color centre size =
  let p = at centre size in
  [
    stroke color size
      (polyline [ p 0.05 (-0.3); p (-0.3) (-0.3); p (-0.3) 0.3 ]);
    stroke color size
      (polyline [ p (-0.48) 0.12; p (-0.3) 0.32; p (-0.12) 0.12 ]);
    stroke color size (polyline [ p (-0.05) 0.3; p 0.3 0.3; p 0.3 (-0.3) ]);
    stroke color size
      (polyline [ p 0.12 (-0.12); p 0.3 (-0.32); p 0.48 (-0.12) ]);
  ]

(* One of the signs every app draws alike, Fluent's, in the square. *)
let shared sign color (centre : Drawing.point) size =
  let half = size /. 2. in
  [
    Guitype.Sign.draw sign color
      {
        left = centre.x -. half;
        top = centre.y -. half;
        right = centre.x +. half;
        bottom = centre.y +. half;
      };
  ]

let star ~full = shared (if full then Star_full else Star)

let bookmark ~full color centre size =
  let p = at centre size in
  let path =
    Drawing.polygon
      [
        p (-0.28) (-0.42);
        p 0.28 (-0.42);
        p 0.28 0.42;
        p 0. 0.16;
        p (-0.28) 0.42;
      ]
  in
  if full then [ Drawing.fill color path ] else [ stroke color size path ]

let more = shared Dots
let play = shared Play
let close size = [ Guitype.Sign.centred Cross Panel_text size ]
