(* What a list shows when there is nothing in it: Nelly, over why. *)

module R = Guitype.Reactive
module Drawing = Guitype.Drawing
module Canvas = Guitype.Canvas

(* Ems. *)
let nelly = 8.
let widest = 26.

let make ~title ~hint () =
  let draw ({ width; height; em; _ } : Drawing.size) =
    let title = title () and hint = hint () in
    let muted = Drawing.muted ~on:Panel Panel_text in
    let words text =
      [
        {
          Mastodon.Rich.kind = Paragraph;
          inlines = [ Text (Mastodon.Rich.plain, text) ];
        };
      ]
    in
    let within = Float.min (width -. (2. *. em)) (widest *. em) in
    let hint = Lines.make ~within ~size:em (words hint) in
    let side = Float.round (nelly *. em) in
    let tall = side +. (2.6 *. em) +. Lines.height hint in
    let top = Float.max 0. (Float.round ((height -. tall) /. 2.4)) in
    let center = Float.round (width /. 2.) in
    Drawing.icon Scene.elephant
      {
        left = center -. (side /. 2.);
        top;
        right = center +. (side /. 2.);
        bottom = top +. side;
      }
    :: Drawing.text ~align:Center ~bold:true ~within Panel_text ~size:(1.2 *. em)
         { x = center; y = top +. side +. (1.2 *. em) }
         title
    :: Lines.centred hint ~color:muted ~center ~top:(top +. side +. (2.4 *. em))
  in
  Canvas.make ~width:(Const 16.)
    ~height:(Const (fun _ -> 16.))
    ~grows:(Const Both) ~draw:(Const draw) ()
