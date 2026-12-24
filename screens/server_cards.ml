(* Servers as cards, like the packages in Bento: a picture over a name, what it
   says of itself, and who is there. One canvas draws those that are seen, so
   that only their pictures are fetched. *)

module R = Guitype.Reactive
module Drawing = Guitype.Drawing
module Canvas = Guitype.Canvas

type card = {
  name : string;
  about : string;
  note : string;
  picture : string option;  (** Its address. *)
}

(* Ems. *)
let narrowest = 16.
let widest = 26.
let most_columns = 3
let gap = Card.gap
let inside = 0.7

(* As wide for its height as the pictures servers show are. *)
let picture_shape = 1.9

type plan = {
  em : float;
  columns : int;
  wide : float;
  high : float;
  tall : float;
}

let plan ({ em; width; _ } : Drawing.size) =
  let room = (width /. em) -. gap in
  let columns =
    Int.max 1 (Int.min most_columns (Float.to_int (room /. (narrowest +. gap))))
  in
  let wide =
    Float.min widest ((room /. Float.of_int columns) -. gap) *. em
    |> Float.round
  in
  let high = Float.round ((wide -. (2. *. inside *. em)) /. picture_shape) in
  let tall = Float.round (high +. ((inside +. 6.6) *. em)) in
  { em; columns; wide; high; tall }

let cell { em; columns; wide; tall; _ } i : Drawing.rect =
  let left =
    Float.round (gap *. em)
    +. (Float.of_int (i mod columns) *. (wide +. Float.round (gap *. em)))
  and top =
    Float.round (gap *. em)
    +. (Float.of_int (i / columns) *. (tall +. Float.round (gap *. em)))
  in
  { left; top; right = left +. wide; bottom = top +. tall }

let height count size =
  let ({ em; columns; tall; _ } as plan) = plan size in
  let rows = (count + columns - 1) / columns in
  if rows = 0 then 0.
  else (((cell plan ((rows - 1) * columns)).top +. tall) /. em) +. gap

let draw_card { em; high; _ } ~picture ~selected (cell : Drawing.rect) card =
  let pad = Float.round (inside *. em) in
  let left = cell.left +. pad and right = cell.right -. pad in
  let top = cell.top +. pad in
  let frame : Drawing.rect = { left; top; right; bottom = top +. high } in
  let within = right -. left in
  let text ?(bold = false) color y said =
    Drawing.text ~bold ~within color ~size:em
      { x = left; y = Float.round (frame.bottom +. (y *. em)) }
      said
  in
  let first, rest = Lines.first_line ~within ~size:em card.about in
  [ Card.ground em cell ]
  @ picture card.picture frame
  @ [
      text ~bold:true Post_view.ink 1.2 card.name;
      text Post_view.ink 2.7 first;
      text Post_view.ink 4.1 rest;
      text Post_view.muted 5.7 card.note;
      Card.edge ~chosen:selected em cell;
      Drawing.area cell card.name;
    ]

let make ~pictures ~cards ~on_open () =
  let chosen, set_chosen = R.create_signal ~equals:Int.equal 0 in
  let focused, set_focused = R.create_signal ~equals:Bool.equal false in
  let columns = ref 1 in
  let draw (size : Drawing.size) =
    let plan = plan size in
    columns := plan.columns;
    let seen = size.seen () in
    let picture =
      Scene.or_picture ~pictures ~read:(fun file ->
          size.read ~height:(2. *. plan.high) file)
    in
    List.concat
      (List.mapi
         (fun i card ->
           let cell = cell plan i in
           if
             Float.compare cell.bottom seen.top < 0
             || Float.compare cell.top seen.bottom > 0
           then []
           else
             draw_card plan ~picture
               ~selected:(R.get focused && i = R.get chosen)
               cell card)
         (cards ()))
  in
  let go to_ =
    let last = List.length (cards ()) - 1 in
    let next = to_ (Int.min last (R.get chosen)) in
    if next >= 0 && next <= last then R.set set_chosen next
  in
  Canvas.make
    ~width:(Const (narrowest +. (2. *. gap)))
    ~height:(Derived (fun () -> height (List.length (cards ()))))
    ~draw:(Const draw)
    ~visible:
      (Const
         (fun size ->
           if R.get focused then Some (cell (plan size) (R.get chosen))
           else None))
    ~on_press:on_open ~on_focus:(R.set set_focused)
    ~on_key:(function
      | Left -> go pred
      | Right -> go succ
      | Up -> go (fun i -> i - !columns)
      | Down -> go (fun i -> i + !columns)
      | Home -> go (fun _ -> 0)
      | End -> go (fun _ -> List.length (cards ()) - 1)
      | Enter ->
          Option.iter
            (fun card -> on_open card.name)
            (List.nth_opt (cards ()) (R.get chosen))
      | Delete | Page_up | Page_down | Escape | Backspace | Char _ | Command _
        ->
          ())
    ()
