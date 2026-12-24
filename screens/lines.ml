module Drawing = Guitype.Drawing
module Rich = Mastodon.Rich

(* Asking the system costs more than drawing, and a page asks for the same
   words over and over. *)
let widths : (string, float) Hashtbl.t = Hashtbl.create 4096
let most_widths = 50_000

let width ?(bold = false) ?(face = Drawing.Regular) ~size text =
  let face_key =
    match face with Regular -> 'r' | Italic -> 'i' | Fixed -> 'f'
  in
  let key = Printf.sprintf "%b%c%.2f %s" bold face_key size text in
  match Hashtbl.find_opt widths key with
  | Some width -> width
  | None ->
      let width = Drawing.text_width ~bold ~face ~size text in
      if Hashtbl.length widths >= most_widths then Hashtbl.reset widths;
      Hashtbl.replace widths key width;
      width

let face (style : Rich.style) : Drawing.face =
  if style.fixed then Fixed else if style.italic then Italic else Regular

type piece = Words of Rich.style * string | Picture of Rich.emoji

let emoji_side size = Float.round (size *. 1.3)

let piece_width ~size = function
  | Words (style, text) -> width ~bold:style.bold ~face:(face style) ~size text
  | Picture _ -> emoji_side size

let same_style (a : Rich.style) (b : Rich.style) =
  a.bold = b.bold && a.italic = b.italic && a.fixed = b.fixed
  && Option.equal String.equal a.link b.link

(* What is between two places a line may be broken at, and whether there is a
   space before it. *)
type word = { pieces : piece list; spaced : bool }
type item = Word of word | New_line

(* The letters of a text, each whole. *)
let letters text =
  let rec go found i =
    if i >= String.length text then List.rev found
    else
      let n =
        Int.max 1 (Uchar.utf_decode_length (String.get_utf_8_uchar text i))
      in
      go (String.sub text i n :: found) (i + n)
  in
  go [] 0

let items inlines =
  let ended pieces spaced found =
    if List.is_empty pieces then found
    else Word { pieces = List.rev pieces; spaced } :: found
  in
  let rec go pieces spaced found = function
    | [] -> List.rev (ended pieces spaced found)
    | Rich.Break :: rest ->
        go [] false (New_line :: ended pieces spaced found) rest
    | Emoji emoji :: rest -> go (Picture emoji :: pieces) spaced found rest
    | Text (style, text) :: rest ->
        let add (pieces, spaced, found) i part =
          let pieces, spaced, found =
            if i = 0 then (pieces, spaced, found)
            else ([], true, ended pieces spaced found)
          in
          if String.equal part "" then (pieces, spaced, found)
          else (Words (style, part) :: pieces, spaced, found)
        in
        let (pieces, spaced, found), _ =
          List.fold_left
            (fun (at, i) part -> (add at i part, i + 1))
            ((pieces, spaced, found), 0)
            (String.split_on_char ' ' text)
        in
        go pieces spaced found rest
  in
  go [] false [] inlines

(* A line's pieces with those of one style after another made one, so that a
   line is few texts to draw. *)
let joined pieces =
  List.rev
    (List.fold_left
       (fun before piece ->
         match (piece, before) with
         | Words (style, text), Words (last, said) :: rest
           when same_style style last ->
             Words (last, said ^ text) :: rest
         | (Words _ | Picture _), _ -> piece :: before)
       [] pieces)

(* A space takes the style of what is before it, unless it would lengthen a
   link into the words after it. *)
let space_after pieces next =
  match (List.rev pieces, next) with
  | Words (a, _) :: _, Words (b, _) :: _ when same_style a b -> Words (a, " ")
  | Words (a, _) :: _, _ -> Words ({ a with link = None }, " ")
  | (Picture _ :: _ | []), _ -> Words (Rich.plain, " ")

let broken ~within ~size inlines =
  let measure pieces =
    List.fold_left (fun sum p -> sum +. piece_width ~size p) 0. pieces
  in
  (* A word longer than a line, as an address may be, is broken anywhere. *)
  let rec cut line line_width lines = function
    | [] -> (line, line_width, lines)
    | piece :: rest ->
        let w = piece_width ~size piece in
        if
          Float.compare (line_width +. w) within > 0 && not (List.is_empty line)
        then cut [ piece ] w (List.rev line :: lines) rest
        else cut (piece :: line) (line_width +. w) lines rest
  in
  let split = function
    | Picture _ as piece -> [ piece ]
    | Words (style, text) ->
        List.map (fun letter -> Words (style, letter)) (letters text)
  in
  let place (line, line_width, lines) = function
    | New_line -> ([], 0., List.rev line :: lines)
    | Word { pieces; spaced } ->
        let w = measure pieces in
        let space =
          if spaced && not (List.is_empty line) then
            [ space_after (List.rev line) pieces ]
          else []
        in
        let wide = line_width +. measure space +. w in
        if Float.compare wide within <= 0 then
          (List.rev_append pieces (space @ line), wide, lines)
        else if Float.compare w within <= 0 then
          (List.rev pieces, w, List.rev line :: lines)
        else
          let lines =
            if List.is_empty line then lines else List.rev line :: lines
          in
          cut [] 0. lines (List.concat_map split pieces)
  in
  let line, _, lines = List.fold_left place ([], 0., []) (items inlines) in
  let lines = if List.is_empty line then lines else List.rev line :: lines in
  List.rev_map joined lines

type row = { x : float; middle : float; pieces : piece list }

type t = {
  size : float;
  rows : row list;
  marks : (float * float * string) list;  (** Of lists' items. *)
  bars : (float * float) list;  (** Beside what is quoted. *)
  height : float;
}

let height t = t.height
let leading = 1.45
let between_blocks = 0.6
let quote_indent = 0.9

let make ~within ~size blocks =
  let step = Float.round (size *. leading) in
  let add t (block : Rich.block) =
    let mark =
      match block.kind with
      | Item mark -> Some mark
      | Paragraph | Quote | Code -> None
    in
    let indent =
      match block.kind with
      | Paragraph | Code -> 0.
      | Quote -> size *. quote_indent
      | Item mark -> width ~size mark +. (size *. 0.5)
    in
    let top =
      if List.is_empty t.rows then 0.
      else t.height +. Float.round (size *. between_blocks)
    in
    let lines =
      broken ~within:(Float.max size (within -. indent)) ~size block.inlines
    in
    let rows =
      List.mapi
        (fun i pieces ->
          {
            x = indent;
            middle = top +. (step *. (Float.of_int i +. 0.5));
            pieces;
          })
        lines
    in
    let bottom = top +. (step *. Float.of_int (List.length lines)) in
    {
      t with
      rows = List.rev_append rows t.rows;
      marks =
        (match mark with
        | Some mark -> (0., top +. (step /. 2.), mark) :: t.marks
        | None -> t.marks);
      bars =
        (match block.kind with
        | Quote -> (top, bottom) :: t.bars
        | Paragraph | Code | Item _ -> t.bars);
      height = bottom;
    }
  in
  let t =
    List.fold_left add
      { size; rows = []; marks = []; bars = []; height = 0. }
      blocks
  in
  { t with rows = List.rev t.rows }

let draw_piece ~picture ~color ~bold ~size ~x ~middle piece =
  let w = piece_width ~size piece in
  match piece with
  | Words (style, text) ->
      [
        Drawing.text ~bold:(bold || style.bold) ~face:(face style)
          (if Option.is_some style.link then Drawing.Link else color)
          ~size { x; y = middle } text;
      ]
  | Picture { code; picture = address } -> (
      let top = Float.round (middle -. (w /. 2.)) in
      let frame : Drawing.rect =
        { left = x; top; right = x +. w; bottom = top +. w }
      in
      match picture address with
      | Some p -> [ Drawing.picture p (Drawing.fitted p frame) ]
      | None -> [ Drawing.text ~within:w color ~size { x; y = middle } code ])

let draw t ~picture ~color ~muted ~left ~top ~on_link =
  let { size; rows; marks; bars; height = _ } = t in
  let draw_row { x; middle; pieces } =
    let middle = top +. middle in
    let _, drawn =
      List.fold_left
        (fun (x, drawn) piece ->
          let next = x +. piece_width ~size piece in
          let shapes =
            draw_piece ~picture ~color ~bold:false ~size ~x ~middle piece
          in
          let area =
            match piece with
            | Words ({ link = Some address; _ }, _) ->
                [
                  Drawing.area
                    {
                      left = x;
                      top = middle -. (size *. leading /. 2.);
                      right = next;
                      bottom = middle +. (size *. leading /. 2.);
                    }
                    (on_link address);
                ]
            | Words ({ link = None; _ }, _) | Picture _ -> []
          in
          (next, List.rev_append (shapes @ area) drawn))
        (left +. x, [])
        pieces
    in
    List.rev drawn
  in
  List.map
    (fun (x, middle, mark) ->
      Drawing.text muted ~size { x = left +. x; y = top +. middle } mark)
    marks
  @ List.map
      (fun (from, upto) ->
        Drawing.fill muted
          (Drawing.rounded
             {
               left;
               top = top +. from;
               right = left +. Float.max 1. (Float.round (size /. 5.));
               bottom = top +. upto;
             }))
      bars
  @ List.concat_map draw_row rows

let line ~picture ?(bold = false) ~color ~size ~within ~left ~middle inlines =
  let pieces =
    List.concat_map
      (function
        | Rich.Text (style, text) ->
            [
              Words ({ style with bold = bold || style.bold; link = None }, text);
            ]
        | Emoji emoji -> [ Picture emoji ]
        | Break -> [])
      inlines
  in
  let rec go x drawn = function
    | [] -> (x -. left, List.concat (List.rev drawn))
    | piece :: rest -> (
        let room = left +. within -. x in
        let w = piece_width ~size piece in
        if Float.compare w room <= 0 then
          go (x +. w)
            (draw_piece ~picture ~color ~bold ~size ~x ~middle piece :: drawn)
            rest
        else
          match piece with
          | Words (style, text) when Float.compare room size > 0 ->
              let cut =
                Drawing.text ~bold:style.bold ~face:(face style) ~within:room
                  color ~size { x; y = middle } text
              in
              (within, List.concat (List.rev ([ cut ] :: drawn)))
          | Words _ | Picture _ -> (x -. left, List.concat (List.rev drawn)))
  in
  go left [] pieces

(* A plain text's lines, each in the middle. *)
let centred t ~color ~center ~top =
  List.map
    (fun { middle; pieces; x = _ } ->
      let said =
        List.map (function Words (_, text) -> text | Picture _ -> "") pieces
      in
      Drawing.text ~align:Center color ~size:t.size
        { x = center; y = top +. middle }
        (String.concat "" said))
    t.rows

(* The text's first line of so many pixels, and what is left of it. *)
let first_line ~within ~size text =
  match broken ~within ~size [ Rich.Text (Rich.plain, text) ] with
  | [] -> ("", "")
  | pieces :: _ ->
      let first =
        String.concat ""
          (List.map
             (function Words (_, text) -> text | Picture _ -> "")
             pieces)
      in
      let n = Int.min (String.length first) (String.length text) in
      (first, String.trim (String.sub text n (String.length text - n)))
