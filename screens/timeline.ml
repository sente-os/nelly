module R = Guitype.Reactive
module App = Guitype.App
module Drawing = Guitype.Drawing
module Canvas = Guitype.Canvas

type made = {
  status : Mastodon.Entity.status option;
  shown : Post_view.shown;
  view : Post_view.t;
}

(* The rows as they are at a size: each with its top. *)
type laid = { rows : (float * Post_view.row * Post_view.t) array; tall : float }

(* Ems. *)
let room_for_nothing = 6.
let nothing_said = { rows = [||]; tall = 0. }

(* The first row whose bottom is under [y]. *)
let first_at laid y =
  let rec go low high =
    if low >= high then low
    else
      let middle = (low + high) / 2 in
      let top, _, view = laid.rows.(middle) in
      if Float.compare (top +. Post_view.height view) y <= 0 then
        go (middle + 1) high
      else go low middle
  in
  go 0 (Array.length laid.rows)

let make ~rows ?(nothing = fun () -> "") ?about ~posts ~pictures ~now ?seen
    ?(on_seen = ignore) ?(on_near_end = ignore) ?(on_focus = ignore) ~on_press
    () =
  let kept : (string, made) Hashtbl.t = Hashtbl.create 64 in
  let kept_at = ref (0., 0.) in
  let is_about key = Option.equal String.equal about (Some key) in
  let current =
    R.create_memo (fun () ->
        List.filter_map
          (fun (row : Post_view.row) ->
            match row.status with
            | None -> Some row
            | Some status ->
                Option.map
                  (fun status -> { row with status = Some status })
                  (Posts.now posts status))
          (rows ()))
  in
  (* A row is laid out again only when it, or the room for it, is another. *)
  let view ~em ~width (row : Post_view.row) =
    let shown : Post_view.shown =
      let large = is_about row.key in
      match row.status with
      | None -> { revealed = false; uncovered = false; large }
      | Some status ->
          let { Posts.revealed; uncovered } = Posts.shown posts status in
          { revealed; uncovered; large }
    in
    match Hashtbl.find_opt kept row.key with
    | Some made
      when Option.equal ( == ) made.status row.status
           && made.shown.revealed = shown.revealed
           && made.shown.uncovered = shown.uncovered ->
        made.view
    | Some _ | None ->
        let view = Post_view.make ~em ~width shown row in
        Hashtbl.replace kept row.key { status = row.status; shown; view };
        view
  in
  let last = ref nothing_said in
  let last_seen = ref None in
  let lay ({ em; width; _ } : Drawing.size) =
    let before_em, before_width = !kept_at in
    if not (Float.equal before_em em && Float.equal before_width width) then (
      Hashtbl.reset kept;
      kept_at := (em, width));
    let tall = ref 0. in
    let rows =
      Array.of_list
        (List.map
           (fun row ->
             let view = view ~em ~width row in
             let top = !tall in
             tall := top +. Post_view.height view;
             (top, row, view))
           (R.get current))
    in
    last := { rows; tall = !tall };
    !last
  in
  let chosen, set_chosen =
    R.create_signal ~equals:(Option.equal String.equal) None
  in
  let focused, set_focused = R.create_signal ~equals:Bool.equal false in
  (* Where a key asked to be, until a post is chosen. *)
  let target, set_target = R.create_signal None in
  let place_of laid key =
    Array.find_opt
      (fun (_, (row : Post_view.row), _) -> String.equal row.key key)
      laid.rows
  in
  let draw (size : Drawing.size) =
    let laid = lay size in
    let seen = size.seen () in
    let screen = Float.max 1. (seen.bottom -. seen.top) in
    R.untrack (fun () ->
        last_seen := Some seen;
        on_seen seen;
        if Float.compare (laid.tall -. seen.bottom) (2. *. screen) < 0 then
          App.fork on_near_end);
    let picture = Pictures.file pictures and now = now () in
    let n = Array.length laid.rows in
    let rec go i drawn =
      if i >= n then drawn
      else
        let top, row, view = laid.rows.(i) in
        if Float.compare top seen.bottom > 0 then drawn
        else
          let chosen =
            R.get focused
            && Option.equal String.equal (R.get chosen) (Some row.key)
          in
          let opens =
            match row.status with
            | Some status ->
                [
                  Drawing.area
                    (Post_view.card view ~size ~top)
                    (Post_view.Open status);
                ]
            | None -> []
          in
          go (i + 1)
            (List.rev_append
               (opens @ Post_view.draw view ~size ~picture ~now ~chosen ~top)
               drawn)
    in
    if n = 0 then
      [
        Drawing.text ~align:Center
          (Drawing.muted ~on:Document Document_text)
          ~size:size.em
          { x = size.width /. 2.; y = size.em *. room_for_nothing /. 2. }
          (nothing ());
      ]
    else List.rev (go (first_at laid seen.top) [])
  in
  let height (size : Drawing.size) =
    match lay size with
    | { rows = [||]; _ } -> room_for_nothing
    | { tall; _ } -> tall /. size.em
  in
  (* Where to be at first, once there is a page as long as that; and then the
     row chosen by a key. *)
  let start = ref true in
  (* Of a row taller than the screen, its beginning. *)
  let row_rect (size : Drawing.size) (top, _, view) : Drawing.rect =
    let tall = Post_view.height view in
    let tall =
      match !last_seen with
      | Some (seen : Drawing.rect) -> Float.min tall (seen.bottom -. seen.top)
      | None -> tall
    in
    { left = 0.; top; right = size.width; bottom = top +. tall }
  in
  let visible (size : Drawing.size) =
    let laid = lay size in
    match (R.get target, R.get chosen) with
    | (Some _ as target), _ -> target
    | None, Some key -> Option.map (row_rect size) (place_of laid key)
    | None, None when not !start -> None
    | None, None -> (
        match (seen, about) with
        | Some (seen : Drawing.rect), _
          when Float.compare laid.tall seen.bottom >= 0 ->
            start := false;
            Some seen
        | Some _, _ | None, None -> None
        | None, Some key -> Option.map (row_rect size) (place_of laid key))
  in
  let move by =
    start := false;
    let { rows; _ } = !last in
    let n = Array.length rows in
    if n > 0 then
      let at =
        Option.bind
          (R.untrack (fun () -> R.get chosen))
          (fun key ->
            Array.find_index
              (fun (_, (row : Post_view.row), _) -> String.equal row.key key)
              rows)
      in
      let next =
        match at with
        | Some i -> Int.max 0 (Int.min (n - 1) (i + by))
        | None -> 0
      in
      let _, (row : Post_view.row), _ = rows.(next) in
      R.batch (fun () ->
          R.set set_target None;
          R.set set_chosen (Some row.key))
  in
  let scroll_to where =
    start := false;
    Option.iter
      (fun (seen : Drawing.rect) ->
        let screen = seen.bottom -. seen.top in
        let top =
          Float.max 0. (Float.min (where seen screen) (!last.tall -. screen))
        in
        R.set set_target (Some { seen with top; bottom = top +. screen }))
      !last_seen
  in
  let with_chosen (f : Mastodon.Entity.status -> Post_view.press) =
    Option.iter
      (fun key ->
        match place_of !last key with
        | Some (_, { status = Some status; _ }, _) -> on_press (f status)
        | Some (_, { status = None; _ }, _) | None -> ())
      (R.untrack (fun () -> R.get chosen))
  in
  let on_key : Guitype.Key.t -> unit = function
    | Up -> move (-1)
    | Down -> move 1
    | Enter -> with_chosen (fun s -> Open s)
    | Char ('r' | 'R') -> with_chosen (fun s -> Reply s)
    | Char ('b' | 'B') ->
        with_chosen (fun s ->
            if Post_view.can_be_boosted s then Toggle (s, Boost) else Open s)
    | Char ('f' | 'F') -> with_chosen (fun s -> Toggle (s, Favourite))
    | Char ('d' | 'D') -> with_chosen (fun s -> Toggle (s, Bookmark))
    | Page_down | Char ' ' ->
        scroll_to (fun seen screen -> seen.top +. (screen *. 0.9))
    | Page_up -> scroll_to (fun seen screen -> seen.top -. (screen *. 0.9))
    | Home -> scroll_to (fun _ _ -> 0.)
    | End -> scroll_to (fun _ _ -> !last.tall)
    | Char _ | Left | Right | Escape | Backspace | Delete | Command _ -> ()
  in
  Canvas.make ~width:(Const 24.) ~height:(Const height)
    ~grows:(Const Canvas.Wide) ~draw:(Const draw) ~visible:(Const visible)
    ~on_press ~on_key
    ~on_focus:(fun focused ->
      R.set set_focused focused;
      if focused then on_focus ())
    ()
