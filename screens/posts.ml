module R = Guitype.Reactive
module Entity = Mastodon.Entity
module Id = Mastodon.Id
module Map = Map.Make (String)

type shown = { revealed : bool; uncovered : bool }
type state = Changed of Entity.status | Deleted

type t = {
  states : state Map.t R.accessor;
  set_states : state Map.t R.setter;
  shown : shown Map.t R.accessor;
  set_shown : shown Map.t R.setter;
}

let make () =
  let states, set_states = R.create_signal Map.empty in
  let shown, set_shown = R.create_signal Map.empty in
  { states; set_states; shown; set_shown }

let key (id : Id.Status.t) = (id :> string)

let now t (s : Entity.status) =
  match Map.find_opt (key s.id) (R.get t.states) with
  | Some (Changed s) -> Some s
  | Some Deleted -> None
  | None -> Some s

let changed t (s : Entity.status) =
  R.update t.set_states (Map.add (key s.id) (Changed s))

let deleted t id = R.update t.set_states (Map.add (key id) Deleted)

let is_marked (s : Entity.status) : Mastodon.Api.mark -> bool = function
  | Boost -> s.boosted
  | Favourite -> s.favourited
  | Bookmark -> s.bookmarked

let toggled (s : Entity.status) (mark : Mastodon.Api.mark) =
  let counted n = if is_marked s mark then Int.max 0 (n - 1) else n + 1 in
  match mark with
  | Boost -> { s with boosted = not s.boosted; boosts = counted s.boosts }
  | Favourite ->
      {
        s with
        favourited = not s.favourited;
        favourites = counted s.favourites;
      }
  | Bookmark -> { s with bookmarked = not s.bookmarked }

let shown t (s : Entity.status) =
  Option.value
    (Map.find_opt (key s.id) (R.get t.shown))
    ~default:{ revealed = false; uncovered = false }

let show t (s : Entity.status) shown =
  R.update t.set_shown (Map.add (key s.id) shown)
