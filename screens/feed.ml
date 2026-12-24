module R = Guitype.Reactive
module App = Guitype.App
module Api = Mastodon.Api
module Keys = Set.Make (String)

type state = Loading | Ready | Failed of string

type 'a content = {
  items : 'a list;
  newer : 'a list;  (** Waiting. *)
  gap : 'a Api.page_call option option;
      (** Where others are missing between [newer] and [items]: what comes after
          [newer], which then takes the place of all there is. *)
  older : 'a Api.page_call option;
  state : state;
}

type 'a t = {
  key : 'a -> string;
  ask : 'a Api.page_call -> ('a Api.page, Client.error) result;
  first : 'a Api.page_call;
  content : 'a content R.accessor;
  set : 'a content R.setter;
  mutable turn : int;
      (** Of the last reload: an answer to one before is late. *)
  mutable seen : Guitype.Drawing.rect option;
}

let make ~key ~ask first =
  let content, set =
    R.create_signal
      { items = []; newer = []; gap = None; older = None; state = Loading }
  in
  { key; ask; first; content; set; turn = 0; seen = None }

let items t = (R.get t.content).items
let state t = (R.get t.content).state
let waiting t = List.length (R.get t.content).newer
let now t = R.untrack (fun () -> R.get t.content)
let seen t = t.seen
let saw t rect = t.seen <- Some rect

let without t known items =
  let keys = Keys.of_list (List.map t.key known) in
  List.filter (fun item -> not (Keys.mem (t.key item) keys)) items

let fork f = R.detach (fun () -> App.fork f)

let reload t =
  t.turn <- t.turn + 1;
  let turn = t.turn in
  R.set t.set { (now t) with state = Loading };
  fork (fun () ->
      let answer = t.ask t.first in
      if turn = t.turn then
        match answer with
        | Ok { items; older } ->
            t.seen <- None;
            R.set t.set { items; newer = []; gap = None; older; state = Ready }
        | Error e ->
            R.set t.set
              { (now t) with state = Failed (Client.error_to_string e) })

let catch_up t =
  let { items; state; _ } = now t in
  match (items, state) with
  | [], Loading when t.turn > 0 -> ()
  | [], (Loading | Ready | Failed _) -> reload t
  | _ :: _, _ ->
      let turn = t.turn in
      fork (fun () ->
          match t.ask t.first with
          | Error e ->
              Logging.warn (fun m ->
                  m "could not catch up: %s" (Client.error_to_string e))
          | Ok { items = newest; older } ->
              if turn = t.turn then
                let content = now t in
                let fresh = without t content.items newest in
                let reaches = List.compare_lengths fresh newest < 0 in
                let gap =
                  if reaches || List.is_empty newest then None else Some older
                in
                R.set t.set { content with newer = fresh; gap })

let arrive t item =
  let content = now t in
  match without t (content.newer @ content.items) [ item ] with
  | [] -> ()
  | fresh -> R.set t.set { content with newer = fresh @ content.newer }

let show_waiting t =
  t.seen <- None;
  R.update t.set (fun content ->
      match content.gap with
      | Some older ->
          { content with items = content.newer; newer = []; gap = None; older }
      | None ->
          { content with items = content.newer @ content.items; newer = [] })

let ask_older t =
  let content = now t in
  match (content.older, content.state) with
  | Some call, (Ready | Failed _) ->
      let turn = t.turn in
      R.set t.set { content with state = Loading };
      fork (fun () ->
          let answer = t.ask call in
          if turn = t.turn then
            let content = now t in
            match answer with
            | Ok { items; older } ->
                R.set t.set
                  {
                    content with
                    items =
                      content.items
                      @ without t (content.newer @ content.items) items;
                    older;
                    state = Ready;
                  }
            | Error e ->
                R.set t.set
                  { content with state = Failed (Client.error_to_string e) })
  | None, _ | _, Loading -> ()

let older t =
  match (now t).state with Ready -> ask_older t | Loading | Failed _ -> ()

let retry t =
  match now t with
  | { items = []; _ } | { older = None; _ } -> reload t
  | { items = _ :: _; older = Some _; _ } -> ask_older t
