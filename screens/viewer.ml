(* A post's pictures, one at a time and large, with what each is said to
   show. *)

module R = Guitype.Reactive
module Picture_viewer = Guitype.Picture_viewer
module Entity = Mastodon.Entity

type opened = { media : Entity.media list; at : int }

let make (session : Session.t) { media; at } ~on_close =
  let at, set_at = R.create_signal ~equals:Int.equal at in
  let file = Pictures.file session.pictures in
  let pictures () =
    List.map
      (fun (m : Entity.media) : Picture_viewer.picture ->
        {
          files =
            List.filter_map Fun.id [ file m.url; Option.bind m.preview file ];
          shape = m.shape;
          width = m.width;
          description = Option.value m.description ~default:"";
        })
      media
  in
  Picture_viewer.make ~pictures:(Derived pictures) ~at ~on_turn:(R.set set_at)
    ~on_dismiss:on_close ()
