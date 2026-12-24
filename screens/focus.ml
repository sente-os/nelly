(* The keyboard, for a view made now: it is in its window only once this
   handler is done. *)

module App = Guitype.App
module R = Guitype.Reactive

let later view =
  R.detach (fun () ->
      App.fork (fun () ->
          Eio.Fiber.yield ();
          Guitype.View.focus view))
