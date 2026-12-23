(* A white card on the panel, as the system's tiles are drawn in Sente's
   apps. *)

module Drawing = Guitype.Drawing

(* Ems, between a card and the next, and the window's edge. *)
let gap = 0.8
let border : Drawing.color = Mixed (Panel, Panel_text, 0.35)
let path em rect = Drawing.rounded ~radius:(Float.round (em /. 2.)) rect

(* Under what is on it. *)
let ground em rect = Drawing.fill Document (path em rect)

(* Over it. *)
let edge ~chosen em rect =
  if chosen then Drawing.stroke Highlight ~width:2. (path em rect)
  else Drawing.stroke border ~width:1. (path em rect)
