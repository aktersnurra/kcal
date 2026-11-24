(** Text for the Today page. *)

val headline : Ui_today.intake -> string
(** ["1100 kcal left"], ["300 kcal over"], ["Target reached"], or without a
    target ["900 kcal eaten"]. *)

val intake_line : Ui_today.intake -> string
(** ["900 of 2000 kcal eaten"], ["Nothing logged today"], or without a target
    ["2 meals logged"]. *)

val window_is_open : now:float -> Ui_today.eating_window -> bool
(** Whether the window is open now, by the browser's clock. *)

val window_line : now:float -> Ui_today.eating_window -> string
(** ["Window open · closes in 9 h"] or ["Fasting · opens in 3 h 20 min"]; once
    that time has passed, ["Window closed"] or ["Window open"]. *)

val trend_line : Ui_today.weight_trend -> string
val target_line : Ui_today.target_weight -> string
val week_line : Ui_today.week -> string
val maintenance_line : Ui_today.implied_maintenance -> string

val parse_weight : string -> (float, string) result
(** Kilograms typed by the user; a decimal comma is accepted. *)

val logged_weight_context : id:string -> weight_kg:float -> string
(** What the model is told after the user logged a weight. *)
