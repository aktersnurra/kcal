type tag = Remove_item of string | Delete_meal

type phase =
  | Waiting
  | Showing of Ui_meal.meal
  | Deleted of Ui_meal.meal
  | Unavailable of string

type model = {
  phase : phase;
  editing : bool;
  removals : (string * Ui_action.t) list;
  deletion : Ui_action.t;
}

type msg =
  | Host of tag Ui_session.event
  | Toggle_editing
  | Press_remove of string
  | Press_delete
  | Removal_confirmation_expired of string * int
  | Deletion_confirmation_expired of int

type effect_ =
  | Call_tool of tag * string * Yojson.Safe.t
  | Tell_model of string
  | After of int * msg

let confirmation_ms = 4000

let init =
  { phase = Waiting; editing = false; removals = []; deletion = Ui_action.idle }

let removal model id =
  Option.value (List.assoc_opt id model.removals) ~default:Ui_action.idle

let with_removal model id action =
  { model with removals = (id, action) :: List.remove_assoc id model.removals }

let busy model =
  let pending action = Ui_action.state action = Pending in
  pending model.deletion
  || List.exists (fun (_, action) -> pending action) model.removals

let can_remove_items (meal : Ui_meal.meal) = List.length meal.items > 1

let decode_meal json =
  match Ui_meal.decode json with
  | Ok (Meal meal) -> Ok meal
  | Ok Deleted -> Error "the result is a deleted meal, not a meal"
  | Error error -> Error (Ui_decode.error_to_string error)

(* A new meal from the host starts the card over. *)
let show model json =
  match decode_meal json with
  | Ok meal -> { init with phase = Showing meal; editing = model.editing }
  | Error reason -> { model with phase = Unavailable reason }

let press action ~on_call ~on_expiry =
  let action, effect_ = Ui_action.press Destructive action in
  match effect_ with
  | Call -> (action, [ on_call ])
  | Expire_confirmation_later number ->
      (action, [ After (confirmation_ms, on_expiry number) ])
  | Nothing -> (action, [])

let host model (event : tag Ui_session.event) =
  match (event, model.phase) with
  | Tool_result { is_error = true; text; _ }, _ ->
      ({ model with phase = Unavailable text }, [])
  | Tool_result { structured_content = Some json; _ }, _ -> (show model json, [])
  | Tool_result { structured_content = None; _ }, _ ->
      ({ model with phase = Unavailable "The result has no meal." }, [])
  | Tool_cancelled _, Waiting ->
      ({ model with phase = Unavailable "The request was cancelled." }, [])
  | Call_finished (Remove_item id, json), Showing before -> (
      match decode_meal json with
      | Error reason ->
          ( with_removal model id (Ui_action.failed reason (removal model id)),
            [] )
      | Ok after -> (
          let model =
            {
              model with
              phase = Showing after;
              removals = List.remove_assoc id model.removals;
            }
          in
          match
            List.find_opt
              (fun (item : Ui_meal.item) -> String.equal item.id id)
              before.items
          with
          | Some item ->
              ( model,
                [
                  Tell_model
                    (Ui_meal_view.removed_item_context ~before ~item ~after);
                ] )
          | None -> (model, [])))
  | Call_finished (Delete_meal, json), Showing meal -> (
      match Ui_meal.decode json with
      | Ok Deleted ->
          ( {
              model with
              phase = Deleted meal;
              deletion = Ui_action.succeeded model.deletion;
            },
            [ Tell_model (Ui_meal_view.deleted_meal_context meal) ] )
      | _ ->
          ( {
              model with
              deletion =
                Ui_action.failed "The meal may not have been deleted."
                  model.deletion;
            },
            [] ))
  | Call_failed (Remove_item id, message), _ ->
      (with_removal model id (Ui_action.failed message (removal model id)), [])
  | Call_failed (Delete_meal, message), _ ->
      ({ model with deletion = Ui_action.failed message model.deletion }, [])
  | _ -> (model, [])

let update model = function
  | Host event -> host model event
  | Toggle_editing -> ({ model with editing = not model.editing }, [])
  | Press_remove id -> (
      match model.phase with
      | Showing meal
        when can_remove_items meal
             && List.exists
                  (fun (item : Ui_meal.item) -> String.equal item.id id)
                  meal.items
             && not (busy model) ->
          let action, effects =
            press (removal model id)
              ~on_call:
                (Call_tool
                   ( Remove_item id,
                     "delete_meal_item",
                     `Assoc [ ("id", `String id) ] ))
              ~on_expiry:(fun number ->
                Removal_confirmation_expired (id, number))
          in
          (with_removal model id action, effects)
      | _ -> (model, []))
  | Press_delete -> (
      match model.phase with
      | Showing meal when not (busy model) ->
          let deletion, effects =
            press model.deletion
              ~on_call:
                (Call_tool
                   ( Delete_meal,
                     "delete_meal",
                     `Assoc [ ("id", `String meal.id) ] ))
              ~on_expiry:(fun number -> Deletion_confirmation_expired number)
          in
          ({ model with deletion }, effects)
      | _ -> (model, []))
  | Removal_confirmation_expired (id, number) ->
      ( with_removal model id
          (Ui_action.confirmation_expired number (removal model id)),
        [] )
  | Deletion_confirmation_expired number ->
      ( {
          model with
          deletion = Ui_action.confirmation_expired number model.deletion;
        },
        [] )
