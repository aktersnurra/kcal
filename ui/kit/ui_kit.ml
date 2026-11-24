open Vdom

let action_failure control =
  match Ui_action.state control with
  | Failed message ->
      [
        elt "p"
          ~a:[ class_ "action-error"; attr "role" "alert" ]
          [ text message ];
      ]
  | _ -> []

let action_button ?(disabled = false) ?(show_failure = true) ~kind ~label
    ~confirm_label control msg =
  let state = Ui_action.state control in
  let variant =
    match (kind : Ui_action.kind) with
    | Safe -> "primary"
    | Destructive -> "danger"
  in
  let state_class, content, busy =
    match state with
    | Idle | Failed _ -> ("", [ text label ], false)
    | Confirming _ -> (" is-confirming", [ text confirm_label ], false)
    | Pending ->
        ( " is-pending",
          [
            elt "span" ~a:[ class_ "spinner"; attr "aria-hidden" "true" ] [];
            text label;
          ],
          true )
  in
  let button =
    elt "button"
      ~a:
        [
          type_button;
          class_ ("button button-" ^ variant ^ state_class);
          Vdom.disabled (busy || disabled);
          attr "aria-busy" (if busy then "true" else "false");
          onclick (fun _ -> msg);
        ]
      content
  in
  div
    ~a:[ class_ "action" ]
    (button :: (if show_failure then action_failure control else []))

let text_button ~label msg =
  elt "button"
    ~a:[ type_button; class_ "text-button"; onclick (fun _ -> msg) ]
    [ text label ]

let meter ~label ~value ~target ~text:value_text =
  let ratio = if target <= 0. then 0. else value /. target in
  let over = ratio > 1. in
  div
    ~a:[ class_ (if over then "meter is-over" else "meter") ]
    [
      div
        ~a:[ class_ "meter-head" ]
        [
          elt "span" ~a:[ class_ "meter-label" ] [ text label ];
          elt "span" ~a:[ class_ "meter-value" ] [ text value_text ];
        ];
      div
        ~a:
          [
            class_ "meter-track";
            attr "role" "meter";
            attr "aria-label" label;
            attr "aria-valuemin" "0";
            attr "aria-valuemax" (Printf.sprintf "%g" target);
            attr "aria-valuenow" (Printf.sprintf "%g" value);
          ]
        [
          div
            ~a:
              [
                class_ "meter-fill";
                style "--fill"
                  (Printf.sprintf "%.4f" (Float.min 1. (Float.max 0. ratio)));
              ]
            [];
        ];
    ]

let stat ?label ~value ?detail () =
  let part cls =
    Option.map (fun content -> elt "span" ~a:[ class_ cls ] [ text content ])
  in
  div
    ~a:[ class_ "stat" ]
    (List.filter_map Fun.id
       [
         part "stat-label" label;
         part "stat-value" (Some value);
         part "stat-detail" detail;
       ])

let notice ~title ~body =
  div
    ~a:[ class_ "notice" ]
    [
      elt "p" ~a:[ class_ "notice-title" ] [ text title ]; elt "p" [ text body ];
    ]

let failure ~title ~body =
  div
    ~a:[ class_ "notice is-failure"; attr "role" "alert" ]
    [
      elt "p" ~a:[ class_ "notice-title" ] [ text title ]; elt "p" [ text body ];
    ]
