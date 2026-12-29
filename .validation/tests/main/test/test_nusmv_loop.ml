open! Base
open Hardcaml_formal_verification

let state n x =
  [ Printf.sprintf "  -> State: 1.%i <-" n; Printf.sprintf "    x = 0ud2_%i" x ]
;;

let loop = [ "  -- Loop starts here" ]

let parse trace =
  [ [ "-- specification  F bool(x)  is false"
    ; "-- as demonstrated by the following execution sequence"
    ; "Trace Description: LTL Counterexample "
    ; "Trace Type: Counterexample "
    ]
  ; List.concat trace
  ]
  |> List.concat
  |> Nusmv.Output_parser.parse
  |> List.iter ~f:(fun (result : Nusmv.Proof_result.t) ->
    Stdio.print_s [%sexp (result : Nusmv.Proof_result.t)])
;;

let%expect_test "the loop marker is not a state" =
  (* The loop starts at the first state. *)
  parse [ loop; state 1 0; state 2 1; state 3 0 ];
  [%expect
    {| (Exists_counter_example ((states (((x 00)) ((x 01)) ((x 00)))))) |}];
  (* The loop starts at a later state. *)
  parse [ state 1 0; loop; state 2 1; state 3 0 ];
  [%expect
    {| (Exists_counter_example ((states (((x 00)) ((x 01)) ((x 00)))))) |}];
  parse [ state 1 0; state 2 1; loop; state 3 2 ];
  [%expect
    {| (Exists_counter_example ((states (((x 00)) ((x 01)) ((x 10)))))) |}]
;;
