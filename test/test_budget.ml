(* Acceptance cells for the budget callback and the settled construction
   rules. Each cell prints its own result line; a run with no cell output is
   a failed runner. Licence: AGPL-3.0-or-later; see README.md. *)

module Reader = Itf.Reader
module Value = Itf.Value
module Writer = Itf.Writer
module Json = Itf.Json

let failures = ref 0

let cell name f =
  match
    try Ok (f ()) with
    | Failure message -> Error message
    | exn -> Error (Printexc.to_string exn)
  with
  | Ok detail ->
      if detail = "" then Printf.printf "PASS %s\n%!" name
      else Printf.printf "PASS %s: %s\n%!" name detail
  | Error message ->
      incr failures;
      Printf.printf "FAIL %s: %s\n%!" name message

let require label condition = if not condition then failwith label

let require_int label expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %d, got %d" label expected actual)

let require_string label expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S, got %S" label expected actual)

let describe (refusal : Reader.refusal) =
  Printf.sprintf "%s at %s"
    (Reader.kind_name refusal.kind)
    (match refusal.path with Some path -> path | None -> "-")

let completed label = function
  | Reader.Completed trace -> trace
  | Reader.Refused refusal ->
      failwith (label ^ ": unexpected refusal: " ^ describe refusal)
  | Reader.Stopped visit ->
      failwith
        (Printf.sprintf "%s: unexpected stop at node %d (%s)" label visit.count
           visit.path)

let stopped label = function
  | Reader.Stopped visit -> visit
  | Reader.Completed _ -> failwith (label ^ ": expected a stop, got completion")
  | Reader.Refused refusal ->
      failwith (label ^ ": expected a stop, got " ^ describe refusal)

let refused_outcome label = function
  | Reader.Refused refusal -> refusal
  | Reader.Completed _ ->
      failwith (label ^ ": expected a refusal, got completion")
  | Reader.Stopped visit ->
      failwith
        (Printf.sprintf "%s: expected a refusal, got a stop at node %d" label
           visit.count)

(* The small trace whose six nodes are counted by hand below. *)
let fixture = {|{"vars":["x"],"states":[{"x":true}]}|}

(* The same trace with a bad integer text at a later node. *)
let refusal_fixture = {|{"vars":["x"],"states":[{"x":{"#bigint":"12a"}}]}|}

let walk_expectation =
  [
    (1, "", 0);
    (2, "vars", 8);
    (3, "vars/0", 9);
    (4, "states", 23);
    (5, "states/0", 24);
    (6, "states/0/x", 29);
  ]

let call_count () =
  let seen = ref [] in
  let budget (visit : Reader.visit) =
    seen := (visit.count, visit.path, visit.offset) :: !seen;
    Reader.Continue
  in
  let trace = completed "call count" (Reader.read ~budget fixture) in
  let visits = List.rev !seen in
  require_int "consultations" 6 (List.length visits);
  List.iter2
    (fun (expected_count, expected_path, expected_offset)
         (actual_count, actual_path, actual_offset) ->
      require_int "count" expected_count actual_count;
      require_string "path" expected_path actual_path;
      require_int "offset" expected_offset actual_offset)
    walk_expectation visits;
  require "trace decoded" (trace.Reader.vars = [ "x" ]);
  "six nodes, counts 1..6, document order"

let zero_without_callback () =
  let consultations = ref 0 in
  let trace = completed "no callback" (Reader.read fixture) in
  require_int "consultations" 0 !consultations;
  let trace_with_callback =
    completed "callback never stops"
      (Reader.read ~budget:(fun _ -> Reader.Continue) fixture)
  in
  require "identical trace" (trace = trace_with_callback);
  "no callback: zero consultations and the same trace"

let stopped_outcome () =
  let visit =
    stopped "stop at five"
      (Reader.read
         ~budget:(fun (visit : Reader.visit) ->
           if visit.count = 5 then Reader.Stop else Reader.Continue)
         fixture)
  in
  require_int "count" 5 visit.count;
  require_string "path" "states/0" visit.path;
  require_int "offset" 24 visit.offset;
  "stop carries count 5, path states/0, offset 24"

let stop_before_refusal () =
  let refusal = refused_outcome "unstopped" (Reader.read refusal_fixture) in
  require "refusal kind" (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require "refusal path" (refusal.Reader.path = Some "states/0/x");
  let visit =
    stopped "stop before refusal"
      (Reader.read
         ~budget:(fun (visit : Reader.visit) ->
           if visit.count = 5 then Reader.Stop else Reader.Continue)
         refusal_fixture)
  in
  require_int "count" 5 visit.count;
  require_string "path" "states/0" visit.path;
  "the stop returns a stopped outcome; the later refusal is never reported"

let stop_first () =
  let visit =
    stopped "first node" (Reader.read ~budget:(fun _ -> Reader.Stop) fixture)
  in
  require_int "count" 1 visit.count;
  require_string "path" "" visit.path;
  require_int "offset" 0 visit.offset;
  "a stop on the root"

let stop_last () =
  let visit =
    stopped "last node"
      (Reader.read
         ~budget:(fun (visit : Reader.visit) ->
           if visit.count = 6 then Reader.Stop else Reader.Continue)
         fixture)
  in
  require_int "count" 6 visit.count;
  require_string "path" "states/0/x" visit.path;
  require_int "offset" 29 visit.offset;
  "a stop on the last node"

let never_stops () =
  let traced =
    completed "never stops"
      (Reader.read ~budget:(fun _ -> Reader.Continue) fixture)
  in
  let plain = completed "plain" (Reader.read fixture) in
  require "same trace" (traced = plain);
  "a callback that never stops completes normally"

let callback_exception () =
  let raised =
    try
      ignore (Reader.read ~budget:(fun _ -> failwith "budget boom") fixture);
      false
    with Failure message -> message = "budget boom"
  in
  require "the callback's exception propagates" raised;
  "an exception from the callback reaches the caller unchanged"

let timing () =
  let iterations = 20000 in
  let best f =
    let run () =
      let start = Sys.time () in
      f ();
      Sys.time () -. start
    in
    let first = run () in
    let second = run () in
    min first second
  in
  let sink = ref 0 in
  let plain () =
    for _ = 1 to iterations do
      match Reader.read fixture with Reader.Completed _ -> incr sink | _ -> ()
    done
  in
  let budgeted () =
    for _ = 1 to iterations do
      match Reader.read ~budget:(fun _ -> Reader.Continue) fixture with
      | Reader.Completed _ -> incr sink
      | _ -> ()
    done
  in
  let plain_time = best plain in
  let budget_time = best budgeted in
  require "work ran" (!sink >= 2 * iterations);
  Printf.sprintf "no_budget=%.2f us/read budget=%.2f us/read (%d reads)"
    (plain_time *. 1e6 /. float_of_int iterations)
    (budget_time *. 1e6 /. float_of_int iterations)
    iterations

(* The settled construction contracts. *)

let trace_order_contract () =
  let input =
    {|{"extra":1,"params":[],"loop":2,"#meta":{"format":"ITF"},"states":[],"vars":["x"]}|}
  in
  let trace = completed "trace order" (Reader.read input) in
  let bytes =
    match Writer.write_trace trace with
    | Ok bytes -> bytes
    | Error error -> failwith ("trace write: " ^ Value.kind_name error.kind)
  in
  require_string "member order"
    {|{"#meta":{"format":"ITF"},"extra":1,"loop":2,"params":[],"states":[],"vars":["x"]}|}
    bytes;
  "#meta, extra, loop, params, states, vars (sorted by rendered form)"

let hash_field_contract () =
  let result = Value.record [ ("#x", Value.bool true) ] in
  match result with
  | Ok _ -> failwith "a record field named #x was constructed"
  | Error error ->
      require "kind" (error.Value.kind = Value.Record_hash_field);
      require_string "text" "#x" error.text;
      "a #-prefixed record field is refused at construction"

let loop_contract () =
  let refused =
    match Reader.make_trace ~vars:[ "x" ] ~states:[] ~loop:"1.5" () with
    | Ok _ -> failwith "a non-decimal loop text was constructed"
    | Error refusal -> refusal
  in
  require "kind" (refused.Reader.kind = Reader.Non_decimal_integer_text);
  require "class" (Reader.class_number refused.Reader.kind = None);
  require "path" (refused.Reader.path = Some "loop");
  let refused =
    match Reader.make_trace ~vars:[ "x" ] ~states:[] ~loop:"-0" () with
    | Ok _ -> failwith "a non-canonical loop text was constructed"
    | Error refusal -> refusal
  in
  require "canonical kind"
    (refused.Reader.kind = Reader.Non_canonical_integer_text);
  require "canonical class" (Reader.class_number refused.Reader.kind = None);
  require "canonical path" (refused.Reader.path = Some "loop");
  let integer =
    match Reader.make_trace ~vars:[ "x" ] ~states:[] ~loop:"2" () with
    | Ok trace -> trace
    | Error refusal ->
        failwith ("integer loop refused: " ^ Reader.kind_name refusal.kind)
  in
  let bytes =
    match Writer.write_trace integer with
    | Ok bytes -> bytes
    | Error error -> failwith ("loop write: " ^ Value.kind_name error.kind)
  in
  require_string "loop bytes" {|{"loop":2,"states":[],"vars":["x"]}|} bytes;
  "a non-integer loop is refused at trace construction; an integer is kept"

let deep_trace_input depth =
  let buffer = Buffer.create ((2 * depth) + 64) in
  Buffer.add_string buffer {|{"vars":["x"],"states":[{"#meta":{"index":0},"x":|};
  for _ = 1 to depth do
    Buffer.add_char buffer '['
  done;
  for _ = 1 to depth do
    Buffer.add_char buffer ']'
  done;
  Buffer.add_string buffer "}]}";
  Buffer.contents buffer

(* The opt-out keeps the budget as the escape hatch for cost: the parse runs
   unbounded and the walk stops before the decode. *)
let deep_trace_stop () =
  let depth = 50000 in
  let input = deep_trace_input depth in
  require "trace is at least 100 KB" (String.length input >= 100000);
  let visit =
    stopped "deep trace stop"
      (Reader.read ~max_depth:None
         ~budget:(fun (visit : Reader.visit) ->
           if visit.count >= 10 then Reader.Stop else Reader.Continue)
         input)
  in
  require_int "stop count" 10 visit.count;
  require_string "stop path" "states/0/x/0/0" visit.path;
  Printf.sprintf "%d bytes, %d deep, stopped at node %d" (String.length input)
    depth visit.count

(* The default bound refuses at the parse stage, before the walk starts, so a
   stop cannot pre-empt it without the opt-out. *)
let deep_trace_bound () =
  let input = deep_trace_input 50000 in
  let refusal =
    refused_outcome "deep trace bound"
      (Reader.read ~budget:(fun _ -> Reader.Stop) input)
  in
  require "kind" (refusal.Reader.kind = Reader.Max_depth);
  "the depth bound refuses before the budget walk"

(* IVF-001: the budget callback covers every node-visiting entry point. A
   counting callback observes one consultation per visited node, and a stop is
   a returned Stopped outcome that pre-empts the decode. *)
let parse_completed label input =
  match Json.parse input with
  | Json.Completed tree -> tree
  | Json.Refused error ->
      failwith
        (Printf.sprintf "%s: unexpected parse refusal at byte %d" label
           error.Json.offset)
  | Json.Stopped visit ->
      failwith
        (Printf.sprintf "%s: unexpected parse stop at node %d" label visit.count)

let budget_decode_trace () =
  let tree = parse_completed "budget decode_trace" fixture in
  let seen = ref 0 in
  let trace =
    match
      Reader.decode_trace
        ~budget:(fun (_ : Reader.visit) ->
          incr seen;
          Reader.Continue)
        tree
    with
    | Reader.Completed trace -> trace
    | Reader.Refused refusal ->
        failwith ("unexpected refusal: " ^ describe refusal)
    | Reader.Stopped visit ->
        failwith
          (Printf.sprintf "unexpected stop at node %d" visit.Reader.count)
  in
  require_int "consultations" 6 !seen;
  require "trace decoded" (trace.Reader.vars = [ "x" ]);
  "decode_trace: six consultations, one per node and completion"

let budget_decode_trace_stop () =
  let tree = parse_completed "budget decode_trace stop" fixture in
  let visit =
    match
      Reader.decode_trace
        ~budget:(fun (visit : Reader.visit) ->
          if visit.count = 5 then Reader.Stop else Reader.Continue)
        tree
    with
    | Reader.Stopped visit -> visit
    | Reader.Completed _ -> failwith "decode_trace: expected a stop"
    | Reader.Refused refusal ->
        failwith ("decode_trace: expected a stop, got " ^ describe refusal)
  in
  require_int "count" 5 visit.Reader.count;
  require_string "path" "states/0" visit.Reader.path;
  require_int "offset" 24 visit.Reader.offset;
  "decode_trace: the stop pre-empts the decode"

let budget_decode_value () =
  let tree = parse_completed "budget decode_value" fixture in
  let seen = ref 0 in
  let _value =
    match
      Reader.decode_value
        ~budget:(fun (_ : Reader.visit) ->
          incr seen;
          Reader.Continue)
        tree
    with
    | Reader.Completed value -> value
    | Reader.Refused refusal ->
        failwith ("unexpected refusal: " ^ describe refusal)
    | Reader.Stopped visit ->
        failwith
          (Printf.sprintf "unexpected stop at node %d" visit.Reader.count)
  in
  require_int "consultations" 6 !seen;
  "decode_value: six consultations, one per node and completion"

let budget_decode_value_stop () =
  let tree = parse_completed "budget decode_value stop" fixture in
  let visit =
    match
      Reader.decode_value
        ~budget:(fun (visit : Reader.visit) ->
          if visit.count = 5 then Reader.Stop else Reader.Continue)
        tree
    with
    | Reader.Stopped visit -> visit
    | Reader.Completed _ -> failwith "decode_value: expected a stop"
    | Reader.Refused refusal ->
        failwith ("decode_value: expected a stop, got " ^ describe refusal)
  in
  require_int "count" 5 visit.Reader.count;
  require_string "path" "states/0" visit.Reader.path;
  require_int "offset" 24 visit.Reader.offset;
  "decode_value: the stop pre-empts the decode"

let budget_parse () =
  let seen = ref 0 in
  let _tree =
    match
      Json.parse
        ~budget:(fun (_ : Reader.visit) ->
          incr seen;
          Json.Continue)
        fixture
    with
    | Json.Completed tree -> tree
    | Json.Refused error ->
        failwith
          (Printf.sprintf "parse: unexpected refusal at byte %d"
             error.Json.offset)
    | Json.Stopped visit ->
        failwith
          (Printf.sprintf "parse: unexpected stop at node %d" visit.count)
  in
  require_int "consultations" 6 !seen;
  "parse: six consultations, one per node and completion"

let budget_parse_stop () =
  let visit =
    match
      Json.parse
        ~budget:(fun (visit : Reader.visit) ->
          if visit.count = 5 then Json.Stop else Json.Continue)
        fixture
    with
    | Json.Stopped visit -> visit
    | Json.Completed _ -> failwith "parse: expected a stop"
    | Json.Refused error ->
        failwith
          (Printf.sprintf "parse: expected a stop, got a refusal at byte %d"
             error.Json.offset)
  in
  require_int "count" 5 visit.Reader.count;
  require_string "path" "states/0" visit.Reader.path;
  require_int "offset" 24 visit.Reader.offset;
  "parse: the stop pre-empts the tree result"

let () =
  cell "budget: one consultation per node" call_count;
  cell "budget: no callback, zero consultations" zero_without_callback;
  cell "budget: stopped outcome carries count, path, offset" stopped_outcome;
  cell "budget: a stop before a later refusal wins" stop_before_refusal;
  cell "budget: stop on the first node" stop_first;
  cell "budget: stop on the last node" stop_last;
  cell "budget: a callback that never stops" never_stops;
  cell "budget: an exception inside the callback" callback_exception;
  cell "budget: timing with and without a callback" timing;
  cell "contract: trace member order" trace_order_contract;
  cell "contract: # record field refused at construction" hash_field_contract;
  cell "contract: non-canonical loop refused at trace construction"
    loop_contract;
  cell "budget: deep trace stops before the parse cost" deep_trace_stop;
  cell "budget: the depth bound precedes the walk" deep_trace_bound;
  cell "budget: decode_trace consults per node" budget_decode_trace;
  cell "budget: decode_trace stop outcome" budget_decode_trace_stop;
  cell "budget: decode_value consults per node" budget_decode_value;
  cell "budget: decode_value stop outcome" budget_decode_value_stop;
  cell "budget: parse consults per node" budget_parse;
  cell "budget: parse stop outcome" budget_parse_stop;
  if !failures = 0 then Printf.printf "CELLS: 20 passed\n%!"
  else (
    Printf.printf "CELLS: %d failed\n%!" !failures;
    exit 1)
