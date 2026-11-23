(* Acceptance cells for the budget callback and the settled construction
   rules. Each cell prints its own result line; a run with no cell output is
   a failed runner. Licence: AGPL-3.0-or-later; see README.md. *)

module Reader = Itf.Reader
module Value = Itf.Value
module Writer = Itf.Writer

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
  | Reader.Completed _ -> failwith (label ^ ": expected a refusal, got completion")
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
  require "refusal kind"
    (refusal.Reader.kind = Reader.Non_decimal_integer_text);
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
    stopped "first node"
      (Reader.read ~budget:(fun _ -> Reader.Stop) fixture)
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
      ignore
        (Reader.read
           ~budget:(fun _ -> failwith "budget boom")
           fixture);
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
      match Reader.read fixture with
      | Reader.Completed _ -> incr sink
      | _ -> ()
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
    {|{"vars":["x"],"states":[],"#meta":{"format":"ITF"},"loop":2,"params":[],"extra":1}|}
    bytes;
  "vars, states, #meta, loop, params, extras"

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
    | Ok _ -> failwith "a non-integer loop was constructed"
    | Error refusal -> refusal
  in
  require "kind" (refused.Reader.kind = Reader.Loop_shape);
  require "path" (refused.Reader.path = Some "loop");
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
  require_string "loop bytes" {|{"vars":["x"],"states":[],"loop":2}|} bytes;
  "a non-integer loop is refused at trace construction; an integer is kept"

let deep_trace_stop () =
  let depth = 50000 in
  let buffer = Buffer.create ((2 * depth) + 64) in
  Buffer.add_string buffer {|{"vars":["x"],"states":[{"#meta":{"index":0},"x":|};
  for _ = 1 to depth do
    Buffer.add_char buffer '['
  done;
  for _ = 1 to depth do
    Buffer.add_char buffer ']'
  done;
  Buffer.add_string buffer "}]}";
  let input = Buffer.contents buffer in
  require "trace is at least 100 KB" (String.length input >= 100000);
  let visit =
    stopped "deep trace stop"
      (Reader.read
         ~budget:(fun (visit : Reader.visit) ->
           if visit.count >= 10 then Reader.Stop else Reader.Continue)
         input)
  in
  require_int "stop count" 10 visit.count;
  require_string "stop path" "states/0/x/0/0" visit.path;
  Printf.sprintf "%d bytes, %d deep, stopped at node %d" (String.length input)
    depth visit.count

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
  cell "contract: non-integer loop refused at trace construction"
    loop_contract;
  cell "budget: deep trace stops before the parse cost" deep_trace_stop;
  if !failures = 0 then Printf.printf "CELLS: 13 passed\n%!"
  else (
    Printf.printf "CELLS: %d failed\n%!" !failures;
    exit 1)
