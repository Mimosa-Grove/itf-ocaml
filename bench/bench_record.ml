(* Record-validation cost: the allocation-only control against the validated
   record constructor, by field width. Wall time, one cold run discarded, best
   of five with the measured band. Licence: AGPL-3.0-or-later; see README.md. *)

let fields width =
  List.init width (fun index ->
      ("f" ^ string_of_int index, Itf.Value.bool true))

(* The pre-validation record path was one allocation and no scan, so
   [Value.list] over the same values is the allocation-only control. *)

let time_once f =
  let start = Unix.gettimeofday () in
  f ();
  Unix.gettimeofday () -. start

let summarise samples =
  match samples with
  | [] -> invalid_arg "summarise: no samples"
  | cold :: measured ->
      let best = List.fold_left min infinity measured in
      let low = List.fold_left min infinity measured in
      let high = List.fold_left max neg_infinity measured in
      (cold, best, low, high)

let samples f =
  let cold = time_once f in
  let measured = List.init 5 (fun _ -> time_once f) in
  summarise (cold :: measured)

let measure width calls =
  let values = fields width in
  let raw = List.map snd values in
  let allocate () = ignore (Itf.Value.list raw) in
  let validate () =
    match Itf.Value.record values with
    | Ok _ -> ()
    | Error error -> failwith (Itf.Value.kind_name error.kind)
  in
  let allocate_cold, allocate_time, allocate_low, allocate_high =
    samples (fun () ->
        for _ = 1 to calls do
          allocate ()
        done)
  in
  let validate_cold, validate_time, validate_low, validate_high =
    samples (fun () ->
        for _ = 1 to calls do
          validate ()
        done)
  in
  let per_call seconds = seconds *. 1e9 /. float_of_int calls in
  Printf.printf
    "width=%d calls=%d allocate_ns=%.2f validate_ns=%.2f delta_ns=%.2f\n" width
    calls (per_call allocate_time) (per_call validate_time)
    (per_call validate_time -. per_call allocate_time);
  Printf.printf "allocate_cold_ns=%.2f validate_cold_ns=%.2f\n"
    (per_call allocate_cold) (per_call validate_cold);
  Printf.printf "allocate_band_ns=%.2f..%.2f validate_band_ns=%.2f..%.2f\n"
    (per_call allocate_low) (per_call allocate_high) (per_call validate_low)
    (per_call validate_high)

let self_check () =
  let cold, best, low, high = summarise [ 5.0; 3.0; 1.0; 2.0; 4.0; 6.0 ] in
  if cold <> 5.0 then failwith "the cold sample is not visible";
  if best <> 1.0 then failwith "the best excludes the cold run";
  if low <> 1.0 then failwith "the band low is wrong";
  if high <> 6.0 then failwith "the band high is wrong";
  print_endline "PASS record bench: cold run visible and excluded"

let () =
  if Array.length Sys.argv > 1 && Sys.argv.(1) = "--self-check" then
    self_check ()
  else List.iter (fun width -> measure width 1_000_000) [ 2; 10; 50 ]
