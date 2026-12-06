#!/bin/sh
# spec-gate.sh - the specification gate: the quint-audit lint and a bounded
# quint verify over the vendored family specification set, one module at a
# time. The boundary module runs in two halves, as the verifier's state bound
# is per run.
# Licence: AGPL-3.0-or-later (see LICENSE). Why and usage: README.
set -eu
cd "$(dirname "$0")/.."

# The verifier writes scratch output beside the specifications. Remove it so
# the working copy keeps only the pinned files.
cleanup() {
  rm -rf specs/_apalache-out specs/tmp _apalache-out tmp
}
trap cleanup EXIT

if [ ! -d specs ] || [ -z "$(ls specs/*.qnt 2>/dev/null)" ]; then
  echo "SPEC GATE: the specification set is not present in the working tree" >&2
  echo "SPEC GATE: FAIL - the shipped specification set is absent" >&2
  exit 1
fi

# Each invariant list is the module's full set. Every name must appear as an
# anchored definition exactly once, so a renamed or dropped invariant fails
# the gate instead of shrinking the verified set silently.
anchor() {
  afile="$1"
  shift
  for name in "$@"; do
    acount=0
    while IFS= read -r aline; do
      case "$aline" in
        *"val $name "*) acount=$((acount + 1)) ;;
      esac
    done < "$afile"
    if [ "$acount" -ne 1 ]; then
      echo "SPEC GATE: anchor $name matches $acount definitions in $afile"
      exit 1
    fi
  done
}

# A dropped Apalache connection is a transport failure, not a verdict, so a
# run that reports it is retried once. Any other failure stands.
verify() {
  vfile="$1"
  vbound="$2"
  shift 2
  vattempt=1
  vlog=$(mktemp)
  while :; do
    if quint verify "$vfile" --backend=tlc --max-steps="$vbound" --invariants "$@" >"$vlog" 2>&1; then
      cat "$vlog"
      rm -f "$vlog"
      return 0
    fi
    vdropped=0
    while IFS= read -r vline; do
      case "$vline" in
        *"Connection dropped"*) vdropped=1 ;;
      esac
    done < "$vlog"
    if [ "$vattempt" -ge 2 ] || [ "$vdropped" -ne 1 ]; then
      cat "$vlog" >&2
      rm -f "$vlog"
      return 1
    fi
    vattempt=$((vattempt + 1))
    echo "verify: transport failure, retrying once" >&2
  done
}

run_module() {
  rfile="$1"
  rbound="$2"
  shift 2
  if [ -n "${SPEC_MODULE:-}" ] && [ "$SPEC_MODULE" != "$rfile" ]; then
    return 0
  fi
  echo "spec gate: lint $rfile"
  quint-audit lint --fail-on=warn "specs/$rfile"
  anchor "specs/$rfile" "$@"
  echo "spec gate: verify $rfile (max-steps $rbound)"
  verify "specs/$rfile" "$rbound" "$@"
  echo "spec gate: $rfile pass"
}

run_module value_forms.qnt 2 \
  i_no_null i_no_bare_number i_forms_closed i_hash_single i_hash_class \
  i_shape_class i_class_free i_bigint_text i_unserializable_shape \
  i_variant_tag i_variant_exact i_unit_exact i_unserializable_form \
  i_readable_value_region

run_module integer_text.qnt 2 \
  i_emission_form i_grammar_canonical i_reader_standalone \
  i_reader_wire_form i_reader_member i_writer i_writer_subset i_asymmetry \
  i_no_rewrite i_class_free i_grammar_sign i_grammar_junk i_number_free

run_module trace_structure.qnt 2 \
  i_trace_object i_vars_name i_vars_element i_state_object \
  i_state_covers_vars i_empty_states i_trace_meta i_state_meta \
  i_wire_form_lexemes i_loop i_params_data i_params_reported i_params_shape \
  i_extras i_trace_meta_value i_classed i_pool_shapes i_state_extras_unbounded

run_module reader_refusals.qnt 2 \
  i_duplicate_decoded i_duplicate_before_hash i_duplicate_ignored \
  i_duplicate_fields i_depth_bound i_parse_pair_d2 i_precedence_total \
  i_free_exact i_class_allocation i_parse_offset i_decode_path \
  i_decode_offset i_accepted_diagnostics i_one_kind i_outcome_surface \
  i_outcome_keys i_outcome_wrapper i_outcome_envelope i_stage_composition \
  i_corpus_pin

run_module writer_determinism.qnt 2 \
  i_pair_order i_pair_stable i_triple_order i_triple_stable i_entry_order \
  i_entry_stable i_record_insertion i_object_member_order i_integer_bigint \
  i_no_bare_number i_writer_refuses i_writer_gate_refusals \
  i_write_refusal_class i_write_refusal_shape i_write_outcome_wrapper \
  i_write_ok_return i_forms i_carried_regions i_writable_value_region \
  i_nil_absent i_unit_writes_back i_canonical_bytes i_byte_stable

run_module budget.qnt 3 \
  i_calls i_no_default i_entry_point_calls i_stop_named i_bounded \
  i_completed i_stop_wins

run_module boundary.qnt 3 \
  i_record_preserved i_source_order i_structural i_text_before_structural \
  i_non_decimal_member i_null i_hash_overlap i_value_form_inside

run_module boundary.qnt 3 \
  i_missing_key i_extra_key i_refusal_payload i_refusal_rows i_type_blind \
  i_consumer_owns i_ambiguous_record

echo "SPEC GATE: pass"
echo "== END OF SPEC GATE =="
