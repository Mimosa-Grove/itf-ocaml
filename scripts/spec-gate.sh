#!/usr/bin/env bash
# spec-gate.sh - lint and bounded verification over the shipped Quint set.
# Licence: AGPL-3.0-or-later; see README.md.
set -eu

for file in specs/*.qnt; do
  echo "lint: $file"
  quint-audit lint --fail-on=warn "$file"
done

# The bounded verifier reaches an Apalache JVM over one local port. A dropped
# connection is a transport failure, not a verdict, so a run that reports it is
# retried once. Any other failure stands.
verify() {
  attempt=1
  verifier_log="$(mktemp)"
  while :; do
    if quint verify "$@" >"$verifier_log" 2>&1; then
      cat "$verifier_log"
      rm -f "$verifier_log"
      return 0
    fi
    if [ "$attempt" -ge 2 ] || ! grep -q 'Connection dropped' "$verifier_log"; then
      cat "$verifier_log" >&2
      rm -f "$verifier_log"
      return 1
    fi
    attempt=$((attempt + 1))
    echo "verify: transport failure, retrying once" >&2
  done
}

verify specs/value_forms.qnt --max-steps=2 --invariants \
  i_no_null i_no_bare_number i_forms_closed i_hash_single i_hash_class \
  i_shape_class i_bigint_text_no_class i_variant_tag i_variant_exact \
  i_unit_exact i_unserializable
verify specs/integer_text.qnt --max-steps=2 --invariants \
  i_grammar_canonical i_reader_standalone i_reader_member i_writer \
  i_writer_subset i_asymmetry i_no_rewrite i_class_free i_grammar_sign \
  i_grammar_junk i_shape_forward i_shape_structure i_shape_order i_shape_valid
verify specs/trace_structure.qnt --max-steps=2 --invariants \
  i_trace_object i_vars_name i_vars_element i_state_object i_empty_states \
  i_trace_meta i_state_meta i_loop i_params_data i_params_shape i_extras \
  i_classed i_state_extras_unbounded
verify specs/reader_refusals.qnt --max-steps=2 --invariants \
  i_duplicate_decoded i_duplicate_ignored i_parse_offset i_decode_path \
  i_decode_offset i_accepted_diagnostics i_free_exact i_classed_exact \
  i_free_produced i_one_kind
verify specs/writer_determinism.qnt --max-steps=2 --invariants \
  i_pair_order i_pair_stable i_triple_order i_triple_stable i_entry_order \
  i_entry_stable i_record_insertion i_integer_bigint i_no_bare_number \
  i_writer_refuses i_forms
verify specs/budget.qnt --max-steps=6 --invariants \
  i_calls i_no_default i_stop_named i_bounded i_completed i_stop_wins
verify specs/boundary.qnt --max-steps=2 --invariants \
  i_record_preserved i_structural_int i_structural_other i_record_accept \
  i_grammar_class i_member_value_text i_refusal_path i_noncanonical_int \
  i_position_classes i_standalone_noncanonical i_null_value i_refusal_payload
verify specs/boundary.qnt --max-steps=2 --invariants \
  i_variant_narrow i_hash_overlap i_standalone_non_decimal i_value_form_inside \
  i_unit_position i_valid_shape i_missing_key i_extra_key i_null_inside \
  i_stated_positions i_no_new_class

echo "SPEC GATE: pass"
echo "== END OF SPEC GATE =="
