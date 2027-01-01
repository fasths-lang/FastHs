"""Join actual type-check, IR, solver, and mutation evidence. No self-awarded coverage."""
from collections import Counter, defaultdict
import hashlib
import re
import os
import shutil
import subprocess
import tempfile

from inventory import CORE_RUNTIME_FILES, MIR_PASSES, scan_workspace
from proof import require

# Each entry denotes one selected invariant, not a proof for arbitrary MIR.
PASS_PROPERTIES = {
    "Fhs.MirAlgebra": {
        "recurrence": "affine_matrix_squaring_exact",
        "doubling": "doubling_odd_step_exact",
        "periodic": "countdown_period_sum_inductive_step",
        "affine": "rangeSum_whole_inductive_step",
    },
    "Fhs.MirBounds": {"range": "interval_add_sound", "bounds": "inBounds_forward_sound"},
    "Fhs.MirMemory": {
        "regions": "empty_scope_capacity_and_depth",
        "escape": "read_only_call_preserves_cell",
        "stack": "stack_promotion_respects_frame_budget",
        "reuse": "reuse_after_last_use",
        "update": "skip_unchanged_field",
        "tags": "tag_narrowing_i8_lossless",
    },
    "Fhs.MirDemand": {"demand": "return_projection"},
    "Fhs.MirOpt": {
        "const": "constant_arguments_at_all_call_sites",
        "sccp": "join_reachable_facts",
        "sroa": "project_immutable_snapshot",
        "cse": "cse_unchanged_operands",
        "gvn": "dominating_expression_at_join",
        "inline": "inline_capture_free_leaf",
        "sink": "sink_total_single_use",
        "dce": "dead_total_store_preserves_live_result",
        "ssa": "ssa_diamond_predecessor",
        "licm": "invariant_accumulator_step",
        "mask": "mask_selectInt_equiv_branch",
        "loops": "strip_mined_loop_partition",
    },
    "Fhs.MirFunctions": {"merge": "merge_alpha_equivalent_leaf", "mutual": "mutual_simultaneous_swap_exact"},
}

# Each obligation must have a successful direct solver record.
DEMAND_PROPERTIES = {
    ("Fhs.MirDemand", name, kind)
    for kind, names in {
        "unbounded": ("return_projection", "input_projection", "total_branch", "private_patch",
                      "direct_destination", "packed_capacity", "profile_profit_only", "flag_layout"),
        "inductive": ("fusion_lockstep", "list_lockstep"),
        "translation_validation": ("TV_demand_observe", "TV_demand_first", "TV_demand_changed",
                                  "TV_demand_shared", "TV_demand_both", "TV_demand_packed",
                                  "TV_demand_profile", "packed_observation", "TV_demand_multi",
                                  "TV_demand_mixed", "TV_demand_unwrap", "TV_demand_scan",
                                  "TV_demand_observeTail", "TV_demand_sumBulk", "TV_demand_rejectUpdate"),
        "negative_mutant": ("stale_forward_mutant", "speculate_trap_mutant", "live_alias_mutant",
                            "insufficient_capacity_mutant", "different_bound_mutant",
                            "unpermuted_access_mutant", "different_list_mutant"),
    }.items() for name in names
} | {
    ("Fhs.Util", "ascii_sanitize_identity", "unbounded"),
    ("Fhs.MirMemory", "buffer_path_bound", "unbounded"),
    ("Fhs.MirMemory", "buffer_debt_step", "inductive"),
    ("Fhs.MirMemory", "buffer_discard_debt", "negative_mutant"),
    ("Fhs.MirMemory", "borrowed_prefix_unchanged", "inductive"),
    ("Fhs.MirMemory", "overwrite_stale_prefix", "negative_mutant"),
    ("Fhs.LLVM", "buffer_append_slot", "unbounded"),
    ("Fhs.LLVM", "buffer_cons_slot", "unbounded"),
    ("Fhs.LLVM", "TV_return_linked", "translation_validation"),
    ("Fhs.LLVM", "TV_return_packed", "translation_validation"),
    ("Fhs.LLVM", "reused_linked_slot", "negative_mutant"),
}
RESOURCE_PROPERTIES = {
    ("Main", "io_requires_independent_grant", "unbounded"),
    ("Fhs.MirMemory", "pure_default_no_reservation", "unbounded"),
    ("Fhs.MirMemory", "explicit_budget_dominates_compatibility", "unbounded"),
    ("Fhs.MirMemory", "callee_reservation_closure", "inductive"),
    ("Fhs.MirOpt", "cell_frame_fit", "unbounded"),
    ("Fhs.LLVM", "local_cell_translation", "translation_validation"),
    ("Fhs.LLVM", "missing_cell_write", "negative_mutant"),
}

DEPENDENT_PROPERTIES = {
    *(("Fhs.Dependent",f"field_power_{p}","bounded") for p in (2,3,5,7)),
    *(("Fhs.Dependent",name,"inductive") for name in ("field_pivot","field_congruence")),
    ("Fhs.Dependent","compiled_fields","bounded"),
    ("Fhs.Static","eventual_start","inductive"),
    *(("Fhs.Static",f"eventual_rotate_{period}","unbounded") for period in range(1,33)),
    ("Fhs.Static","compiled_eventual","bounded"),
    *(("Fhs.Dependent", name, "inductive") for name in (
        "ideal_reduce", "ideal_pair", "path_cases", "contract_cycle", "contract_permutation")),
    ("Fhs.Dependent", "ideal_chain", "unbounded"),
    *(("Fhs.Dependent", "compiled_"+name, "bounded") for name in ("ideal","paths","scc")),
    ("Fhs.Parser","lambda_order","inductive"),
    ("Fhs.Parser","compiled_lambda","bounded"),
    ("Fhs.Rename","lambda_alpha","inductive"),
    ("Fhs.Rename","compiled_shadow","bounded"),
    *(("Fhs.Static", name, "inductive") for name in ("lambda_environment","grid_reconstruct",
        "grid_degree","grid_exact","exp_sum","exp_square","period_window")),
    ("Fhs.Static","lambda_delayed","unbounded"),
    *(("Fhs.Static",f"period_select_{period}","unbounded") for period in range(2,33)),
    *(("Fhs.Static","compiled_"+name,"bounded") for name in ("grid","orbits")),
    *(("Fhs.MirAlgebra","zip_"+name,"unbounded") for name in ("wrapping","endpoints","cost","mod_bounds")),
    *(("Fhs.MirAlgebra","zip_"+name,"inductive") for name in (
        "coefficients","gcd","euclid","displacement","finite","bezout","inverse","solution","converse",
        "clip","first","span_clip","intersection","reverse","opposite","reverse_group")),
    ("Fhs.LLVM","zip_reverse_lanes","unbounded"),
    *(("Fhs.Dependent", name, "inductive") for name in (
        "mean_pair","mean_exponent","root_cap","root_search","zero_factor","recursive_join","recursive_rotation")),
    *(("Fhs.Dependent", name, "unbounded") for name in ("mean_domination","root_inverse")),
    *(("Fhs.Dependent", name, "bounded") for name in ("compiled_geometric","compiled_recursive_join")),
    ("Fhs.Syntax","static_arrow","inductive"),
    ("Fhs.Rename","compiled_static_callbacks","bounded"),
    *(("Fhs.Static", name, "inductive") for name in ("closure_saturation","closure_descent",
        "certificate_product","certificate_horner","certificate_binomial","certificate_nonlinear")),
    ("Fhs.Static","certificate_quotient","unbounded"),
    ("Fhs.Static","compiled_certificates","bounded"),
    *(("Fhs.MirAlgebra", "zip_"+name, "unbounded") for name in ("extent","distance")),
    *(("Fhs.MirAlgebra", "zip_"+name, "inductive") for name in ("independent","partition","ragged")),
    *(("Fhs.LLVM", f"zip_lane_{op}", "unbounded") for op in range(7)),
    ("Fhs.LLVM", "zip_span", "unbounded"),
    *(("Fhs.MirAlgebra", f"TV_zip_{fn}_{mode}", "translation_validation")
      for fn in ("plus", "triangle", "combine", "copy", "prefix", "blend", "wedge") for mode in ("affine", "all", "default")),
    *(("Fhs.Dependent", name, "inductive") for name in (
        "quadratic_projection", "box_projection", "power_difference_step", "power_peak_search",
        "inferred_call_obligations")),
    *(("Fhs.Dependent", name, "unbounded") for name in ("quadratic_lattice", "quadratic_necessary")),
    *(("Fhs.Dependent", name, "bounded") for name in ("compiled_polynomial_projection", "compiled_inferred_premises")),
    ("Fhs.Syntax", "constructor_prefix", "inductive"),
    ("Fhs.Syntax", "compiled_higher_heads", "bounded"),
    *(("Fhs.Static", "window_"+name, "inductive") for name in ("shift", "offset", "congruence", "nonlinear")),
    ("Fhs.Static", "compiled_window", "bounded"),
    *(("Fhs.MirAlgebra", "memory_"+name, "inductive") for name in (
        "radix", "carry", "extent_2", "extent_3", "extent_4", "commute", "strip")),
    *(("Fhs.MirAlgebra", "memory_"+name, "unbounded") for name in ("planes", "cache", "dispatch")),
    *(("Fhs.MirAlgebra", f"TV_memory_{fn}_{mode}", "translation_validation")
      for fn in ("sweep", "cube", "tensor", "transposeCopy", "overlap", "neighbor") for mode in ("affine", "all", "default")),
    *(("Fhs.Dependent", name, "inductive") for name in ("interval_horner", "interval_root_cap",
                                                     "integer_peak_identity", "recursive_product_projection")),
    *(("Fhs.Dependent", name, "unbounded") for name in ("interval_partition", "integer_peak_neighbors")),
    *(("Fhs.Dependent", name, "bounded") for name in ("compiled_intervals", "compiled_product_recursion")),
    ("Fhs.Syntax", "constructor_slot_application", "inductive"),
    ("Fhs.Syntax", "compiled_constructor_slots", "bounded"),
    *(("Fhs.Static", "companion_"+name, "inductive") for name in ("step", "square", "forcing")),
    ("Fhs.Static", "compiled_companion", "bounded"),
    ("Fhs.Static", "companion_saturation", "inductive"),
    ("Fhs.Static", "companion_last_base", "unbounded"),
    ("Fhs.MirAlgebra", "tile_span", "unbounded"),
    ("Fhs.MirAlgebra", "tile_empty", "inductive"),
    *(("Fhs.MirAlgebra", f"tile_{law}_{width}", "unbounded") for width in (2,4)
      for law in ("partition", "guard_up", "guard_down")),
    *(("Fhs.MirAlgebra", "tile_fold_"+op, "inductive") for op in ("sum", "product", "xor", "or", "and")),
    *(("Fhs.MirAlgebra", f"TV_rectangle_{fn}_{mode}", "translation_validation")
      for fn in ("grid", "backwards", "carried", "ragged") for mode in ("affine", "all", "default")),
    *(("Fhs.Dependent", name, "unbounded") for name in (
        "weighted_square_cut", "weighted_square_sign", "nested_radix_column", "nested_radix_digits")),
    ("Fhs.Dependent", "power_strict_order", "inductive"),
    *(("Fhs.Dependent", name, "unbounded") for name in ("lift_polynomial_rows", "quotient_translation")),
    *(("Fhs.Dependent", name, "inductive") for name in ("residue_evaluation", "projection_transport")),
    *(("Fhs.Dependent", name, "bounded") for name in ("compiled_residue_ring", "compiled_quotient_shifts",
                                                     "compiled_forward_projection", "compiled_annotation")),
    ("Fhs.Syntax", "kind_slots_injective", "inductive"),
    ("Fhs.Rename", "compiled_swapped_kinds", "bounded"),
    ("Fhs.Static", "compiled_residue_bases", "bounded"),
    ("Fhs.Static", "residue_base_selector", "unbounded"),
    ("Fhs.Static", "stride_induction", "inductive"),
    ("Fhs.Static", "rising_prefix_induction", "inductive"),
    ("Fhs.Static", "prefix_combination", "inductive"),
    ("Fhs.Static", "compiled_prefix_combination", "bounded"),
    ("Fhs.Dependent", "exact_radix_factor", "inductive"),
    ("Fhs.Dependent", "recursive_output_recheck", "inductive"),
    *(("Fhs.Dependent", name, "bounded") for name in (
        "compiled_power_order", "compiled_changing_shape", "compiled_conditional_result", "compiled_nested_radices")),
    ("Fhs.Parser", "compiled_kind_variables", "bounded"),
    ("Fhs.Syntax", "kind_template_injective", "inductive"),
    ("Fhs.Rename", "compiled_composed_template", "bounded"),
    *(("Fhs.Static", name, "inductive") for name in (
        "series_cubic", "series_distribute", "accumulated_base", "poly_subterm_order")),
    ("Fhs.Static", "compiled_cubic_series", "bounded"),
    ("Fhs.Static", "compiled_accumulator", "bounded"),
    ("Fhs.MirBounds", "join_hull", "unbounded"),
    ("Fhs.MirBounds", "join_intersection", "unbounded"),
    ("Fhs.MirBounds", "join_loop_stability", "inductive"),
    ("Fhs.MirBounds", "flow_partition", "unbounded"),
    *(("Fhs.MirBounds", "bits_"+name, "inductive") for name in ("xor", "or", "and")),
    ("rt/list.inc", "bitwise_reverse_region", "unbounded"),
    *(("rt/list.inc", f"bitwise_reduction_{op}", "inductive") for op in (3, 4, 5)),
    ("rt/simd.inc", "ordered_width_choice", "unbounded"),
    *(("rt/simd.inc", "ordered_"+name+"_"+width, "inductive" if name == "interchange_step" else "unbounded")
      for name in ("tile_coverage", "tile_fringe", "tile_unique", "interchange_step") for width in ("4", "16")),
    ("rt/simd.inc", "ordered_tile_coverage", "unbounded"),
    ("rt/simd.inc", "ordered_tile_fringe", "unbounded"),
    ("rt/simd.inc", "ordered_tile_unique", "unbounded"),
    ("rt/simd.inc", "ordered_interchange_step", "inductive"),
    ("Fhs.Dependent", "integer_difference_cuts", "unbounded"),
    ("Fhs.Dependent", "variable_divisor_exists", "unbounded"),
    ("Fhs.Dependent", "variable_divisor_unique", "unbounded"),
    ("Fhs.Dependent", "inferred_local_shape", "inductive"),
    ("Fhs.Dependent", "inferred_callback_shape", "inductive"),
    ("Fhs.Dependent", "compiled_divisor_domain", "bounded"),
    ("Fhs.Dependent", "compiled_integer_cuts", "bounded"),
    ("Fhs.Dependent", "compiled_inferred_recursion", "bounded"),
    ("Fhs.Syntax", "growing_field_depth", "inductive"),
    ("Fhs.Rename", "compiled_growing_fields", "bounded"),
    ("Fhs.Static", "offset_partition", "unbounded"),
    ("Fhs.Static", "offset_descent", "inductive"),
    ("Fhs.Static", "series_successor", "inductive"),
    ("Fhs.Static", "series_square", "inductive"),
    ("Fhs.Static", "series_composition", "inductive"),
    ("Fhs.Static", "compiled_offsets", "bounded"),
    ("Fhs.Static", "compiled_series_identities", "bounded"),
    ("Fhs.Repl", "compiled_series", "bounded"),
    ("Fhs.MirBounds", "chain_composition", "inductive"),
    ("Fhs.MirBounds", "dynamic_endpoint", "unbounded"),
    ("Fhs.MirBounds", "signed_extremum_1", "inductive"),
    ("Fhs.MirBounds", "signed_extremum_2", "inductive"),
    ("Fhs.MirBounds", "matrix_mode_transport", "unbounded"),
    ("Fhs.Dependent", "projected_rows", "inductive"),
    ("Fhs.Dependent", "projected_window", "unbounded"),
    ("Fhs.Dependent", "failed_ordered_equality", "unbounded"),
    ("Fhs.Dependent", "stable_size_arithmetic", "inductive"),
    ("Fhs.Dependent", "compiled_projection", "bounded"),
    ("Fhs.Dependent", "compiled_guard_evidence", "bounded"),
    ("Fhs.Static", "nested_partition", "inductive"),
    ("Fhs.Static", "nested_rank", "inductive"),
    ("Fhs.Static", "invariant_stride", "inductive"),
    ("Fhs.Static", "compiled_nested_patterns", "bounded"),
    ("Fhs.Static", "compiled_strides", "bounded"),
    ("Data.Sized", "append_partition", "unbounded"),
    ("Data.Matrix.Sized", "mulvec_step", "inductive"),
    ("Numeric.Sparse", "transpose_cursor", "inductive"),
    ("Numeric.Sparse", "transpose_prefix", "inductive"),
    ("Fhs.MirBounds", "media_guard_2", "unbounded"),
    ("Fhs.MirBounds", "media_guard_4", "unbounded"),
    ("Fhs.MirBounds", "spmv_guard", "unbounded"),
    ("Fhs.MirBounds", "spmv_signed_span", "unbounded"),
    *(("Fhs.Dependent", f"shape_projections_{mode}", "translation_validation")
      for mode in ("none", "bounds", "all", "default")),
    ("Fhs.Syntax", "recursive_display", "bounded"),
    ("Fhs.Parser", "list_syntax", "bounded"),
    ("Fhs.Rename", "qualified_recursive_fields", "bounded"),
    ("Fhs.Repl", "lexicographic_queries", "bounded"),
    ("Fhs.Static", "certified_mutual_calls", "bounded"),
    ("Fhs.Static", "structural_rank", "inductive"),
    ("Fhs.Static", "lexicographic_cycles", "inductive"),
    ("Fhs.Dependent", "euclidean_interval", "unbounded"),
    ("Fhs.Dependent", "euclidean_constant", "unbounded"),
    ("Fhs.Dependent", "positive_factor", "unbounded"),
    ("Fhs.Dependent", "recursive_local_induction", "inductive"),
    ("Fhs.Dependent", "compiled_euclidean", "bounded"),
    ("Fhs.Dependent", "compiled_recursive_locals", "bounded"),
    ("Main", "structure_erasure_O0", "translation_validation"),
    ("Main", "structure_erasure_O2", "translation_validation"),
    ("Fhs.MirBounds", "checked_adjacent_partition", "unbounded"),
    ("Fhs.MirBounds", "checked_reverse_span", "inductive"),
    ("Fhs.MirBounds", "checked_sum_lanes", "inductive"),
    ("Fhs.MirBounds", "checked_matrix_contract", "unbounded"),
    ("Fhs.Syntax", "payload_display", "bounded"),
    ("Fhs.Parser", "payload_native", "bounded"),
    ("Fhs.Repl", "payload_normalization", "bounded"),
    ("Fhs.Rename", "payload_qualified", "bounded"),
    ("Fhs.Dependent", "payload_injective", "unbounded"),
    ("Fhs.Dependent", "product_substitution", "unbounded"),
    ("Fhs.Dependent", "product_lift", "unbounded"),
    ("Fhs.Dependent", "integer_split", "unbounded"),
    ("Fhs.Dependent", "compiled_products", "bounded"),
    ("Fhs.Dependent", "higher_fresh_indices", "unbounded"),
    ("Fhs.Dependent", "rank_two_calls", "bounded"),
    ("Fhs.Static", "common_descent", "inductive"),
    ("Fhs.Static", "product_partition", "inductive"),
    ("Fhs.Static", "pattern_matrix", "bounded"),
    ("Fhs.Static", "second_descent", "bounded"),
    ("Main", "payload_erasure_O0", "translation_validation"),
    ("Main", "payload_erasure_O2", "translation_validation"),
    ("Fhs.MirBounds", "index_slice_guard", "unbounded"),
    ("Fhs.MirBounds", "index_matrix_guard", "unbounded"),
    ("Fhs.MirBounds", "index_fold_step", "inductive"),
    ("Fhs.MirBounds", "index_fold_address", "unbounded"),
    *(("Fhs.MirBounds", f"TV_bounds_{view}_{mode}", "translation_validation")
      for view in ("slice", "matrix", "fold", "sum", "adjacent", "matmul", "over", "mix", "spmv",
                   "minimum", "maximum", "chain", "prefix", "native", "fast",
                   "interleaved", "shared", "branch", "xor", "or", "and", "bit_segments",
                     "join_hull", "join_switch", "join_checked", "join_partial")
      for mode in ("bounds", "all", "default")),
    ("Fhs.Static", "static_predecessor", "unbounded"),
    ("Fhs.Static", "static_affine_step", "inductive"),
    ("Fhs.Static", "static_sibling_budget", "inductive"),
    ("Fhs.Static", "static_nat_partition", "bounded"),
    ("Fhs.Rename", "static_cross_module", "bounded"),
    ("Fhs.Dependent", "static_symbolic_identity", "bounded"),
    ("Fhs.Repl", "static_kind_queries", "bounded"),
    ("Fhs.Syntax", "static_equation_display", "bounded"),
    ("Fhs.Parser", "static_rule_header", "bounded"),
    ("Fhs.Spec", "static_io_sequence_bound", "inductive"),
    ("Fhs.Spec", "static_io_trace_O0", "translation_validation"),
    ("Fhs.Spec", "static_io_trace_O2", "translation_validation"),
    ("Main", "static_erasure_O0", "translation_validation"),
    ("Main", "static_erasure_O2", "translation_validation"),
    ("Fhs.Types", "index_no_hm_default", "bounded"),
    ("Fhs.Desugar", "index_only_proven_missing_arms", "bounded"),
    ("Fhs.Repl", "index_surface_queries", "bounded"),
    ("Fhs.Syntax", "index_binder_foreach", "bounded"),
    ("Fhs.Syntax", "index_binder_some", "bounded"),
    ("Fhs.Dependent", "index_unit_pivots", "unbounded"),
    ("Fhs.Dependent", "index_composed_substitution", "unbounded"),
    ("Fhs.Dependent", "index_positive_contradiction", "inductive"),
    ("Fhs.Dependent", "index_append_step", "inductive"),
    ("Fhs.Dependent", "index_guarded_fin_transport", "unbounded"),
    ("Fhs.Dependent", "index_compiled_affine_decisions", "bounded"),
    ("Fhs.Dependent", "index_installed_instances", "bounded"),
    ("Fhs.Parser", "index_parsed_scope_and_operand_order", "unbounded"),
    ("Fhs.Rename", "index_qualified_family_identity", "bounded"),
    ("Data.Sized", "index_ir_checked_size_introduction", "unbounded"),
    ("Data.Sized", "index_ir_checked_fin_introduction", "unbounded"),
    ("Data.Sized", "index_ir_exact_size_comparison", "unbounded"),
    ("Main", "index_erased_llvm_none", "translation_validation"),
    ("Main", "index_erased_llvm_all", "translation_validation"),
    ("Main", "index_bare_llvm_O0", "translation_validation"),
    ("Main", "index_bare_llvm_O2", "translation_validation"),
    ("Fhs.Rename", "index_constructor_namespace", "bounded"),
    ("Fhs.Rename", "index_constructor_scope", "bounded"),
    ("Fhs.Repl", "index_constructor_kinds", "bounded"),
    ("Fhs.Dependent", "index_bool_tag", "unbounded"),
    ("Fhs.Dependent", "index_bool_branches", "bounded"),
    ("Fhs.Dependent", "index_enum_activation", "bounded"),
    ("Fhs.Dependent", "index_integer_cut", "unbounded"),
    ("Fhs.Dependent", "index_elimination_pair", "unbounded"),
    ("Fhs.Dependent", "index_positive_combination", "inductive"),
    ("Fhs.Dependent", "index_integral_pivot", "unbounded"),
    ("Fhs.Dependent", "index_discrete_complement", "unbounded"),
    ("Fhs.Dependent", "index_fin_slice", "unbounded"),
    ("Fhs.Dependent", "index_compiled_linear_matrix", "bounded"),
    ("Fhs.Dependent", "index_boolean_refinements", "unbounded"),
    ("Fhs.Dependent", "index_mixed_package", "bounded"),
    ("Fhs.Dependent", "index_promoted_branches", "bounded"),
    ("Fhs.Rename", "index_promoted_branches", "bounded"),
    ("Fhs.Lexer", "index_promoted_branches", "bounded"),
    ("Fhs.MirBounds", "index_packed_contract", "unbounded"),
    ("Fhs.MirBounds", "TV_bounds_index_bounds", "translation_validation"),
    ("Fhs.MirBounds", "TV_bounds_index_all", "translation_validation"),
    ("Fhs.MirBounds", "TV_bounds_index_default", "translation_validation"),
    ("Fhs.Spec", "index_size_literal_identity", "unbounded"),
    ("Fhs.Spec", "index_literal_llvm", "translation_validation"),
    ("Data.Sized", "index_ir_ltSize", "unbounded"),
    ("Data.Sized", "index_ir_leSize", "unbounded"),
    ("Data.Sized", "index_ir_fitsSlice", "unbounded"),
    ("Data.Sized", "index_ir_fin", "unbounded"),
    ("Data.Sized", "index_ir_dot_step", "inductive"),
    ("Data.Sized", "index_ir_sizeOf", "unbounded"),
    ("Data.Sized", "index_ir_checked_limb", "unbounded"),
    ("Data.Matrix.Sized", "index_ir_matrix_guard", "unbounded"),
    ("Data.Matrix.Sized", "index_matrix_bytes", "unbounded"),
    ("Numeric.Sparse.Sized", "index_ir_csr_rows", "unbounded"),
    ("Data.Media.Sized", "index_ir_media_bytes_2", "unbounded"),
    ("Data.Media.Sized", "index_ir_media_bytes_4", "unbounded"),
    ("Fhs.Design", "design_escape_roundtrip", "unbounded"),
    ("Fhs.Design", "design_port_positions", "unbounded"),
    ("Main", "design_cli_preserves_arguments", "unbounded"),
}

LOOP_PROPERTIES = {
    ("Fhs.LLVM", "lanes_forward_address", "unbounded"),
    ("Fhs.MirOpt", "lanes_guard", "unbounded"),
    *(("Fhs.MirOpt", "lanes_"+p, "inductive") for p in ("range_4", "range_8", "add", "sub")),
    ("Fhs.MirOpt", "lanes_llvm_mutant", "negative_mutant"),
    *(("Fhs.MirOpt", "lanes_tv_"+p, "translation_validation") for p in (
        "empty", "short", "single", "whole", "alias", "shift", "tail", "back",
        "low", "high", "dependent", "streaming")),
    ("Fhs.MirMemory", "borrow_subspan", "unbounded"),
    ("Fhs.MirMemory", "borrow_last_use", "inductive"),
    ("Fhs.MirMemory", "borrow_forward", "inductive"),
    ("Fhs.MirMemory", "borrow_initialized", "inductive"),
    ("Fhs.MirMemory", "borrow_ignore_alias", "negative_mutant"),
    ("Fhs.MirMemory", "borrow_live_slot_mutant", "negative_mutant"),
    *(("Fhs.MirMemory", "borrow_tv_"+name, "translation_validation") for name in ("dead", "live", "escaped")),
    ("Fhs.MirOpt", "splitfp_guard", "unbounded"),
    ("Fhs.MirOpt", "splitfp_progress", "inductive"),
    ("Fhs.MirOpt", "splitfp_tail", "unbounded"),
    ("Fhs.MirOpt", "splitfp_unauthorized", "negative_mutant"),
    ("Fhs.MirOpt", "splitfp_llvm_mutant", "negative_mutant"),
    *(("Fhs.MirOpt", "splitfp_tv_"+fn+"_"+label, "translation_validation")
      for fn in ("series", "single")
      for label in ("empty", "short", "exact", "tail1", "tail2", "tail3", "low")),
    *(("Fhs.Spec", "paired_fold_"+d, "inductive") for d in ("left", "right")),
    ("Fhs.Spec", "paired_resolved_prim", "unbounded"),
    ("Fhs.Spec", "slice_reverse_fold_index", "unbounded"),
    ("Fhs.Spec", "fusion_without_snapshot", "negative_mutant"),
    ("Fhs.Spec", "pipeline_llvm_mutant", "negative_mutant"),
    *(("Fhs.Spec", "pipeline_tv_"+name, "translation_validation") for name in (
        "empty", "forward", "reverse", "paired", "right", "filtered",
        "alias_observe", "alias_right", "alias_changed")),
    *(("Fhs.MirOpt", "fp_index_"+name, "unbounded") for name in ("guard", "conversion_32", "conversion_64")),
    ("Fhs.MirOpt", "fp_index_step", "inductive"),
    ("Fhs.MirOpt", "fp_index_llvm_mutant", "negative_mutant"),
    *(("Fhs.MirOpt", "fp_index_tv_"+name, "translation_validation") for name in (
        "empty", "normal", "negative", "last", "wide")),
    ("Fhs.LLVM", "strip_ranges", "unbounded"),
    ("Fhs.LLVM", "strip_progress", "inductive"),
    ("Fhs.LLVM", "strip_independent_rows", "unbounded"),
    ("Fhs.LLVM", "strip_llvm_mutant", "negative_mutant"),
    *(("Fhs.LLVM", "strip_tv_"+name, "translation_validation") for name in (
        "whole", "suffix", "tail", "overlap", "reversed")),
    ("Fhs.LLVM", "partition_mid", "unbounded"),
    ("Fhs.LLVM", "partition_progress", "inductive"),
    ("Fhs.LLVM", "partition_without_span", "negative_mutant"),
    ("Fhs.LLVM", "partition_llvm_mutant", "negative_mutant"),
    *(("Fhs.LLVM", "partition_tv_"+name, "translation_validation") for name in (
        "duplicates", "minimum", "maximum", "slice", "empty", "reverse", "short")),
    *(("Fhs.MirAlgebra", "cycle_"+name, "unbounded") for name in ("guard", "dividend_fits", "partition")),
    *(("Fhs.MirAlgebra", "cycle_"+name, "inductive") for name in ("shift", "sum", "snapshot")),
    *(("Fhs.MirAlgebra", "cycle_tv_"+name, "translation_validation") for name in (
        "empty", "short", "exact", "one", "two", "negative", "wrap")),
    ("Fhs.MirAlgebra", "cycle_llvm_mutant", "negative_mutant"),
    ("Fhs.MirOpt", "stream_initialize", "inductive"),
    ("Fhs.MirOpt", "stream_left_fold", "inductive"),
    *(("Fhs.MirOpt", f"stream_tv_{n}", "translation_validation") for n in (0, 1, 2, 5, 9)),
    ("Fhs.MirOpt", "stream_llvm_add_mutant", "negative_mutant"),
    ("Fhs.MirOpt", "stream_shifted_read", "negative_mutant"),
    *(("Fhs.LLVM", "row_guard_"+name, "unbounded") for name in ("counter", "positive", "all_indices")),
    *(("Fhs.LLVM", "row_tv_"+name, "translation_validation") for name in (
        "disjoint", "overlap", "same", "reverse", "offset", "empty")),
    ("Fhs.LLVM", "row_short_untouched", "translation_validation"),
    ("Fhs.LLVM", "row_guard_missing_room", "negative_mutant"),
    ("Fhs.LLVM", "row_llvm_short_source_mutant", "negative_mutant"),
    *(("Fhs.LLVM", "panel_"+name, "unbounded") for name in (
        "span_a", "span_b", "span_c", "partition", "no_alias")),
    ("Fhs.LLVM", "panel_independent_columns", "inductive"),
    *(("Fhs.LLVM", "panel_tv_"+name, "translation_validation") for name in (
        "exact", "suffix", "two", "alias_a", "alias_b", "reverse", "short")),
    ("Fhs.LLVM", "panel_alias_refused", "translation_validation"),
    ("Fhs.LLVM", "panel_one_sided_overlap", "negative_mutant"),
    ("Fhs.LLVM", "panel_llvm_alias_mutant", "negative_mutant"),
}

KUDA_PROPERTIES = {
    *(("tools.verify.kuda", "kuda_"+name, "unbounded") for name in (
        "last_stride", "row_lane_owner", "edge_panel_slots", "reduction_slots", "reduction_epochs")),
    ("tools.verify.kuda", "kuda_micro_grid", "unbounded"),
    ("tools.verify.kuda", "kuda_micro_offsets", "unbounded"),
    ("tools.verify.kuda", "kuda_transfer_lifetime", "unbounded"),
    ("tools.verify.kuda", "kuda_rne_local_error", "unbounded"),
    ("tools.verify.kuda", "kuda_dot_error_induction", "inductive"),
    ("tools.verify.kuda", "kuda_relu_error", "unbounded"),
    ("tools.verify.kuda", "kuda_backend_dispatch", "bounded"),
    ("tools.verify.kuda", "kuda_dispatch_edges", "bounded"),
    ("tools.verify.kuda", "kuda_wide_tile_coverage", "unbounded"),
    ("tools.verify.kuda", "kuda_masked_index_fits_i32", "unbounded"),
    ("tools.verify.kuda", "kuda_shared_panel_unique_writer", "unbounded"),
    ("tools.verify.kuda", "kuda_panel_barrier_epochs", "unbounded"),
    ("tools.verify.kuda", "kuda_batch_disjoint_extents", "unbounded"),
    ("tools.verify.kuda", "kuda_callback_induction", "inductive"),
    ("tools.verify.kuda", "kuda_worker_reservations", "unbounded"),
    ("tools.verify.kuda", "kuda_lea_stack_delta", "unbounded"),
    ("tools.verify.kuda", "kuda_lea_sign_extension", "unbounded"),
}

RECURSION_PROPERTIES = {
    ("Main", "recursion_limit_rank_conversion", "unbounded"),
    ("Fhs.LLVM", "recursion_guard_descent", "unbounded"),
    ("Fhs.LLVM", "recursion_component_induction", "inductive"),
    ("Fhs.LLVM", "recursion_exits_including_trap", "inductive"),
    ("Fhs.LLVM", "recursion_certificate_slack", "unbounded"),
    ("Fhs.LLVM", "recursion_ir_O0", "translation_validation"),
    ("Fhs.LLVM", "recursion_ir_O2", "translation_validation"),
}

EFFECT_PROPERTIES = {
    ("FastPrelude", "effect_mapM_callback_order_and_stop"),
    ("FastPrelude", "effect_mapM_reverse_prefix"),
    ("Fhs.Classes", "effect_row_kind_cannot_unify_with_value"),
    ("Fhs.Classes", "effect_row_pred_and_policy_kind_matrix"),
    ("Fhs.EffectLib", "nullable_args_requires_ffi_and_propagates_callback"),
    ("Fhs.EffectLib", "library_effect_fixed_masks"),
    ("Fhs.EffectLib", "library_effect_row_arguments"),
    ("Fhs.EffectLib", "effect_ir_tenth_capability_not_polymorphic"),
    ("Fhs.EffectPrim", "effect_ir_adapterSymbolMask_closed_vocabulary"),
    ("Fhs.EffectPrim", "effect_ir_ffi_call_vs_address"),
    ("Fhs.EffectPrim", "effect_ir_runtimeMask_closed_vocabulary"),
    ("Fhs.EffectPrim", "effect_shipped_c_bindings"),
    ("Fhs.Effects", "effect_arrow_variance"),
    ("Fhs.Effects", "effect_callback_greatest_permitted_input"),
    ("Fhs.Effects", "effect_compiled_closed_subset"),
    ("Fhs.Effects", "effect_compiled_least_extension"),
    ("Fhs.Effects", "effect_compiled_no_io_narrowing"),
    ("Fhs.Effects", "effect_compiled_tenth_label_roundtrip_and_no_io_collision"),
    ("Fhs.Effects", "effect_oracle_512x512_closed_rows"),
    ("Fhs.Effects", "effect_entailment_bounded_open_rows"),
    ("Fhs.Effects", "effect_policy_named_vs_expanded_512_rows"),
    ("Fhs.Effects", "effect_diagnostic_witness_determinism"),
    ("Fhs.Effects", "effect_foreign_reentry_matrix"),
    ("Fhs.Effects", "effect_dynamic_export_and_callback_matrix"),
    ("Fhs.MirCheck", "effect_dynamic_all_export_targets"),
    ("Fhs.Effects", "effect_inferred_callback_bounds"),
    ("Fhs.Effects", "effect_local_lambda_independence"),
    ("Fhs.Effects", "effect_open_rigid_inclusion"),
    ("Fhs.Effects", "effect_world_scope_matrix"),
    ("Fhs.Infer", "effect_all_closed_inferred_unions"),
    ("Fhs.MirCheck", "effect_graph_all_512_upper_bounds"),
    ("Fhs.MirCheck", "effect_ir_callback_and_context_induction"),
    ("Fhs.MirCheck", "effect_ir_descriptor_origins"),
    ("Fhs.MirCheck", "effect_ir_every_permission_bit"),
    ("Fhs.MirCheck", "effect_ir_native_scratch_isolation"),
    *(("Fhs.MirCheck", f"effect_ir_native_scratch_isolation_adapter_{tag}")
      for tag in (2, 4, 8, 16, 32, 34, 128)),
    ("Fhs.MirCheck", "effect_ir_tenth_capability_mir_isolation"),
    ("Fhs.MirCheck", "effect_ir_trusted_import_needs_both_keys"),
    ("Fhs.MirCheck", "effect_ir_unknown_primitive_fails_in_adapter_and_callback"),
    ("Fhs.MirCheck", "effect_permission_llvm_none_vs_all"),
    ("Fhs.Parser", "effect_ast_canonical_labels_and_tail"),
    ("Fhs.Rename", "effect_nominal_scope_separation"),
    ("Fhs.Repl", "effect_browse_distinct_complete_singletons"),
    ("Fhs.Spec", "effect_erasure_llvm_all"),
    ("Fhs.Spec", "effect_erasure_llvm_none"),
    ("Fhs.Spec", "effect_policy_and_pred_erasure_llvm"),
    ("Fhs.Spec", "effect_specialization_exact_provenance"),
    ("Fhs.Syntax", "effect_ir_exact_label_recognition"),
    ("Fhs.Syntax", "effect_ir_tenth_label_table_and_width"),
    ("Fhs.Syntax", "effect_ir_tenth_label_roundtrip"),
    ("Fhs.Types", "effect_ir_action_mask_conservative_open"),
    ("Fhs.Types", "effect_ir_ground_kind_distinction"),
    ("Main", "effect_model_both_mir_snapshots"),
    ("tools.verify.native", "effect_windows_clock_stack_boundaries"),
    ("tools.verify.native", "effect_windows_socket_random_boundaries"),
    ("System.CPU", "library_effect_current_one_sample"),
    ("System.Time", "library_effect_getTime_one_sample"),
}

HOST_LABELS = {"bin/fhs.ll": "Main", "bin/fhsi.ll": "Fhsi",
               "bin/fhsfmt.ll": "Fhsfmt", "bin/fhsls.ll": "Fhsls"}

# No compiled-body claim for these definitions. Their types/bodies are still
# checked, and they have a separate model/negative test where applicable.
FRONTEND_ONLY = {
    "Data.DList.concat": "list of function-valued newtypes",
    "Text.ParserCombinators.Parsec.choice": "list of function-valued newtypes",
    "Control.Monad.Trans.Writer.pass": "function inside a tuple",
}
# The inventory typechecks both CPP branches. Require codegen evidence for
# the clock implementation that is actually linked on the current host.
if os.name == "nt":
    FRONTEND_ONLY["System.Time.readClockNs"] = "POSIX CPP branch"
else:
    FRONTEND_ONLY["System.Time.readUnixTicks100Ns"] = "Windows CPP branch"


def llvm_verify(ir_text):
    """Independently check types, SSA dominance, CFG and signatures."""
    assembler = os.environ.get("LLVM_AS") or shutil.which("llvm-as")
    command = ([assembler, "--disable-output", "-"] if assembler else
               [os.environ.get("CLANG", "clang"), "-x", "ir", "-emit-llvm", "-c",
                "-Xclang", "-llvm-verify-each", "-o", os.devnull, "-"])
    proc = subprocess.run(command, input=ir_text.encode(), capture_output=True, timeout=90)
    require(proc.returncode == 0, "LLVM verification failed: " + proc.stderr.decode(errors="replace")[:2000])
    return command[0]


def sanitize_ident(name):
    return re.sub(r"[^A-Za-z0-9_]", "_", name.strip("()"))


def pct(part, whole):
    return round(100.0 * part / whole, 2) if whole else 0.0


class CoverageAuditor:
    def __init__(self, ledger=None, ir_archive=None):
        self.ledger = ledger
        self.ir_archive = ir_archive
        if ir_archive is not None:
            ir_archive.mkdir(parents=True, exist_ok=True)
        self.inventory = scan_workspace()
        self.ir_stats = {}
        self.symbols = {}
        self.parsed_modules = set()
        self.typed_defs = {}
        self.foreign_imports = {}
        self.demanded = {}
        self.translations = {}
        self.builtins = {}
        self.declarations = {}
        self.mutant_runs = {}
        self.runtime_hash = None

    def record_ir(self, label, ir_text, safety_report):
        digest = hashlib.sha256(ir_text.encode()).hexdigest()
        require(label not in self.ir_stats and safety_report.get("ir_sha256") == digest,
                f"duplicate label or stale IR safety report for {label}")
        stats = safety_report["ir_safety"]
        require(safety_report["status"] == "proven" and stats["unrecognized_opcodes"] == 0
                and stats["instructions"] == sum(stats["opcodes"].values()) > 0
                and stats["blocks_total"] >= stats["blocks_reachable"] >= stats["functions"] > 0
                and stats["query_count"] == len(safety_report["queries"]) > 0,
                f"incomplete IR safety evidence for {label}")
        self.ir_stats[label] = {"sha256": digest, "llvm_verifier": llvm_verify(ir_text), **stats}
        if self.ir_archive is not None:
            # Archive the exact checked bytes, including both sides of each
            # translation. An interrupted writer cannot publish a partial IR.
            with tempfile.NamedTemporaryFile(dir=self.ir_archive, delete=False) as tmp:
                tmp.write(ir_text.encode())
            os.replace(tmp.name, self.ir_archive / (digest + ".ll"))
        for symbol in re.findall(r"^define\s+.*?@fh\d+_([^\s(]+)\(", ir_text, re.M):
            if symbol.startswith("Main_"):
                if label not in HOST_LABELS:
                    continue
                symbol = HOST_LABELS[label] + symbol[4:]
            self.symbols.setdefault(symbol, label)

    def record_translation(self, name, record, before, after, changed):
        require(name not in self.translations and changed and before != after
                and self.ir_stats[before]["sha256"] != self.ir_stats[after]["sha256"]
                and record.property.startswith(f"TV_{name}_")
                and record.kind == "translation_validation" and record.result == "unsat"
                and record.status == "proven" and self.ledger is not None
                and any(record is r for r in self.ledger.records), f"invalid translation evidence for {name}")
        self.translations[name] = dict(before=before, after=after, changed_functions=changed,
                                       module=record.module, property=record.property, domain=record.detail)

    def bind_translation_controls(self, name, probe, label, controls):
        pair = self.translations[name]
        require(pair["domain"] and "probe" not in pair and probe and label == f"TV_{name}_exceptions"
                and set(controls) == {"value", "trap"}, "missing or duplicate TV context")
        exceptions = [r for r in self.ledger.records if r.module == "Fhs.LLVM" and r.property == label]
        require(len(exceptions) == 1 and exceptions[0].kind == "translation_validation" and
                exceptions[0].status == "proven" and exceptions[0].result == "unsat"
                and exceptions[0].detail.startswith(probe+" all i64 selectors over "+pair["domain"]+". "),
                "unproven exception path")
        digests = {self.ir_stats[pair[k]]["sha256"] for k in ("before", "after")}
        for kind, control in controls.items():
            require(control.module == "Fhs.LLVM" and control.property == f"TV_mutant_{name}_{kind}"
                    and control.property in self.ir_stats and control.detail.startswith(probe+" witness="),
                    "unregistered TV mutation")
            digests.add(self.ir_stats[control.property]["sha256"])
        require(len(digests) == 4, "unchanged mutation")
        self.record_solver_mutants("TV_controls_"+name, list(controls.values()))
        pair.update(probe=probe, exceptions=label, mutants={k: v.property for k, v in controls.items()},
                    mutant_sha256={k: self.ir_stats[v.property]["sha256"] for k, v in controls.items()})

    def record_mutants(self, suite, total, killed, details=None):
        require(suite not in self.mutant_runs and 0 <= killed <= total and total > 0,
                f"invalid mutation counts for {suite}")
        if details is not None:
            require(len(details) == killed, f"missing mutation evidence for {suite}")
        self.mutant_runs[suite] = dict(suite=suite, total=total, killed=killed, details=details)

    def record_solver_mutants(self, suite, controls):
        require(len({r.property for r in controls}) == len(controls), "duplicate mutant")
        for record in controls:
            require(record.kind == "negative_mutant" and record.result == "sat" and record.status == "proven"
                    and self.ledger is not None and any(record is r for r in self.ledger.records),
                    f"no SAT witness for {record.property}")
        self.record_mutants(suite, len(controls), len(controls), [r.property for r in controls])

    def _group(self, group, properties):
        modules = self.inventory[group]["modules"]
        counts = Counter()
        evidence, missing, unexpected, missing_modules, with_ir = {}, {}, {}, [], []
        for item in modules:
            mod = item["module"]
            if mod not in self.parsed_modules:
                missing_modules.append(mod)
            extra = sorted({d for m, d in self.typed_defs if m == mod} - set(item["defs"]))
            if extra:
                unexpected[mod] = extra
            evidence[mod] = {}
            for d in item["defs"]:
                full = mod + "." + d.strip("()")
                typed = self.typed_defs.get((mod, d))
                # Operators with identical manglings require a source-level
                # specialization witness, never an underscore-only match.
                symbol = self.symbols.get(sanitize_ident(full)) if not d.startswith("(") else None
                if not typed:
                    kind, label = "missing_typecheck", None
                elif set(typed.values()) == {"prim"}:
                    kind, label = "primitive_or_ffi", None
                elif symbol:
                    kind, label = "ir_symbol", symbol
                elif full in self.demanded:
                    kind, label = "specialized", self.demanded[full]
                elif full in self.builtins and self.builtins[full] in properties.get(mod, set()):
                    kind, label = "builtin_ir_property", self.builtins[full]
                elif full in FRONTEND_ONLY:
                    kind, label = "frontend_only", FRONTEND_ONLY[full]
                else:
                    kind, label = "missing_codegen_evidence", None
                if kind.startswith("missing"):
                    missing.setdefault(mod, []).append(d)
                counts[kind] += 1
                evidence[mod][d] = {"kind": kind, "source": label, "frontend": typed}
            if any(e["kind"] in ("ir_symbol", "specialized") for e in evidence[mod].values()):
                with_ir.append(mod)
        total = sum(counts.values())
        covered = total - sum(map(len, missing.values()))
        exported = [m["module"] for m in modules if m["is_reexport_only"]]
        declarations = self.declarations if group == "library" else {}
        no_prop = [m["module"] for m in modules if not properties.get(m["module"])
                   and not m["is_reexport_only"] and m["module"] not in declarations]
        return {
            "modules_total": len(modules), "modules_parsed": len(modules) - len(missing_modules),
            "missing_modules": missing_modules, "modules_with_ir_or_specialization": len(with_ir),
            "missing_ir_modules": [m["module"] for m in modules if m["module"] not in with_ir],
            "modules_with_properties": sum(bool(properties.get(m["module"])) for m in modules),
            "missing_property_modules": no_prop, "declaration_checks": declarations,
            "reexport_only_modules": exported,
            "selected_properties": {m["module"]: sorted(properties.get(m["module"], ())) for m in modules},
            "defs_total": total, "defs_covered": covered, "defs_pct": pct(covered, total),
            "by_evidence": dict(counts), "missing_defs": missing, "extra_ast_defs": unexpected,
            "definitions": evidence,
        }

    def audit(self):
        records = self.ledger.records if self.ledger else []
        properties = defaultdict(set)
        for r in records:
            if r.status == "proven" and r.result == "unsat":
                properties[r.module].add(r.property)
                for related in r.related_modules:
                    properties[related].add(r.property)
        proven = {(r.module, r.property) for r in records if r.status == "proven" and r.result == "unsat"}
        missing_effects = sorted(EFFECT_PROPERTIES - proven)
        direct = {(r.module, r.property, r.kind) for r in records if r.status == "proven" and r.result == "unsat"}
        missing_dependent = sorted(DEPENDENT_PROPERTIES - direct)
        checked = {(r.module, r.property, r.kind) for r in records if r.status == "proven" and
                   r.result == ("sat" if r.kind == "negative_mutant" else "unsat")}
        missing_demand = sorted(DEMAND_PROPERTIES - checked)
        missing_resources = sorted(RESOURCE_PROPERTIES - checked)
        missing_loops = sorted(LOOP_PROPERTIES - checked)
        missing_recursion = sorted(RECURSION_PROPERTIES - direct)
        missing_kuda = sorted(KUDA_PROPERTIES - direct)
        comp = self._group("compiler", properties)
        lib = self._group("library", properties)
        sound = {p: dict(module=m, property=prop) for m, group in PASS_PROPERTIES.items()
                 for p, prop in group.items() if prop in properties[m]}
        missing_proof = sorted(set(MIR_PASSES) - set(sound))
        missing_tv = sorted(set(MIR_PASSES) - set(self.translations))
        missing_tv.extend(p for p, pair in self.translations.items() if not pair.get("probe"))
        missing_rt = [r for r in CORE_RUNTIME_FILES if not properties.get(r)]
        stats = self.ir_stats.values()
        def total(key):
            return sum(s[key] for s in stats)
        runs = list(self.mutant_runs.values())
        mutants = sum(m["total"] for m in runs)
        killed = sum(m["killed"] for m in runs)
        minimums = {"ir_safety_negative_mutants": 25, "symexec_negative_mutant": 1,
                    "MirCheck_R1_R12_selftest": 44, "MirPass_TV_controls": 4}
        minimums.update({"TV_controls_"+name: 2 for name in MIR_PASSES})
        missing_controls = [s for s, n in minimums.items() if self.mutant_runs.get(s, {}).get("total", 0) < n]
        complete = (all(section["modules_total"] and section["defs_total"] and not section["missing_modules"]
                        and not section["missing_defs"] and not section["extra_ast_defs"] for section in (comp, lib))
                    and not comp["missing_ir_modules"] and not comp["missing_property_modules"]
                    and not lib["missing_property_modules"]
                    and self.runtime_hash is not None and not missing_rt
                    and len(set(MIR_PASSES)) == len(MIR_PASSES) and not missing_proof and not missing_tv
                    and not missing_dependent and not missing_loops and not missing_controls
                    and not missing_resources and not missing_demand
                    and not missing_effects and not missing_recursion and not missing_kuda
                    and killed == mutants and total("instructions") > 0
                    and total("unrecognized_opcodes") == 0 and all(r.status == "proven" for r in records))
        return {
            "all_100_percent": complete,
            "aggregate_optimization": {"required": len(DEMAND_PROPERTIES),
                                       "proven": len(DEMAND_PROPERTIES) - len(missing_demand),
                                       "missing": missing_demand},
            "resource_contracts": {"required": len(RESOURCE_PROPERTIES),
                                   "proven": len(RESOURCE_PROPERTIES) - len(missing_resources),
                                   "missing": missing_resources},
            "loop_optimizations": {"required": len(LOOP_PROPERTIES),
                                   "proven": len(LOOP_PROPERTIES) - len(missing_loops),
                                   "missing": missing_loops},
            "dependent_types": {"required": len(DEPENDENT_PROPERTIES),
                                "proven": len(DEPENDENT_PROPERTIES) - len(missing_dependent),
                                "missing": missing_dependent},
            "kuda_native_stack": {"required": len(KUDA_PROPERTIES),
                                  "proven": len(KUDA_PROPERTIES) - len(missing_kuda),
                                  "missing": missing_kuda},
            "native_recursion": {"required": len(RECURSION_PROPERTIES),
                                 "proven": len(RECURSION_PROPERTIES) - len(missing_recursion),
                                 "missing": missing_recursion},
            "compiler": comp, "library": lib,
            "foreign_imports": self.foreign_imports,
            "effects": {"required": len(EFFECT_PROPERTIES), "proven": len(EFFECT_PROPERTIES) - len(missing_effects),
                        "missing": missing_effects},
            "mir_passes": {"total": len(MIR_PASSES), "soundness_proven": len(MIR_PASSES) - len(missing_proof),
                           "translation_validated": len(MIR_PASSES) - len(missing_tv),
                           "missing_soundness": missing_proof, "missing_tv": missing_tv,
                           "invariants": sound, "translations": self.translations, "control_schema": 2},
            "runtime": {"total": len(CORE_RUNTIME_FILES), "verified": len(CORE_RUNTIME_FILES) - len(missing_rt),
                        "missing": missing_rt, "sha256": self.runtime_hash},
            "ir_verification": {"ir_units": len(self.ir_stats), "units": self.ir_stats,
                                "total_functions": total("functions"), "total_blocks": total("blocks_total"),
                                "reachable_blocks": total("blocks_reachable"), "total_instructions": total("instructions"),
                                "query_count": total("query_count"), "unrecognized_opcodes": total("unrecognized_opcodes"),
                                "opcode_coverage_pct": pct(total("instructions") - total("unrecognized_opcodes"),
                                                           total("instructions"))},
            "mutants": {"total": mutants, "killed": killed, "kill_rate_pct": pct(killed, mutants),
                        "suites": runs, "missing_controls": missing_controls},
        }
