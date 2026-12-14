structure bir_obs_modelLib :> bir_obs_modelLib =
struct

open HolKernel boolLib liteLib simpLib Parse bossLib bslSyntax;

  (* error handling *)
  val libname  = "bir_obs_modelLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname


local
    open bir_obs_modelTheory;
in

fun proginst_fun_gen obs_type prog =
  inst [Type`:'obs_type` |-> obs_type] prog;

fun match_obs_model_ref_fun id_ref mem_bounds obs_type obs_proj =
  case id_ref of
    SOME id =>
      if id = "mem_address_pc" then
	``add_obs_constr_mem_block ^mem_bounds (observe_mem_addr ^obs_proj)``
      else if id = "cache_tag_index_pc" then
	``add_obs_constr_mem_block ^mem_bounds (observe_mem_tag_index ^obs_proj)``
      else if id = "rfc" then
	``add_obs_constr_mem_block_rfc ^mem_bounds (observe_equal_to0 ^obs_proj)``
      else if id = "silent_store" then
	``add_obs_constr_mem_block_sstore ^mem_bounds (observe_equal_to0 ^obs_proj)``
      else if id = "mul" then
	``add_obs_constr_mem_block_mul ^mem_bounds (observe_mul ((observe_equal_to0 ^obs_proj), (observe_equal_to1 ^obs_proj)))``
      else
	raise ERR "match_obs_model_ref_fun" ("unknown obs_model_ref selected: " ^ id)
  | NONE =>
    inst [Type.alpha |-> obs_type] ``add_obs_constr_mem_bounds_block ^mem_bounds``;

(* a custom model for the synthesis  *)
structure bir_synth_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_synth ^mb ^t ^(match_obs_model_ref_fun id_ref mb obs_hol_type (numSyntax.term_of_int 1))``));
end

structure bir_rfc_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_rfc ^mb ^t``));
end

structure bir_sstore_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_sstore ^mb ^t``));
end

structure bir_mul_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_mul ^mb ^t``));
end

structure bir_empty_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_empty ^mb ^t``));
end

structure bir_pc_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``(* add_obs_pc *) add_obs_pc_mem_bounds ^mb ^t``));
end

structure bir_arm8_mem_addr_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_mem_addr_armv8 ^mb ^t``));
end

structure bir_arm8_mem_addr_pc_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_mem_addr_pc_armv8 ^mb ^t``));
end

structure bir_arm8_mem_addr_pc_r0_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_mem_addr_pc_r0_armv8 ^mb ^t``));
end

structure bir_arm8_mem_addr_pc_lspc_model : OBS_MODEL =
struct
val obs_hol_type = ``:load_store_pc_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_mem_addr_pc_lspc_armv8 ^mb ^t``));
end

structure bir_arm8_cache_line_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_cache_line_tag_index_armv8 ^mb ^t``));
end

structure bir_arm8_cache_line_tag_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_cache_line_tag_armv8 ^mb ^t``));
end

structure bir_arm8_cache_line_index_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_cache_line_index_armv8 ^mb ^t``));
end

structure bir_arm8_cache_line_pc_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_cache_line_tag_index_pc_armv8 ^mb ^t``));
end

structure bir_arm8_cache_line_subset_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_cache_line_subset_armv8 ^mb ^t``));
end

structure bir_arm8_cache_line_subset_page_model : OBS_MODEL =
struct
val obs_hol_type = ``:bir_val_t``;
fun add_obs mb t en id_ref = rand (concl (EVAL ``add_obs_cache_line_subset_page_armv8 ^mb ^t``));
end

end (* local *)

local
    open bir_shadow_instrumentationLib;
    open bir_branch_predictionLib;
in
  (* Exmaple usage: inputs are lifted program with intial observation and depth of execution      *)
  (* branch_instrumentation_obs lifted_prog_w_obs 3; *)

  structure bir_arm8_cache_speculation_model : OBS_MODEL =
    struct
      val obs_hol_type = ``:bir_val_t``;
      val pipeline_depth = 25;
      val always_mispredict = true;
      fun add_obs mb t en id_ref =
        branch_shadow_instrumentation obs_all_refined (bir_arm8_mem_addr_pc_model.add_obs mb t en id_ref) en pipeline_depth always_mispredict;
    end;

  structure bir_arm8_cache_speculation_idx_model : OBS_MODEL =
    struct
      val obs_hol_type = ``:bir_val_t``;
      val pipeline_depth = 25;
      val always_mispredict = true;
      fun add_obs mb t en id_ref =
        branch_shadow_instrumentation obs_all_refined (bir_arm8_mem_addr_pc_r0_model.add_obs mb t en id_ref) en pipeline_depth always_mispredict;
    end;

  structure bir_arm8_cache_speculation_first_model : OBS_MODEL =
  struct
  val obs_hol_type = ``:bir_val_t``;
  val pipeline_depth = 25;
  val always_mispredict = true;
  fun add_obs mb t en id_ref =
      branch_shadow_instrumentation obs_all_refined_but_first (bir_arm8_mem_addr_pc_model.add_obs mb t en id_ref) en pipeline_depth always_mispredict;
  end;

  structure bir_arm8_cache_straight_line_model : OBS_MODEL =
  struct
  val obs_hol_type = ``:bir_val_t``;
  val pipeline_depth = 25;
  val always_mispredict = true;
  fun add_obs mb t en id_ref =
      let val obs_term = bir_arm8_mem_addr_pc_model.add_obs mb t en id_ref;
          val jmp_to_cjmp_term = (rand o concl) (EVAL “jmp_to_cjmp_prog ^obs_term”);
      in
        branch_shadow_instrumentation obs_all_refined jmp_to_cjmp_term en pipeline_depth always_mispredict
      end;
  end;

  structure bir_arm8_cache_st2ld_bypass_model : OBS_MODEL =
    struct
      val obs_hol_type = ``:bir_val_t``;
      val pipeline_depth = 10;
      val always_mispredict = true;
      fun add_obs mb t en id_ref =
        bir_st2ldLib.st2ld_shadow_instrumentation obs_all_refined (bir_arm8_mem_addr_pc_model.add_obs mb t en id_ref) en pipeline_depth always_mispredict;
    end;

end (* local *)


fun get_obs_model id =
  let
    val obs_hol_type =
      if id = "mem_address_pc" then
        bir_arm8_mem_addr_pc_model.obs_hol_type
      else if id = "mem_address_pc_lspc" then
        bir_arm8_mem_addr_pc_lspc_model.obs_hol_type
      else if id = "cache_tag_index" then
        bir_arm8_cache_line_model.obs_hol_type
      else if id = "cache_tag_only" then
        bir_arm8_cache_line_tag_model.obs_hol_type
      else if id = "cache_index_only" then
        bir_arm8_cache_line_index_model.obs_hol_type
      else if id = "cache_tag_index_pc" then
        bir_arm8_cache_line_pc_model.obs_hol_type
      else if id = "cache_tag_index_part" then
        bir_arm8_cache_line_subset_model.obs_hol_type
      else if id = "cache_tag_index_part_page" then
        bir_arm8_cache_line_subset_page_model.obs_hol_type
      else if id = "cache_speculation" then
        bir_arm8_cache_speculation_model.obs_hol_type
      else if id = "cache_speculation_idx" then
        bir_arm8_cache_speculation_idx_model.obs_hol_type
      else if id = "cache_speculation_first" then
        bir_arm8_cache_speculation_first_model.obs_hol_type
      else if id = "cache_straightline" then
        bir_arm8_cache_straight_line_model.obs_hol_type
      else if id = "cache_st2ld_bypass" then
        bir_arm8_cache_st2ld_bypass_model.obs_hol_type
      else if id = "pc_only" then
        bir_pc_model.obs_hol_type
      else if id = "rfc" then
        bir_rfc_model.obs_hol_type
      else if id = "silent_store" then
        bir_sstore_model.obs_hol_type
      else if id = "mul" then
        bir_mul_model.obs_hol_type
      else if id = "empty" then
        bir_empty_model.obs_hol_type
      else if id = "synth" then
        bir_synth_model.obs_hol_type
      else
        raise ERR "get_obs_model" ("unknown obs_model selected: " ^ id);

    val add_obs =
      if id = "mem_address_pc" then
        bir_arm8_mem_addr_pc_model.add_obs
      else if id = "mem_address_pc_lspc" then
        bir_arm8_mem_addr_pc_lspc_model.add_obs
      else if id = "cache_tag_index" then
        bir_arm8_cache_line_model.add_obs
      else if id = "cache_tag_only" then
        bir_arm8_cache_line_tag_model.add_obs
      else if id = "cache_index_only" then
        bir_arm8_cache_line_index_model.add_obs
      else if id = "cache_tag_index_pc" then
        bir_arm8_cache_line_pc_model.add_obs
      else if id = "cache_tag_index_part" then
        bir_arm8_cache_line_subset_model.add_obs
      else if id = "cache_tag_index_part_page" then
        bir_arm8_cache_line_subset_page_model.add_obs
      else if id = "cache_speculation" then
        bir_arm8_cache_speculation_model.add_obs
      else if id = "cache_speculation_idx" then
        bir_arm8_cache_speculation_idx_model.add_obs
      else if id = "cache_speculation_first" then
        bir_arm8_cache_speculation_first_model.add_obs
      else if id = "cache_straightline" then
        bir_arm8_cache_straight_line_model.add_obs
      else if id = "cache_st2ld_bypass" then
        bir_arm8_cache_st2ld_bypass_model.add_obs
      else if id = "pc_only" then
        bir_pc_model.add_obs
      else if id = "rfc" then
        bir_rfc_model.add_obs
      else if id = "silent_store" then
        bir_sstore_model.add_obs
      else if id = "mul" then
        bir_mul_model.add_obs
      else if id = "empty" then
        bir_empty_model.add_obs
      else if id = "synth" then
        bir_synth_model.add_obs
      else
        raise ERR "get_obs_model" ("unknown obs_model selected: " ^ id);
  in
    { id = id,
      obs_hol_type = obs_hol_type,
      add_obs = add_obs }
  end;

end (* struct *)
