structure bir_contract_obsmodelLib =
struct

local
  open HolKernel Parse boolLib bossLib;

  (* error handling *)
  val libname  = "bir_contract_obsmodelLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname


in

datatype contract_obs = ContractObs of (string * term);
type contract_obsmodel = contract_obs list;

fun fstc (ContractObs (t,_)) = t;
fun sndc (ContractObs (_,e)) = e;
fun mk_contract_obs co = ContractObs co;

val contract_obs_eq_fun =
  (fn (ContractObs (t1,e1), ContractObs (t2,e2)) => (t1=t2) andalso ((uncurry identical) (e1,e2)));

fun contract_rm_duplicates (contract_obs_model : contract_obsmodel) =
  bir_utilLib.nub_with contract_obs_eq_fun contract_obs_model;

fun compare_contracts [] [] = true
  | compare_contracts (ContractObs (t1,e1)::xs) (ContractObs (t2,e2)::ys) =
	t1 = t2 andalso identical e1 e2 andalso compare_contracts xs ys
  | compare_contracts _ _ = false;



val contract_obs_model_empty = ([]: contract_obsmodel);

val contract_obs_model_ct =
    [ContractObs
     ("load", “BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64))”),
     ContractObs
     ("store", “BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64))”)];

val contract_obs_model_tagidx =
    [ContractObs
     ("load", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 6w))”),
     ContractObs
     ("store", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 6w))”)];

val contract_obs_model_rfc =
    [ContractObs
     ("load", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "POST_OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”),
     ContractObs
     ("add", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "POST_OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”),
     ContractObs
     ("mul", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "POST_OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”),
     ContractObs
     ("and", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "POST_OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”),
     ContractObs
     ("sub", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "POST_OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”),
     ContractObs
     ("div", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "POST_OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”),
     ContractObs
     ("mov", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "POST_OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”)];

val contract_obs_model_mul =
    [ContractObs
     ("mul", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”),
    ContractObs
     ("mul", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”),
    ContractObs
     ("mul", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 1w))”),
    ContractObs
     ("mul", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))
       (BExp_Const (Imm64 1w))”)];

val contract_obs_model_silstore =
    [ContractObs
     ("store", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”)];

val contract_obs_model_mem_addr_align_bits_4_3 =
    [ContractObs
     ("load",
      “BExp_BinPred BIExp_Equal
         (BExp_BinExp BIExp_And
            (BExp_BinExp BIExp_RightShift
               (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
               (BExp_Const (Imm64 3w))) (BExp_Const (Imm64 3w)))
         (BExp_Const (Imm64 0w))”),
    ContractObs
     ("load",
      “BExp_BinPred BIExp_NotEqual
         (BExp_BinExp BIExp_And
            (BExp_BinExp BIExp_RightShift
               (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
               (BExp_Const (Imm64 3w))) (BExp_Const (Imm64 3w)))
         (BExp_Const (Imm64 3w))”),
    ContractObs
     ("store",
      “BExp_BinPred BIExp_Equal
         (BExp_BinExp BIExp_And
            (BExp_BinExp BIExp_RightShift
               (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
               (BExp_Const (Imm64 3w))) (BExp_Const (Imm64 3w)))
         (BExp_Const (Imm64 0w))”),
    ContractObs
     ("store",
      “BExp_BinPred BIExp_NotEqual
         (BExp_BinExp BIExp_And
            (BExp_BinExp BIExp_RightShift
               (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
               (BExp_Const (Imm64 3w))) (BExp_Const (Imm64 3w)))
         (BExp_Const (Imm64 3w))”)];

val contract_obs_model_div_by0 =
    [ContractObs
     ("div", “BExp_BinPred BIExp_Equal
       (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))
       (BExp_Const (Imm64 0w))”)];

val contract_obs_model_ibex_small =
    contract_obs_model_ct
    @ contract_obs_model_mem_addr_align_bits_4_3
    @ [
    ContractObs
     ("load", “BExp_Den (BVar "POST_OPERAND_0" (BType_Imm Bit64))”),
    ContractObs ("store", “BExp_Den (BVar "OPERAND_0" (BType_Imm Bit64))”)
    ];

val contract_obs_model_ibex_mult_div =
    contract_obs_model_ibex_small
    @ contract_obs_model_div_by0
    @ [
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Const (Imm64 0w))”),
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))
         (BExp_Const (Imm64 0w))”)
    ];

val contract_obs_model_ibex_slice =
    contract_obs_model_tagidx
    @ contract_obs_model_mem_addr_align_bits_4_3
    @ contract_obs_model_div_by0
    @ [
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Const (Imm64 0w))”),
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))
         (BExp_Const (Imm64 0w))”),
    ContractObs
     ("sdiv",
      “BExp_BinPred BIExp_Equal
         (BExp_BinExp BIExp_RightShift
            (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
            (BExp_Const (Imm64 63w))) (BExp_Const (Imm64 1w))”),
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_BinExp BIExp_And
            (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))
            (BExp_Const (Imm64 0xFFFFFFFF00000000w))) (BExp_Const (Imm64 0w))”),
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))”)
    ];

val contract_obs_model_ibex_opt =
    contract_obs_model_rfc
    @ contract_obs_model_silstore
    @ contract_obs_model_tagidx
    @ [
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Const (Imm64 0w))”),
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))
         (BExp_Const (Imm64 0w))”),
    ContractObs
     ("mul",
      “BExp_BinPred BIExp_Equal
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Den (BVar "OPERAND_2" (BType_Imm Bit64)))”)
    ];








local
open bir_programSyntax;
open listSyntax;
open bir_obs_modelLib;
open bir_disasmLib;
open bir_synthLib;

in

fun find_disasm_instr disasm_instrs a =
    List.find (fn disasm_instr { address = addr, ... } => a = addr) disasm_instrs;

fun observe_operand (operand { op_value = op_val, ... }) =
    let val oper = bir_arm_operand_value op_val;
    in
      “BStmt_Observe 2 (BExp_Const (Imm1 1w)) [^oper] HD”
    end;

fun observe_post_operand (operand { op_value = op_val, ... }) =
    let val oper = bir_arm_operand_value op_val;
    in
      “BStmt_Observe 3 (BExp_Const (Imm1 1w)) [^oper] HD”
    end;

fun enable_obs_post_operand opers =
    List.filter (fn (operand { op_type = optype, op_access = opaccess, ... }) =>
		    optype = Reg andalso opaccess = Write) opers;

fun add_obs_operands_w_itype (bb, (disasm_instr { address = a, mnemonic = m, operands = ops, ... })) =
    let
      val (bbl,bbs,bbes) = dest_bir_block bb;
      val bimm = dest_BL_Address bbl;
      val (wsz,wv) = bir_immSyntax.gen_dest_Imm bimm;
      val bba = if wordsSyntax.is_word_literal wv then
		  wordsSyntax.dest_word_literal wv
		else raise ERR "add_obs_operands_w_itype" "can only handle word literals";

      val _ = if bba = a then () else raise ERR "add_obs_operands_w_itype" "block address mismatch";
      val itype = bir_instr_typeLib.instr_type_of_mnemonic m;
      val baddr = bir_immSyntax.mk_Imm_of_num wsz a;

      val (stmt_list, obs_ty) = dest_list bbs;
      val obs_opers = List.map observe_operand ops;
      val obs_post_opers = List.map observe_post_operand (enable_obs_post_operand ops);

      val bb_w_opers = mk_bir_block (bbl, mk_list (obs_opers @ stmt_list @ obs_post_opers, obs_ty), bbes);
    in
      (bb_w_opers, (baddr, itype))
    end;

fun is_halt_block bb =
    let val (_,_,bbes) = dest_bir_block bb;
    in is_BStmt_Halt bbes
    end;

fun gen_bprog_w_opers_and_itypes bprog disasm_instrs =
      let
	val (blocks, ty) = (dest_list o dest_BirProgram) bprog;

	val (blocks, halt_block) =
	  if length blocks = length disasm_instrs then (blocks, NONE)
	  else
	    case rev blocks of
		[] => ([], NONE)
	      | (bb::rest) =>
		if is_halt_block bb andalso length rest = length disasm_instrs then
		  (rev rest, SOME bb)
		else
		  raise ERR "gen_bprog_w_opers_and_itypes" "block and disasm instruction count mismatch";

	val bbs_and_itypes = ListPair.mapEq add_obs_operands_w_itype (blocks, disasm_instrs);
	val (bbs_w_opers, itypes) = ListPair.unzip bbs_and_itypes;

	val full_blocks =
	  case halt_block of
	      NONE => bbs_w_opers
	    | SOME halt_bb => bbs_w_opers@[halt_bb];

	val bprog_w_opers = mk_BirProgram (mk_list (full_blocks, ty));
      in
	(bprog_w_opers, itypes)
      end;


fun add_mem_bounds_pc_obs bprog =
    let
      val obs_model = get_obs_model "pc_only";
      val add_obs = #add_obs obs_model;
      val proginst_fun = proginst_fun_gen (#obs_hol_type obs_model);
      val entry = Arbnum.zero; (* Note: this can also be passed as a parameter, but we don't actually need *)
      val mem_bounds =
	let
	  open wordsSyntax;
	  open experimentsLib;
	  val (mem_base, mem_len) = embexp_params_memory;
	  val mem_max = Arbnum.+ (mem_base, mem_len);
	  val mem_end = (Arbnum.- (Arbnum.- (mem_max, stack_pointer_portion), Arbnum.fromInt 16));
	  val (sp_start, sp_end) = (Arbnum.- (mem_max, stack_pointer_portion),
				    Arbnum.- (mem_max, Arbnum.fromInt 16));
	in
	  if Arbnum.< (Arbnum.+ (mem_base,stack_pointer_portion), Arbnum.- (mem_max,stack_pointer_portion)) then
	      pairSyntax.mk_pair
		(pairSyntax.mk_pair
		   (mk_wordi (embexp_params_cacheable mem_base, 64),
		    mk_wordi (embexp_params_cacheable mem_end, 64)),
		 pairSyntax.mk_pair
		     (mk_wordi (embexp_params_cacheable sp_start, 64),
		      mk_wordi (embexp_params_cacheable sp_end, 64)))
	  else
	    raise ERR "add_mem_bounds_pc_obs" "the experiment memory is not properly set"
	end;
      val bprog_w_obs = add_obs mem_bounds (proginst_fun bprog) entry NONE;
    in
      bprog_w_obs
    end;



fun gen_bir_synth_from_contract bprog instr_types (contract_obs_model: contract_obsmodel) =
      let
	fun gen_bir_synth addr exp =
	  let
	    val (bexp, pos) = bir_operand_helpersLib.bir_exp_replace_operands bprog addr exp;
	  in
	    bir_synth { expr = bexp
		      , idx = Arbnum.zero
		      , addr = addr
		      , pos = pos }
	  end;

	fun gen_bir_synth_list (iaddr,itype) =
	  List.foldr (fn (ContractObs (typ,exp),os) =>
	    if typ = itype then
	      (gen_bir_synth iaddr exp)::os
	    else os) [] contract_obs_model;
      in
	List.concat (List.map gen_bir_synth_list instr_types)
      end;


fun apply_contract_obs_model
	contract_obs_model
	bprog_w_obs
	disasm_instrs
	obs_id =
    let
	val (bprog_w_opers, itypes) =
	    gen_bprog_w_opers_and_itypes bprog_w_obs disasm_instrs;

	val bir_synth_list =
	    gen_bir_synth_from_contract bprog_w_opers itypes contract_obs_model;
	val bprog_w_cobs =
	    bir_scamv_synthLib.repairing bprog_w_opers obs_id bir_synth_list;
    in
	bprog_w_cobs
    end;

local
    open bir_shadow_instrumentationLib;
    open bir_branch_predictionLib;

    val entry             = Arbnum.zero;
    val pipeline_depth    = 25;
    val always_mispredict = true;
in
fun apply_contract_obs_model_cache_speculation bprog_w_obs disasm_instrs obs_id =
    branch_shadow_instrumentation
	obs_only_base_refined
	(apply_contract_obs_model contract_obs_model_ct bprog_w_obs disasm_instrs obs_id)
	entry
	pipeline_depth
	always_mispredict;
end;

fun add_contract_obs_model obs_model_id bprog_w_obs disasm_instrs obs_id =
    case obs_model_id of
        "mem_address_pc"     =>
	apply_contract_obs_model contract_obs_model_ct bprog_w_obs disasm_instrs obs_id
      | "cache_tag_index_pc" =>
	apply_contract_obs_model contract_obs_model_tagidx bprog_w_obs disasm_instrs obs_id
      | "rfc"                =>
	apply_contract_obs_model contract_obs_model_rfc bprog_w_obs disasm_instrs obs_id
      | "silent_store"       =>
	apply_contract_obs_model contract_obs_model_silstore bprog_w_obs disasm_instrs obs_id
      | "mul"                =>
	apply_contract_obs_model contract_obs_model_mul bprog_w_obs disasm_instrs obs_id
      | "ibex_small"         =>
	apply_contract_obs_model contract_obs_model_ibex_small bprog_w_obs disasm_instrs obs_id
      | "ibex_mult_div"      =>
	apply_contract_obs_model contract_obs_model_ibex_mult_div bprog_w_obs disasm_instrs obs_id
      | "ibex_slice"         =>
	apply_contract_obs_model contract_obs_model_ibex_slice bprog_w_obs disasm_instrs obs_id
      | "ibex_opt"           =>
	apply_contract_obs_model contract_obs_model_ibex_opt bprog_w_obs disasm_instrs obs_id
      | "cache_speculation"  =>
	apply_contract_obs_model_cache_speculation bprog_w_obs disasm_instrs obs_id
      | "empty"              =>
	apply_contract_obs_model contract_obs_model_empty bprog_w_obs disasm_instrs obs_id
      | _ => raise ERR "add_contract_obs_model" ("unknown obs_model " ^ PolyML.makestring obs_model_id);


(* TODO: refactoring structures and libraries
- synth/bir_operand_helpersLib.bir_exp_replace_operands
- bir_contract...
- bir_synth structure (probably use a new structure for contracts + bir_scamv_synthLib.repairing)
...
*)
fun add_obs_from_contract bprog disasm_instrs obs_model_id obs_ref ground_truth_id =
    let
	val bprog_w_obs = add_mem_bounds_pc_obs bprog;

	val (obs_id, obs_model_id) =
	    if obs_ref then
		case ground_truth_id of
		    NONE => raise ERR "add_obs_from_contract" "ground truth model not available"
		  | SOME gt_model => (Arbnum.one, gt_model)
	    else
		(Arbnum.zero, obs_model_id);

	val bprog_w_cobs =
	    add_contract_obs_model obs_model_id bprog_w_obs disasm_instrs obs_id;
    in
	bprog_w_cobs
    end;

end

end

end
