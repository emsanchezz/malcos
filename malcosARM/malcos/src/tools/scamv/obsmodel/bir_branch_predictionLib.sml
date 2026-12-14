structure bir_branch_predictionLib :> bir_branch_predictionLib =
struct

open HolKernel boolLib liteLib simpLib Parse bossLib bslSyntax;

  (* error handling *)
  val libname  = "bir_branch_predictionLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

local

open bir_programSyntax listSyntax;
open bir_program_labelsTheory;
open bir_expSyntax;
open bir_envSyntax;
open bir_valuesSyntax;
open bir_immSyntax;
open bir_block_collectionLib;
open bir_shadow_instrumentationLib;

in

fun mk_branch_mispredict_var n =
    bvar ("mispredict_" ^ (Int.toString n)) “BType_Imm Bit1”;

fun mk_branch_prediction_block_estmt always_mispredict mispredict_counter estmt =
    if is_BStmt_Halt estmt then estmt
    else if is_BStmt_Jmp estmt then estmt
    else if is_BStmt_CJmp estmt then
	let
	    val (cnd_tm, lblet_tm, lblef_tm) = dest_BStmt_CJmp estmt;

	    val reverse_cnd = bnot cnd_tm;

	    val branch_prediction_cnd =
		if always_mispredict then reverse_cnd
		else
		    let
			val mispredict_i = mk_branch_mispredict_var (!mispredict_counter);
			val _ = mispredict_counter := (!mispredict_counter) + 1;
		    in
			bxor (bden mispredict_i, reverse_cnd)
		    end;
	in
	    mk_BStmt_CJmp (branch_prediction_cnd, lblet_tm, lblef_tm)
	end
    else
	raise ERR "mk_branch_prediction_block_estmt" "unknown bir end statement";

fun mk_branch_prediction_block always_mispredict mispredict_counter block =
    let
	val (bbl,bbs,bbes) = dest_bir_block block;

	val branch_prediction_bbes =
	    mk_branch_prediction_block_estmt always_mispredict mispredict_counter bbes;
    in
	mk_bir_block (bbl, bbs, branch_prediction_bbes)
    end;

fun branch_instrumentation prog entry depth always_mispredict =
    let
	val (blocks, obs_ty) = dest_list (dest_BirProgram prog);

	val mispredict_counter = ref 0;

	val branch_prediction_blocks =
	    List.map (mk_branch_prediction_block always_mispredict mispredict_counter) blocks;

	val branch_prediction_prog =
	    mk_BirProgram (mk_list (branch_prediction_blocks, obs_ty));
    in
	branch_prediction_prog
    end;


fun swap_cnd_cjmp_shadow_blocks shadow_blocks cjmp_addrs =
    let val cjmp_to_swap = List.map
			       (fn addr =>
				   ("0x"^(Arbnum.toHexString o Arbnum.fromInt) addr)^"*")
			       cjmp_addrs;
	fun check_block bb =
	    let val (bbl,bbs,bbes) = dest_bir_block bb;
		fun change_cnd () =
		    let
			val bbla = dest_BL_Label_string bbl;
		    in
			if List.exists (fn bba => bba=bbla) cjmp_to_swap
			then
			    let val (cnd,lblet,lblef) = if is_BStmt_CJmp bbes
							then dest_BStmt_CJmp bbes
							else raise ERR "swap_cnd_cjmp_shadow_blocks" "defined address is not a conditional branch"
				val fixed_cnd = bnot cnd;
			    in
				mk_bir_block (bbl,bbs,mk_BStmt_CJmp (fixed_cnd,lblet,lblef))
			    end
			else bb
		    end
	    in
		if is_BL_Label bbl
		then
		    change_cnd ()
		else raise ERR "swap_cnd_cjmp_shadow_blocks" "wrong shadow address type"
	    end

    in
	List.map check_block shadow_blocks
    end

fun mk_branch_link_target target block =
    let
	val (tm_lbl, tm_stmts, tm_last_stmt) = dest_bir_block block;
	val estmt_shadow =
	    if is_BStmt_Jmp tm_last_stmt then
		if identical tm_lbl target then
		    let
			val e = dest_BStmt_Jmp tm_last_stmt
		    in
			mk_BStmt_Jmp (mk_shadow_blabelexp e)
		    end
		else
		    tm_last_stmt
	    else
		if is_BStmt_CJmp tm_last_stmt then
		    let
			val (cnd_tm, lblet_tm, lblef_tm) = dest_BStmt_CJmp tm_last_stmt;
		    in
			if identical tm_lbl target then
			    (* make shadow address only for the true target of the predecessor block *)
			    mk_BStmt_CJmp (cnd_tm, mk_shadow_blabelexp lblet_tm, (* mk_shadow_blabelexp *) lblef_tm)
			else
			    tm_last_stmt
		    end
		else
		    if is_BStmt_Halt tm_last_stmt then
			tm_last_stmt
		    else
			raise ERR "mk_branch_link_target" ("unknown bir end statement: " ^ (term_to_string tm_last_stmt))
    in
	mk_bir_block (tm_lbl, tm_stmts, estmt_shadow)
    end

fun mk_shadow_estmt always_mispredict mispredict_counter estmt =
    if is_BStmt_Halt estmt then estmt
    (*let
	 val e = dest_BStmt_Halt estmt;
	 val v = dest_BExp_Const e;
	 val addr = mk_BL_Address v;
     in
	 mk_BStmt_Jmp ((mk_BLE_Label o mk_shadow_addr) addr)
     end*)
    else if is_BStmt_Jmp estmt then
	let
	    val e = dest_BStmt_Jmp estmt;
	in
	    mk_BStmt_Jmp (mk_shadow_blabelexp e)
	end
    else if is_BStmt_CJmp estmt then
	let
	    val (cnd_tm, lblet_tm, lblef_tm) = dest_BStmt_CJmp estmt;
	    val reverse_cnd = bnot (primed_term cnd_tm);

	    val branch_prediction_cnd =
		if always_mispredict then reverse_cnd
		else
		    let
			val mispredict_i = mk_branch_mispredict_var (!mispredict_counter);
			val _ = mispredict_counter := (!mispredict_counter) + 1;
		    in
			bxor (bden mispredict_i, reverse_cnd)
		    end;
	in
	    mk_BStmt_CJmp (branch_prediction_cnd, mk_shadow_blabelexp lblet_tm, mk_shadow_blabelexp lblef_tm)
	end
    else
	raise ERR "mk_shadow_estmt" "unknown bir end statement"

fun mk_shadow_block always_mispredict mispredict_counter block =
    let
	val (tm_lbl, tm_stmts, tm_last_stmt) = dest_bir_block block;
	val (stmt_list, obs_ty) = (dest_list) tm_stmts;
	val lbl_shadow =  mk_shadow_label tm_lbl;
	val stmts_starred = map primed_term stmt_list;
	val estmt_shadow = mk_shadow_estmt always_mispredict mispredict_counter tm_last_stmt;
    in
	mk_bir_block (lbl_shadow, mk_list (stmts_starred, obs_ty), estmt_shadow)
    end

fun mk_shadow_prog obs_fun bprog bl_dict target ptarget depth always_mispredict =
    let
	val (blocks, obs_ty) = (dest_list o dest_BirProgram) bprog;

	val mispredict_counter = ref 0;

	val shadow_block_fun =
	    ((mk_shadow_block always_mispredict mispredict_counter) o (snd o dest_eq o concl o EVAL));

	val shadow_blocks =
	    nub_with (fn (x,y) => identical x y)
		     (extract_shadow_blocks shadow_block_fun depth target target bl_dict);

	val shadow_blocks_w_refobs = add_obs_refined obs_fun shadow_blocks;

	val bvars_all = nub_with (uncurry identical) (List.concat (map bir_vars shadow_blocks_w_refobs));
	val bvars =
	    List.filter (fn bvar =>
			    let val (var_n,bvar_ty) = dest_BVar_string bvar;
			    in not (is_BType_Imm1 bvar_ty andalso
				    String.isPrefix "mispredict_" var_n) end) bvars_all;

	val preamble = save_shadow_state bvars;
	val complete_shadow_blocks = add_preamble_to_first_block preamble shadow_blocks_w_refobs;

	val link_blocks = map (fn b => mk_branch_link_target ptarget ((rand o concl) (EVAL b))) blocks;

    (* val list_cjmp_to_swap = [0x4000ac, 0x4000d8, 0x4000ec]; *)
    (* val fixed_blocks = swap_cnd_cjmp_shadow_blocks complete_shadow_blocks list_cjmp_to_swap; *)
    in
	mk_BirProgram (mk_list (link_blocks@complete_shadow_blocks, obs_ty))
    end

fun branch_shadow_instrumentation obs_fun prog entry depth always_mispredict =
    let
	val bl_dict = gen_block_dict prog;
	val blocks = fst (dest_list (dest_BirProgram prog));

	fun map_pair f (x,y) = (f x, f y);

	fun get_targets block =
	    let val (bbl, _, bbes) = dest_bir_block block
	    in if is_BStmt_CJmp bbes
	       then let val (_,left,right) = dest_BStmt_CJmp bbes
		    in SOME (left,right)
		    end
	       else NONE
	    end;
	fun block_filter block =
	    case get_targets block of
                SOME (left,right) =>
                is_BLE_Label left
                andalso is_BLE_Label right
                andalso not (identical left right)
	      | NONE => false;
	fun get_block_label block =
	    let val (lbl,_,_) = dest_bir_block block
	    in (rand o concl) (EVAL lbl) end;
	val targets = List.map get_block_label (List.filter block_filter blocks);
	val (target, pred_target) =
	    (* NOTE: now we target the first conditional branch *)
	    case targets of
		(t::_) => (t, get_block_label (get_cjmp_predecessors t blocks))
	      | _ => raise ERR "branch_shadow_instrumentation" "no target branch found";
    in
	if depth < 1
	then
	    raise ERR "branch_shadow_instrumentation" "the depth cannot be less than 1"
	else
	    mk_shadow_prog obs_fun prog bl_dict target pred_target depth always_mispredict
    end

end (* local *)

end (* struct *)
