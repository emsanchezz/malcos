structure bir_st2ldLib :> bir_st2ldLib =
struct

open HolKernel boolLib liteLib simpLib Parse bossLib bslSyntax optionLib;

  (* error handling *)
  val libname  = "bir_st2ldLib"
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



local
    open bir_expTheory bir_expSyntax;
    open bir_interval_expTheory;
    open bir_typing_expTheory;

    open bir_exp_immTheory;
    open bir_exp_memTheory;

  fun type_of_bir_exp_CONV term =
    (* Manual test
    val term = ``
      BExp_BinExp BIExp_Plus
        (BExp_Const (Imm32 20w))
        (BExp_Const (Imm32 22w))
    ``;
    val thm = type_of_bir_exp_CONV ``type_of_bir_exp ^term``;
    *)
    let
      open bir_immTheory
      open bir_valuesTheory
      open bir_envTheory
      open bir_exp_memTheory
      open bir_bool_expTheory
      open bir_extra_expsTheory
      open bir_nzcv_expTheory
      val type_of_bir_exp_thms = [
        type_of_bir_exp_def,
        bir_var_type_def,
        bir_type_is_Imm_def,
        type_of_bir_imm_def,
        BExp_Aligned_type_of,
        BExp_unchanged_mem_interval_distinct_type_of,
        bir_number_of_mem_splits_REWRS,
        BType_Bool_def,
        bir_exp_true_def,
        bir_exp_false_def,
        BExp_MSB_type_of,
        BExp_nzcv_ADD_DEFS,
        BExp_nzcv_SUB_DEFS,
        n2bs_def,
        BExp_word_bit_def,
        BExp_Align_type_of,
        BExp_ror_type_of,
        BExp_LSB_type_of,
        BExp_word_bit_exp_type_of,
        BExp_ADD_WITH_CARRY_type_of,
        BExp_word_reverse_type_of,
        BExp_ror_exp_type_of
      ]
      val conv = SIMP_CONV (srw_ss()) type_of_bir_exp_thms
    in
      conv term
    end
      handle e => raise wrap_exn "type_of_bir_exp_CONV" e;

in
fun bir_type_of term =
    let
      val type_o_thm = type_of_bir_exp_CONV ``type_of_bir_exp ^term``
      val type_o_tm = (snd o dest_eq o concl) type_o_thm
    in
      dest_some type_o_tm
    end
      handle e => raise wrap_exn "bir_type_of" e;
end;


fun mk_bir_or_chain _ [] = raise ERR "mk_bir_or_chain" "error: empty list"
  | mk_bir_or_chain f [x] = f x
  | mk_bir_or_chain f (x::xs) =
    bor (f x, (mk_bir_or_chain f xs));



fun update_store_buffer bs_entries bs_entry_sz_t st_addr st_val =
    let
	val bs_entry_sz = bir_immSyntax.size_of_bir_immtype_t bs_entry_sz_t;

	fun update_bs_entries xs =
	    let
		fun mk_new_assign (a1,v1) (a2,v2) =
		    [inst [Type.alpha |-> Type`:bir_val_t`]
			  (mk_BStmt_Assign (a2, bden a1)),
		     inst [Type.alpha |-> Type`:bir_val_t`]
			  (mk_BStmt_Assign (v2, bden v1))];

		fun shift_entries (x1::x2::xs) = (shift_entries (x2::xs)) @ mk_new_assign x1 x2
		  | shift_entries _ = [];
	    in
		(shift_entries xs)
	    end;

	val bs_entries_upds_assigns =
	    update_bs_entries bs_entries;

	val (first_bs_entry_addr, first_bs_entry_val) =
	    case bs_entries of
		(a,v)::_ => (a,v)
	      | [] => raise ERR "update_store_buffer" "empty list";

	val store_buff_new_entry_assign =
	    [inst [Type.alpha |-> Type`:bir_val_t`]
		  (mk_BStmt_Assign (first_bs_entry_addr, st_addr)),
	     inst [Type.alpha |-> Type`:bir_val_t`]
		  (mk_BStmt_Assign (first_bs_entry_val, st_val))]

    in
	bs_entries_upds_assigns @ store_buff_new_entry_assign
    end;

fun mk_st2ld_mispredict_var n =
    bvar ("mispredict_" ^ (Int.toString n)) “BType_Imm Bit1”;

fun mk_st2ld_bassign_stmts bs_entries bs_entry_sz_t always_mispredict mispredict_counter stmt =
    let
	val _ = if is_BStmt_Assign stmt then () else
		raise ERR "mk_st2ld_bassign_stmts" "expected an assign statement";
	val (bvar,bexp) = dest_BStmt_Assign stmt;

	fun mk_st2ld_ldst_stmts bexp =

	    if is_BExp_Load bexp then
		let
		    val (bmem,baddr,bendi,bsz) = dest_BExp_Load bexp;

		    val mk_st2ld_mispredict_cond =
			if always_mispredict then
			    (fn addr_match => addr_match)
			else
			    let
				val mispredict_i = mk_st2ld_mispredict_var (!mispredict_counter);
				val _ = mispredict_counter := (!mispredict_counter) + 1;
			    in
				(fn addr_match => band (bden mispredict_i, addr_match))
			    end;

		    fun mk_st2ld_ld [] = raise ERR "mk_st2ld_bassign_stmts::mk_st2ld_ld" "error"
		      | mk_st2ld_ld [(a,v)] =
			bite (mk_st2ld_mispredict_cond (beq (bden a, baddr)), bden v, bexp)
		      | mk_st2ld_ld ((a,v)::xs) =
			bite (mk_st2ld_mispredict_cond (beq (bden a, baddr)), bden v, (mk_st2ld_ld xs));

		    val st2ld_ld = mk_st2ld_ld bs_entries;

		    val st2ld_ld_bassign =
			inst [Type.alpha |-> Type`:bir_val_t`]
			     (mk_BStmt_Assign (bvar, st2ld_ld));

		    val st2ld_ld_stmts = [st2ld_ld_bassign];
		in
		    (st2ld_ld_stmts)
		    @ (mk_st2ld_ldst_stmts bmem)
		    @ (mk_st2ld_ldst_stmts baddr)
		end

	    else if is_BExp_Store bexp then
		let
		    val (bmem,baddr,bendi,bval) = dest_BExp_Store bexp;

		    val sz_bval = dest_BType_Imm (bir_type_of bval);
		    val old_val = bload bmem baddr bendi sz_bval;

		    val _ = if identical sz_bval bs_entry_sz_t then () else raise ERR "mk_st2ld_bassign_stmts" ("store value size " ^ (term_to_string sz_bval) ^ "and buffer entry size " ^ (term_to_string bs_entry_sz_t) ^ "mismatch");

		    val bs_updated =
			update_store_buffer bs_entries bs_entry_sz_t baddr old_val;

		    val st2ld_st_stmts =
			bs_updated @ [stmt];
		in
		    st2ld_st_stmts
		    @ (mk_st2ld_ldst_stmts bmem)
		    @ (mk_st2ld_ldst_stmts baddr)
		    @ (mk_st2ld_ldst_stmts bval)
		end

	    else if is_BExp_Cast bexp then
		let val (bc,be,sz) = dest_BExp_Cast bexp;
		in
		    mk_st2ld_ldst_stmts be
		end

	    else if is_BExp_UnaryExp bexp then
		let val (buop,be) = dest_BExp_UnaryExp bexp;
		in
		    mk_st2ld_ldst_stmts be
		end

	    else if is_BExp_BinExp bexp then
		let val (bop,be1,be2) = dest_BExp_BinExp bexp;
		in
		    mk_st2ld_ldst_stmts be1
		    @ mk_st2ld_ldst_stmts be2
		end

	    else if is_BExp_BinPred bexp then
		let val (bp,be1,be2) = dest_BExp_BinPred bexp;
		in
		    mk_st2ld_ldst_stmts be1
		    @ mk_st2ld_ldst_stmts be2
		end

	    else if is_BExp_MemEq bexp then
		let val (be1,be2) = dest_BExp_MemEq bexp;
		in
		    mk_st2ld_ldst_stmts be1
		    @ mk_st2ld_ldst_stmts be2
		end

	    else if is_BExp_IfThenElse bexp then
		let val (bec,bet,bef) = dest_BExp_IfThenElse bexp;
		in
		    mk_st2ld_ldst_stmts bec
		    @ mk_st2ld_ldst_stmts bet
		    @ mk_st2ld_ldst_stmts bef
		end

	    else
		[];

    in
	case (mk_st2ld_ldst_stmts bexp) of
	    [] => [stmt]
	  | st2ld_stmts => st2ld_stmts
    end;

fun mk_st2ld_stmts _ _ _ _ [] = []
  | mk_st2ld_stmts bs_entries bs_entry_sz_t am mc (stmt::stmts) =
    if is_BStmt_Assign stmt then
	let
	    val st2ld_stmts =
		mk_st2ld_bassign_stmts bs_entries bs_entry_sz_t am mc stmt;
	in
	    (st2ld_stmts @ (mk_st2ld_stmts bs_entries bs_entry_sz_t am mc stmts))
	end
    else
	(stmt :: (mk_st2ld_stmts bs_entries bs_entry_sz_t am mc stmts));

fun mk_st2ld_block bs_entries bs_entry_sz_t am mc block =
    let
	val (bbl,bbs,bbes) = dest_bir_block block;
	val (stmts,obs_ty) = dest_list bbs;

	val st2ld_stmts =
	    mk_st2ld_stmts bs_entries bs_entry_sz_t am mc stmts;
    in
	mk_bir_block (bbl, mk_list(st2ld_stmts, obs_ty), bbes)
    end;

fun mk_st2ld_init_state bs_entries bs_entry_sz_t =
    let
	val bs_entry_sz =
	    bir_immSyntax.size_of_bir_immtype_t bs_entry_sz_t;

	val reset_entry = bconstii bs_entry_sz 0;

	fun reset_bs_entry (entry_addr_var, entry_val_var) =
	    [inst [Type.alpha |-> Type`:bir_val_t`]
		  (mk_BStmt_Assign (entry_addr_var, reset_entry)),
	     inst [Type.alpha |-> Type`:bir_val_t`]
		  (mk_BStmt_Assign (entry_val_var, reset_entry))];

	val bs_entries_reset =
	    List.concat (List.map reset_bs_entry bs_entries);
    in
	bs_entries_reset
    end;

fun mk_buff_st_entry bs_entry_sz_t n =
    let
	val bs_entry_addr =
	    bvar ("BS_addr_" ^ (Int.toString n)) (“BType_Imm ^bs_entry_sz_t”);
	val bs_entry_val =
	    bvar ("BS_old_val_" ^ (Int.toString n)) (“BType_Imm ^bs_entry_sz_t”);
    in
	(bs_entry_addr, bs_entry_val)
    end;

fun mk_st2ld_blocks always_mispredict preamble blocks =
    let
	val buff_st_entry_sz_t = bir_immtype_t_of_size 64;
	val buff_st_num_entries = 4;
	val buff_st_entries = List.tabulate (buff_st_num_entries, mk_buff_st_entry buff_st_entry_sz_t);

	val mispredict_counter = ref 0;

	val st2ld_blocks =
	    List.map (mk_st2ld_block buff_st_entries buff_st_entry_sz_t always_mispredict mispredict_counter) blocks;

	val bs_init_state_stmts =
	    mk_st2ld_init_state buff_st_entries buff_st_entry_sz_t;

	val st2ld_blocks_w_state =
	    add_preamble_to_first_block (preamble@bs_init_state_stmts) st2ld_blocks;

    in
	st2ld_blocks_w_state
    end;

fun mk_st2ld_link_target target bvars_mem blocks =
    let
	fun not_starred_bvar bvar =
	    let val (bvar_n, bvar_ty) = dest_BVar_string bvar;
		val var_char = String.explode bvar_n;
	    in
		if last var_char = #"*" then
		    (mk_BVar_string
			 (String.implode (List.take (var_char, (List.length var_char)-1)),
			  bvar_ty))
		else
		    raise ERR "mk_st2ld_link_target::not_starred_bvar" "a starred variable was expected"
	    end

	val st2ld_old_mem =
	    map (fn bvar =>
		    inst [Type.alpha |-> Type`:bir_val_t`]
			 (mk_BStmt_Assign (bvar, bden (not_starred_bvar bvar)))) bvars_mem;

	fun mk_st2ld_link_block block =
	    let
		val (tm_lbl, tm_stmts, tm_last_stmt) = dest_bir_block block;

		val (stmts, estmt_shadow) =
		    if is_BStmt_Jmp tm_last_stmt then
			if identical tm_lbl target then
			    let
				val (stmts, obs_ty) = dest_list tm_stmts;
				val new_stmts = mk_list(st2ld_old_mem@stmts, obs_ty);
			    in
				(new_stmts, mk_BStmt_Jmp (mk_BLE_Label (mk_shadow_addr tm_lbl)))
			    end
			else
			    (tm_stmts, tm_last_stmt)
		    else if is_BStmt_CJmp tm_last_stmt then
			(tm_stmts, tm_last_stmt)
		    else if is_BStmt_Halt tm_last_stmt then
			(tm_stmts, tm_last_stmt)
		    else
			raise ERR "mk_st2ld_link_target::mk_st2ld_link_block" ("unknown bir end statement: " ^ (term_to_string tm_last_stmt));
	    in
		mk_bir_block (tm_lbl, stmts, estmt_shadow)
	    end
    in
	map mk_st2ld_link_block blocks
    end;

fun mk_shadow_estmt estmt =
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
	in
	    mk_BStmt_CJmp (primed_term cnd_tm,
			   mk_shadow_blabelexp lblet_tm,
			   mk_shadow_blabelexp lblef_tm)
	end
    else
	raise ERR "mk_shadow_estmt" "unknown bir end statement";

fun mk_shadow_block block =
    let
	val (tm_lbl, tm_stmts, tm_last_stmt) = dest_bir_block block;
	val (stmt_list, obs_ty) = (dest_list) tm_stmts;
	val lbl_shadow =  mk_shadow_label tm_lbl;
	val stmts_starred = map primed_term stmt_list;
	val estmt_shadow = mk_shadow_estmt tm_last_stmt;
    in
	mk_bir_block (lbl_shadow, mk_list (stmts_starred, obs_ty), estmt_shadow)
    end;

fun get_st2ld_start_address blocks =
    let
	fun get_target block =
            let val (_,bbs,_) = dest_bir_block block;
		val (stmt_list,_) = dest_list bbs;
            in
		List.find (fn stmt =>
			      if is_BStmt_Assign stmt then
				  let
				      val exp = (snd o dest_BStmt_Assign) stmt;
				  in is_BExp_Store exp
				  end
			      else false)
			  stmt_list
            end;

	fun get_block_label block =
            let val (lbl,_,_) = dest_bir_block block
            in (rand o concl) (EVAL lbl) end;
    in
	case List.find (isSome o get_target) blocks of
	    SOME bb =>
	    (case get_bir_successors bb of
		 [SOME succ] => (get_block_label bb, succ)
	       | _ => raise ERR "get_st2ld_start_address" "successor not found")
	  | NONE => raise ERR "get_st2ld_start_address" "no store was found"
    end;

fun st2ld_instrumentation prog entry depth always_mispredict =
    let
	val (blocks, obs_ty) = dest_list (dest_BirProgram prog);

	val st2ld_blocks =
	    mk_st2ld_blocks always_mispredict [] blocks;

	val st2ld_prog =
	    mk_BirProgram (mk_list (st2ld_blocks, obs_ty));
    in
	st2ld_prog
    end;

fun st2ld_shadow_instrumentation obs_fun prog entry depth always_mispredict =
    let
	val _ = if depth < 1 then
		    raise ERR "st2ld_shadow_instrumentation" "the depth cannot be less than 1" else ();

	val bl_dict = gen_block_dict prog;
	val (blocks, obs_ty) = dest_list (dest_BirProgram prog);

	val (target, target_successor) = get_st2ld_start_address blocks;

	val shadow_block_fun = (mk_shadow_block o (snd o dest_eq o concl o EVAL));

	val shadow_blocks =
	    nub_with (fn (x,y) => identical x y)
		     (extract_shadow_blocks shadow_block_fun depth target target_successor bl_dict);

	val bvars =
	    nub_with (uncurry identical) (List.concat (map bir_vars shadow_blocks));
	val (bvars_no_mem, bvars_mem) =
	    List.partition (fn bvar =>
			let val (_,bvar_ty) = dest_BVar bvar;
			in not (is_BType_Mem bvar_ty) end) bvars;

	val shadow_state = save_shadow_state bvars_no_mem;

	val st2ld_shadow_blocks =
	    mk_st2ld_blocks always_mispredict shadow_state shadow_blocks;
	val st2ld_shadow_blocks_w_refobs =
	    add_obs_refined obs_fun st2ld_shadow_blocks;

	val st2ld_link_blocks =
	    mk_st2ld_link_target target bvars_mem blocks;

	val st2ld_prog =
	    mk_BirProgram (mk_list (st2ld_link_blocks@st2ld_shadow_blocks_w_refobs, obs_ty));
    in
	st2ld_prog
    end;


(*

val (_,prog_test,_,_) =
bir_prog_genLib.prog_gen_store_fromlines
[
	"str x1, [x2, x28, lsl #3]",
	"ldr x4, [x3, x1]",
	"ldr x6, [x5, x4]"
]
();

val obs_type = ``:bir_val_t``;
val prog_test = inst [Type`:'obs_type` |-> obs_type] prog_test;
val prog = rand (concl (EVAL ``add_obs_mem_addr_pc_armv8 ^mem_bounds ^prog_test``));
val obs_fun = obs_all_refined;

st2ld_shadow_instrumentation obs_fun prog Arbnum.zero 10;

*)


end (* local *)

end (* struct *)
