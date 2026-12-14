structure bir_operand_helpersLib =
struct

local
  open HolKernel Parse bossLib;;
  open bslSyntax;
  open bir_expSyntax;
  open bir_envSyntax;

  (* error handling *)
  val libname  = "bir_operand_helpersLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

in


  fun extract_obs_operands oper_num count obs_id [] = raise ERR "extract_obs_operands" "obs operand not found"
    | extract_obs_operands oper_num count obs_id (stmt::stmts) =
      let open bir_programSyntax;
	  open listSyntax;
      in
	if is_BStmt_Observe stmt then
	  let val (obsid,_,obss,_) = dest_BStmt_Observe stmt;
	  in
	    if ((Arbnum.toInt o numSyntax.dest_numeral) obsid) = obs_id then
	      if count = oper_num then
		case (dest_list obss) of
		    ([obs],_) => obs
		  | _ => raise ERR "extract_obs_operands" "observation not as expected"
	      else
		extract_obs_operands oper_num (count+1) obs_id stmts
	    else
	      extract_obs_operands oper_num count obs_id stmts
	  end
	else
	  extract_obs_operands oper_num count obs_id stmts
      end

  fun extract_operand oper_num count obs_id stmts =
      extract_obs_operands oper_num count obs_id stmts;

  fun find_operand oper_num bprog pos is_post_oper =
      let
	open bir_programSyntax;
	open listSyntax;

	val (blocks, obs_ty) = (dest_list o dest_BirProgram) bprog;
	val block = List.find (fn bb => let val (bbl,_,_) = dest_bir_block bb;
					in
					  (identical pos (dest_BL_Address bbl))
					end) blocks;
      in
	case block of
	  SOME bb =>
	  let
	    val (_,bbs,_) = dest_bir_block bb;
	    val (stmt_list,_) = (dest_list) bbs;
	    val obs_id = if is_post_oper then 3 else 2;
	  in
	    extract_operand oper_num 0 obs_id stmt_list
	  end
	| NONE => raise ERR "find_operand" "basic block not found"
      end

  fun bir_exp_replace_operands bprog baddr bexp =
      let
	  val op_prefix = "OPERAND_";
	  val op_prefix_sz = String.size op_prefix;
	  val post_op_prefix = "POST_OPERAND_";
	  val post_op_prefix_sz = String.size post_op_prefix;
	  val pos = ref (NONE: int option);

	  fun set_pos expected =
	      case !pos of
		  NONE => pos := SOME expected
		| SOME p => if p = expected then () else raise ERR "bir_exp_replace_operands::set_pos" ("expected " ^ Int.toString expected ^ ", got " ^ Int.toString p);

	  fun replace_operand op_str =
	      let val opnum = String.extract (op_str, op_prefix_sz, NONE);
	      in
		  case (Int.fromString opnum) of
		      SOME n => find_operand n bprog baddr false
		    | NONE => raise ERR "bir_exp_replace_operands::replace_operand" "ill-formed operand (number not found)"
	      end;

	  fun replace_post_operand post_op_str =
	      let val opnum = String.extract (post_op_str, post_op_prefix_sz, NONE);
	      in
		  case (Int.fromString opnum) of
		      SOME n => find_operand n bprog baddr true
		    | NONE => raise ERR "bir_exp_replace_operands::replace_post_operand" "ill-formed operand (number not found)"
	      end;

	  fun bir_exp_replace_operand bexp =
	      if is_BExp_Const bexp then
		  bexp
	      else if is_BExp_Den bexp then
		  let val bvar = dest_BExp_Den bexp;
		      val (varname,_) = dest_BVar_string bvar;
		  in
		      if String.isPrefix op_prefix varname
		      then
			  (set_pos 0;
			   replace_operand varname)
		      else
		      if String.isPrefix post_op_prefix varname
		      then
			  (set_pos 1;
			   replace_post_operand varname)
		      else
			  (set_pos 0;
			   bexp)
		  end
	      else if is_BExp_Cast bexp then
		  let val (bc,be,sz) = dest_BExp_Cast bexp;
		  in
		      bcast bc sz (bir_exp_replace_operand be)
		  end
	      else if is_BExp_UnaryExp bexp then
		  let val (buop,be) = dest_BExp_UnaryExp bexp;
		  in
		      bunexp buop (bir_exp_replace_operand be)
		  end
	      else if is_BExp_BinExp bexp then
		  let val (bop,be1,be2) = dest_BExp_BinExp bexp;
		  in
		      bbinexp bop ((bir_exp_replace_operand be1), (bir_exp_replace_operand be2))
		  end
	      else if is_BExp_BinPred bexp then
		  let val (bp,be1,be2) = dest_BExp_BinPred bexp;
		  in
		      bbinpred bp ((bir_exp_replace_operand be1), (bir_exp_replace_operand be2))
		  end
	      else if is_BExp_IfThenElse bexp then
		  let val (bec,bet,bef) = dest_BExp_IfThenElse bexp;
		  in
		      bite
			  (bir_exp_replace_operand bec,
			   bir_exp_replace_operand bet,
			   bir_exp_replace_operand bef)
		  end
	      else if is_BExp_Load bexp then
		  let val (bemem,beaddr,endi,sz) = dest_BExp_Load bexp;
		  in
		      bload
			  (bir_exp_replace_operand bemem)
			  (bir_exp_replace_operand beaddr)
			  endi
			  sz
		  end
	      else if is_BExp_Store bexp then
		  let val (bemem,beaddr,endi,beval) = dest_BExp_Store bexp;
		  in
		      bstore
			  (bir_exp_replace_operand bemem)
			  (bir_exp_replace_operand beaddr)
			  endi
			  (bir_exp_replace_operand beval)
		  end
	      else
		  raise ERR "bir_exp_replace_operands::bir_exp_replace_operand" ("unknown BIR expression: " ^ (term_to_string bexp));


	  val bexp = bir_exp_replace_operand bexp;
	  val pos = case !pos of
			SOME p => p
		      | NONE => raise ERR "bir_exp_replace_operands" "pos not available";
      in
	  (bexp, pos)
      end;

end

end
