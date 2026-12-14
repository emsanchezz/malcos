structure bir_shadow_instrumentationLib :> bir_shadow_instrumentationLib =
struct

open HolKernel boolLib liteLib simpLib Parse bossLib bslSyntax;

  (* error handling *)
  val libname  = "bir_shadow_instrumentationLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

val shadow_begin_fencepost = beq (bconst64 41, bconst64 41);
val shadow_end_fencepost = beq (bconst64 42, bconst64 42);

fun problem_gen fname t msg = 
    raise ERR fname (msg ^ (term_to_string t));

local
open bir_programSyntax;
open bir_program_labelsTheory;
open bir_block_collectionLib;
open bir_cfgLib;
open bir_expSyntax bir_immSyntax bir_envSyntax bir_exp_immSyntax bir_exp_memSyntax;
open bir_valuesSyntax;
open wordsSyntax;

in


    type 'a stack = 'a list;
    val empty = [];
    val is_empty = null;
    fun push x s = x :: s;
    fun pop (x :: s) = (x,s);

    fun mk_key_from_address64 i addr = (mk_BL_Address o bir_immSyntax.mk_Imm64 o wordsSyntax.mk_word) (addr, Arbnum.fromInt i);

    fun get_bir_successors bb =
	let
	  fun get_bir_addr s =
	    if is_BLE_Label s then
                SOME (dest_BLE_Label s)
            else NONE
          val (_, _, bbes) = dest_bir_block bb;
	  val successor =
              if is_BStmt_Jmp bbes then
                let val s = dest_BStmt_Jmp bbes
                in [get_bir_addr s]
                end
	      else 
                if is_BStmt_CJmp bbes then
		  ((fn (_, t1, t2) => [get_bir_addr t1, get_bir_addr t2]) (dest_BStmt_CJmp bbes))
		else
		  [NONE]
	in successor end;

    fun get_cjmp_predecessors baddr blocks =
	let
	  val predecessors = List.filter
				 (fn bb =>
				     let
				       val (_,_,bbes) = dest_bir_block bb;
				       val jaddr = if is_BStmt_Jmp bbes then
						       let val bbesl = dest_BStmt_Jmp bbes;
						       in
							 if is_BLE_Label bbesl then
							   SOME (dest_BLE_Label bbesl)
							 else NONE
						       end
						   else
						     if is_BStmt_CJmp bbes then
						       let val (_,bbeslt1,_) = dest_BStmt_CJmp bbes;
						       in
							 if is_BLE_Label bbeslt1 then
							   SOME (dest_BLE_Label bbeslt1)
							 else NONE
						       end
						     else
						       NONE
				     in
				       isSome jaddr andalso identical (valOf jaddr) baddr
				     end) blocks;
	in
	  case predecessors of
	    [p] => p
	  | (p::ps) => raise ERR "get_cjmp_predecessors" "more than one predecessor"
	  | _ => raise ERR "get_cjmp_predecessors" "predecessor not found"
	end;

    fun get_predecessors baddr blocks =
	let
	    fun matches_target addr =
		is_BLE_Label addr andalso identical (dest_BLE_Label addr) baddr
	in
	    List.filter (fn bb =>
			    let val (_,_,bbes) = dest_bir_block bb
			    in
				if is_BStmt_Jmp bbes then
				    matches_target (dest_BStmt_Jmp bbes)
				else if is_BStmt_CJmp bbes then
				    let val (_,t1,t2) = dest_BStmt_CJmp bbes in
					matches_target t1 orelse
					matches_target t2
				    end
				else
				    false
			    end) blocks
	end;

    (* single entry recursion, stop at first revisit or exit *)
    fun traverse_graph (g:cfg_graph) entry visited acc callstack =
	let
	    val n = lookup_block_dict_value (#CFGG_node_dict g) entry "traverse_graph" "n";
	    val targets = #CFGN_targets n;
	    val descr_o = #CFGN_hc_descr n;
	    val n_type  = #CFGN_type n;

	    val callstack = if cfg_nodetype_is_call n_type
			    then case n_type of
				     CFGNT_Call [e] => push (mk_BL_Address e) callstack
				   | _ => raise ERR "callstack" "more than one call address"
			    else callstack;

	    val acc_new = (if cfg_node_type_eq (n_type, CFGNT_CondJump) then [entry] else [])@acc;
	    val targets_to_visit = List.filter (fn x => List.all (fn y => not (identical x y)) visited) targets;
	in
	    if List.null targets andalso ((not o is_empty) callstack)
	    then
		let val (addr, rest) = pop callstack
		in
		List.foldr (fn (entry',(visited',acc')) => traverse_graph g entry' visited' acc' rest) 
		       (entry::visited, acc_new) 
		       ([addr]@targets_to_visit)
		end
	    else 
		List.foldr (fn (entry',(visited',acc')) => traverse_graph g entry' visited' acc' callstack) 
		       (entry::visited, acc_new) 
		       targets_to_visit
	end;

    fun traverse_graph_branch (g:cfg_graph) depth  entry visited acc =
	let
	    val n = lookup_block_dict_value (#CFGG_node_dict g) entry "traverse_graph" "n";
	    val targets = #CFGN_targets n;
	    val descr_o = #CFGN_hc_descr n;
	    val n_type  = #CFGN_type n;

	    val (targets_to_visit, acc_new) = 
		if (cfg_node_type_eq (n_type, CFGNT_CondJump)) orelse (depth = 0) 
		then ([], (if cfg_node_type_eq (n_type, CFGNT_CondJump) then [entry] else [])@acc)
		else (List.filter (fn x => List.all (fn y => not (identical x y)) visited) targets,
		      (if cfg_node_type_eq (n_type, CFGNT_CondJump) then [entry] else [])@acc)
	in

	    List.foldr (fn(entry',(visited',acc')) => traverse_graph_branch g (depth-1) entry' visited' acc') 
		       (entry::visited, acc_new) 
		       targets_to_visit
	end;

    (* given a branch, extract the statements of that branch as a list *)
    fun extract_branch_stmts depth branch bl_dict =
        let
          open listSyntax
          val dest_list_ignore_type = fst o dest_list;
          fun extract_stmts_from_lbl lbl =
              let open bir_programSyntax;
                  val block = Redblackmap.find (bl_dict, lbl)
                  val (_, statements, _) = dest_bir_block block;
                  (* statements is a HOL list of BIR statements *)
              in statements end;
	  fun get_bir_successors bb =
	      let
		val (_, _, bbes) = dest_bir_block bb;
	        val successor =
		  if is_BStmt_Jmp bbes then
                    let val s = dest_BStmt_Jmp bbes
                    in if is_BLE_Label s then
			 SOME (dest_BLE_Label s)
                       else NONE
                    end
		  else 
                    NONE
	      in successor end;

          val first_block = Redblackmap.find (bl_dict, branch)

          fun collect_blocks 0 block = [block]
            | collect_blocks n block =
              case get_bir_successors block of
                  NONE => [block]
                | SOME lbl =>
                  let val b = Redblackmap.find (bl_dict, lbl)
                  in
                    block :: collect_blocks (n-1) b
                  end;
          fun get_block_label block =
              let val (lbl,_,_) = dest_bir_block block
              in (rand o concl) (EVAL lbl) end;

          val blocks = collect_blocks (depth-1) first_block;
          val branch_labels = List.map get_block_label blocks;
          val stmts = List.map (dest_list_ignore_type o extract_stmts_from_lbl) branch_labels;
        in
          List.concat stmts
        end;

  fun update_node_guess_type_call bl_dict fun_entry_lbl_tms (n:cfg_node) =
      if not (cfg_node_type_eq (#CFGN_type n, CFGNT_Jump))
      then NONE else
      let
	  val lbl_tm = #CFGN_lbl_tm n;
	  val targets = #CFGN_targets n;
	  val descr_o = #CFGN_hc_descr n;

      in case targets of
	 [target] =>
	 let
	  val bl =
		    case lookup_block_dict bl_dict lbl_tm of
		       SOME x => x
		     | NONE => raise ERR "update_node_guess_type_call"
					 ("cannot find label " ^ (term_to_string lbl_tm));


	  val isCall_to_entry = (List.exists (fn x => identical x target) fun_entry_lbl_tms);
	  val _ = if isCall_to_entry then ()
	      else raise ERR "update_node_guess_type_call"
			     ("something in call detection is unexpected: " ^ (term_to_string lbl_tm));

	  val (_, bbs, _) = dest_bir_block bl;
	  val stmts = (fst o listSyntax.dest_list) bbs;

          val new_type =
	      (* change the type if it is an assignment to the link register *)
	      if List.exists is_BStmt_Assign stmts then
		  let
		    val assign = List.filter is_BStmt_Assign stmts;
		    val (var, exp) = dest_BStmt_Assign (hd assign);
		    val name = (fst o bir_envSyntax.dest_BVar_string) var;
		  in
		    if (name = "R30" andalso is_BExp_Const exp)
		    then CFGNT_Call [dest_BExp_Const exp]
		    else #CFGN_type n
		  end
	      else #CFGN_type n


	  val new_n =
	      { CFGN_lbl_tm   = #CFGN_lbl_tm n,
		CFGN_hc_descr = #CFGN_hc_descr n,
		CFGN_targets  = #CFGN_targets n,
		CFGN_type     = new_type
	      } : cfg_node;
	 in
	   SOME new_n
	 end
      | _ => NONE end;

    fun nub_with eq [] = []
      | nub_with eq (x::xs) = x::(nub_with eq (List.filter (fn y => not (eq (y, x))) xs))

    fun bir_free_vars exp =
	let
	    open stringSyntax;
	    fun var_to_str v =
		let val (name,_) = dest_var v
		in
		    fromMLstring name
		end
	    val fvs =
	        if is_comb exp then
		    let val (con,args) = strip_comb exp
		    in
		        if identical con ``BExp_MemConst``
		        then [var_to_str (List.nth(args, 2))]
		        else if identical con ``BExp_Den``
		        then
		            let val v = case strip_comb (hd args) of
				            (_,v::_) => v
				          | _ => raise ERR "bir_free_vars" "not expected"
		            in
			        [v]
		            end
		        else
		            List.concat (map bir_free_vars args)
		    end
	        else []
	in
	    nub_with (fn (x,y) => identical x y) fvs
	end;

    fun bir_free_vars_stmt_b stmt_b =
	      let
	        open stringSyntax;
          open bir_envSyntax;
          open bir_programSyntax;
          val fvs =
		          if is_BStmt_Assign stmt_b
              then
                let val (var,exp) = dest_BStmt_Assign stmt_b
		            in
                  (fst (dest_BVar var))::(bir_free_vars exp)
                end
              else
                bir_free_vars stmt_b;
        in
          nub_with (fn (x,y) => identical x y) fvs
        end;

    fun bir_vars exp =
	let
	    fun mk_bmem a v m =
		let val (name,_) = dest_var m
		    val bmem_ty = mk_BType_Mem (a,v);
		in
		    mk_BVar_string (name, bmem_ty)
		end
	    val vs =
	        if is_comb exp then
		    let val (con,args) = strip_comb exp
		    in
		        if identical con ``BExp_MemConst``
		        then
			    case args of
				[a, v, m] => [mk_bmem a v m]
			      | _ => raise ERR "bir_vars" "not expected"
		        else if identical con ``BExp_Den``
		        then
			    case args of
				[arg] =>
				if bir_envSyntax.is_BVar arg
				then [arg]
				else raise ERR "bir_vars" "not expected"
			      | _ => raise ERR "bir_vars" "not expected"
		        else
		            List.concat (map bir_vars args)
		    end
	        else []
	in
	    nub_with (fn (x,y) => identical x y) vs
	end;

    fun bir_vars_no_mem exp =
	List.filter (fn bvar =>
			let val (_,bvar_ty) = dest_BVar bvar;
			in not (is_BType_Mem bvar_ty) end) (bir_vars exp);

    fun bir_vars_stmt_b stmt_b =
	      let
	        open stringSyntax;
          open bir_envSyntax;
          open bir_programSyntax;
          val vs =
		          if is_BStmt_Assign stmt_b
              then
                let val (var,exp) = dest_BStmt_Assign stmt_b
		            in
                  (var)::(bir_vars exp)
                end
              else
                bir_vars stmt_b;
        in
          nub_with (fn (x,y) => identical x y) vs
        end;

    fun primed_term t =
	let open stringSyntax numSyntax;
	    fun primed_subst tm =
		List.map (fn bvar =>
			     let
				 val v = if is_BVar bvar then ((fst o dest_BVar) bvar)
					 else raise ERR "primed_term::primed_subst" "not a bir var"
				 val vp = lift_string string_ty (fromHOLstring v ^ "*")
			     in ``^v`` |-> ``^vp`` end)
			 (bir_vars_stmt_b tm)
        in
            List.foldl (fn (record, tm) => subst[#redex record |-> #residue record] tm) t (primed_subst t)
        end

    fun mk_shadow_assignments bvars =
	let open stringSyntax;
	    fun mk_assign bvar =
		let
		    val (bvar_n, bvar_ty) = dest_BVar bvar;
		    val var_p = lift_string string_ty (fromHOLstring bvar_n ^ "*");
		    val bvar_p = “BVar ^var_p ^bvar_ty”;
		in
		    inst [Type.alpha |-> Type`:bir_val_t`]
			 (mk_BStmt_Assign (bvar_p, “BExp_Den ^bvar”))
		end
	in
	    List.map mk_assign bvars
	end

    fun const_obs t =
        if is_BStmt_Observe t
        then let open listSyntax;
                 val (_,_,obs_list_tm,_) = dest_BStmt_Observe t;
                 val (obs_list,_) = dest_list obs_list_tm;
             in
               length obs_list = 1 andalso is_BExp_Const (hd obs_list)
             end
        else false

    fun mk_preamble stmts =
        let open stringSyntax;
            val free_vars = nub_with (uncurry identical)
                                     (List.concat (map bir_free_vars_stmt_b stmts));
            fun star_string str =
                  lift_string string_ty (fromHOLstring str ^ "*")
            fun mk_assignment var =
                let val var_type =
                        if fromHOLstring var = "MEM"
                        then “BType_Mem Bit64 Bit8”
                        else “BType_Imm Bit64”
                    val var_star_tm = “BVar ^(star_string var) ^var_type”
                in inst [Type.alpha |-> Type`:bir_val_t`]
                        (mk_BStmt_Assign (var_star_tm, “BExp_Den (BVar ^var ^var_type)”))
                end;
            val fencepost_begin = if null free_vars
                                  then []
                                  else [inst [Type.alpha |-> Type‘:bir_val_t’]
                                             (bassert shadow_begin_fencepost)];
        in
          fencepost_begin @ List.map mk_assignment free_vars
        end;

    (* generate shadow branch for a given branch (to be inserted in the other) *)
    fun gen_shadow_branch obs_fun depth dict branch =
        let
          open listSyntax;
          open pairSyntax;
          open bir_valuesSyntax; 
          val stmts = extract_branch_stmts depth branch dict;
          val preamble = mk_preamble stmts;
          (* add stars to every free variable *)
          val stmts_starred = map primed_term stmts;
          (* remove constant observations (pc observations) *)
          val stmts_without_pc = filter (not o const_obs) stmts_starred;
          (* tag observations as refinements, as per obs_fun
             NB. Refinement will not work unless obs_fun tags
                 some observations with 1 *)
          val stmts_obs_tagged = obs_fun stmts_without_pc;
          val fencepost_assertion = if null stmts_obs_tagged
                                    then []
                                    else [inst [Type.alpha |-> bir_val_t_ty] (bassert shadow_end_fencepost)];
        in
          preamble @ stmts_obs_tagged @ fencepost_assertion
        end

    (* generate shadow branches for a given cjmp *)
    fun add_shadow_branches obs_fun depth dict (left_branch, right_branch) prog =
	let
	    open listSyntax
	    open pairSyntax
      fun to_stmt_list xs = mk_list(xs, “:bir_val_t bir_stmt_basic_t”);
      val gen_shadow = gen_shadow_branch obs_fun depth dict;
      val left_shadow =  to_stmt_list (gen_shadow left_branch)
      val right_shadow = to_stmt_list (gen_shadow right_branch);
      fun prepend_block (itm, p) =
          (rhs o concl o EVAL)``prepend_obs_in_bir_prog_block ^itm ^p``
	in
	    foldl prepend_block prog
		  [“(^left_branch, ^right_shadow)”, “(^right_branch, ^left_shadow)”]
	end

    fun obs_refined n stm =
        if is_BStmt_Observe stm
        then let open numSyntax;
                 val (obs_id,cond,obs_list_tm,f) = dest_BStmt_Observe stm;
             in
               mk_BStmt_Observe (term_of_int n, cond, obs_list_tm, f)
             end
        else stm

    fun obs_base_refined b_id r_id stm =
        if is_BStmt_Observe stm
        then let open numSyntax;
                 val (obs_id,cond,obs_list_tm,f) = dest_BStmt_Observe stm;
		 val obs_id_n = Arbnum.toInt (dest_numeral obs_id);
             in
		 if obs_id_n = b_id then
		     mk_BStmt_Observe (term_of_int r_id, cond, obs_list_tm, f)
		 else
		     stm
             end
        else stm

    val obs_base_id = 0;
    val obs_ref_id  = 1;
    val obs_only_base_refined = List.map (obs_base_refined obs_base_id obs_ref_id);
    val obs_all_refined       = List.map (obs_refined obs_ref_id);
    fun obs_all_refined_but_first stmts =
        let fun go [] = []
              | go (stmt::stmts) =
                if is_BStmt_Observe stmt
                then obs_refined 0 stmt :: obs_all_refined stmts
                else stmt :: go stmts
        in
          go stmts
        end

    fun primed_word_literal wv =
	let
	  open stringSyntax numSyntax;
	  val vstr =
	      if is_word_literal wv then
		  (Arbnum.toHexString o dest_word_literal) wv
	      else raise ERR "primed_word_literal" "can only handle word literals";
        in
	  (lift_string string_ty ("0x" ^ vstr ^ "*"))
	end

    fun mk_shadow_addr exp =
	let
	  fun problem exp msg = problem_gen "mk_shadow_addr" exp msg;
	in
	  if is_BL_Address exp then
	    let
	      val (sz, wv) = (gen_dest_Imm o dest_BL_Address) exp;
	      val primed_wv = primed_word_literal wv;
            in
	      mk_BL_Label primed_wv
            end
	  else
	    problem exp "the expression is not a bir address: "
	end

    fun mk_shadow_label lbl =
	let
	  fun problem exp msg = problem_gen "mk_shadow_label" exp msg;
	in
	  if is_BL_Address lbl then
	    mk_shadow_addr lbl
	  else if is_BL_Label lbl then
	    let
	      open stringSyntax numSyntax;
	      val str = (dest_BL_Label_string) lbl;
	    in
	      mk_BL_Label (lift_string string_ty (str ^ "*"))
	    end
	  else
	    problem lbl "unknown bir label: "
	end

    fun mk_shadow_blabelexp exp =
	let
	  fun problem exp msg = problem_gen "mk_shadow_blabelexp" exp msg;
	in
	  if is_BLE_Label exp then
	    (mk_BLE_Label o mk_shadow_addr) (dest_BLE_Label exp)
	  else if is_BLE_Exp exp then
	    primed_term exp
	  else
	    problem exp "unknown bir expression: "
	end

    fun extract_shadow_blocks shadow_block_fun depth baddr_first_block baddr_link bl_dict =
	let
	  fun get_block_from_dict baddr =
	      let
		fun problem exp msg = problem_gen "extract_shadow_blocks::get_block_from_dict" exp msg;
	      in
		Redblackmap.find (bl_dict, baddr)
		handle e => problem baddr "block not found with label: "
	      end

	  fun fix_jmp_back bb =
	    let
	      open listSyntax;
	      val (bbl, bbs, bbes) = dest_bir_block bb;
	      val (stmts, ty) = dest_list bbs;
	      val fencepost_assertion = [inst [Type.alpha |-> bir_val_t_ty] (bassert shadow_end_fencepost)];
	      val estmt =
		  let
		    fun problem exp msg = problem_gen "extract_shadow_blocks::fix_jmp_back" exp msg;
		  in
		    if is_BStmt_Jmp bbes then
		      mk_BStmt_Jmp (mk_BLE_Label baddr_link)
		    else if is_BStmt_Halt bbes then
		      mk_BStmt_Jmp (mk_BLE_Label baddr_link)
		    else
		      problem bbes "can't handle the end statement: "
		  end
	    in
              mk_bir_block (bbl, mk_list (stmts@fencepost_assertion, ty), estmt)
	    end

          val first_block = get_block_from_dict baddr_first_block;

          fun collect_blocks 0 block = [(fix_jmp_back o shadow_block_fun) block]
            | collect_blocks n block =
              case get_bir_successors block of
                  [NONE] => [(fix_jmp_back o shadow_block_fun) block]
                | [SOME lbl] =>
                  let val b = get_block_from_dict lbl
                  in
                    (shadow_block_fun block) :: collect_blocks (n-1) b
                  end
		| [SOME lbl1, SOME lbl2] =>
		  let
		    val b1 = get_block_from_dict lbl1
		    val b2 = get_block_from_dict lbl2
                  in
                    ((shadow_block_fun block) :: collect_blocks (n-1) b2 @ collect_blocks (n-1) b1)
                  end
		| _ => raise ERR "extract_shadow_blocks::collect_blocks" "unknown bir successor type"
        in
          collect_blocks (depth-1) first_block
        end

    fun add_obs_refined obs_fun sblocks =
	let
	  open listSyntax;
	  fun add_obs_refined_to_block bb =
	      let
		val (bbl,bbs,bbes) = dest_bir_block bb;
		val (stmt_list, obs_ty) = (dest_list) bbs;
		val stmts_without_pc = filter (not o const_obs) stmt_list;
		val stmts_obs_tagged = obs_fun stmts_without_pc;
	      in
		mk_bir_block (bbl, mk_list(stmts_obs_tagged, obs_ty), bbes)
	      end
	in
	  List.map add_obs_refined_to_block sblocks
	end

    fun save_shadow_state bvars =
        let
	  open listSyntax;
	  open stringSyntax;

          fun not_starred_bvar bvar =
	      let val (bvar_n, bvar_ty) = dest_BVar_string bvar;
		  val var_char = String.explode bvar_n;
	      in
		  if last var_char = #"*" then
		      (mk_BVar_string
			   (String.implode (List.take (var_char, (List.length var_char)-1)),
			    bvar_ty))
		  else
		      raise ERR "save_shadow_state::not_starred_bvar" "a starred variable was expected"
	      end

	  val fencepost_begin = if null bvars
                                then []
                                else [inst [Type.alpha |-> Type‘:bir_val_t’]
                                           (bassert shadow_begin_fencepost)];
	  val preamble = fencepost_begin @ (mk_shadow_assignments (List.map not_starred_bvar bvars));
        in
          preamble
        end;

    fun add_preamble_to_first_block _ [] = []
      | add_preamble_to_first_block preamble (block::blocks) =
	let
	    open listSyntax;
	    val (bbl,bbs,bbes) = dest_bir_block block;
	    val (stmts, _) = dest_list bbs;
	    val block_w_preamble =
		mk_bir_block (bbl, mk_list (preamble@stmts, ``:bir_val_t bir_stmt_basic_t``), bbes)
	in
	    (block_w_preamble::blocks)
	end;


end (* local *)

end (* struct *)
