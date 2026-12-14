structure bir_contract_interfaceLib =
struct

local
  open HolKernel Parse boolLib bossLib;

  open bir_contract_obsmodelLib;

  open embexp_logsLib;
  open persistenceLib;
  open bir_utilLib;
  open bir_synthLib;
  open bir_scamv_synthLib;

  open bslSyntax;

  (* error handling *)
  val libname  = "bir_contract_interfaceLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname


in

val (current_contract_obs_model : contract_obsmodel option ref) = ref NONE;
val (current_contract_obs_model_min : contract_obsmodel option ref) = ref NONE;


fun contract_obs_model_minimization cexps_progs_and_exps (contract_obs_model_sorted: (contract_obs * real) list) =
    let
	val s = true; (* we start with a contract with soundness 1 *)
	val _ = current_contract_obs_model_min := SOME (map fst contract_obs_model_sorted); (* reset *)
	val e = 0.0003;

	fun round_to_four_decimal_place x =
            (Real.fromInt (Real.round (x * 10000.0))) / 10000.0;

	val threshold = (round_to_four_decimal_place (snd (hd contract_obs_model_sorted)),
			 round_to_four_decimal_place (snd (List.last contract_obs_model_sorted)));

	fun contract_threshold_filtering t =
	    List.foldr (fn ((c,s),l) => if s < t then l else c::l) [] contract_obs_model_sorted;

	fun contract_exec_on_cexps (low,high) next =
	    let
		val t = round_to_four_decimal_place ((high + low) / 2.0);
		val contract_obs_model = contract_threshold_filtering t;
		val _ = run_log (("(Low,High) : (" ^
				  (Real.toString low) ^ ", " ^ (Real.toString high) ^ ")\n") ^
				 ("Threshold : " ^ (Real.toString t) ^ "\n"));

		fun check_progs [] = true
		  | check_progs (((bprog, binfilename, instr_types), cexps)::rest) =
		    let
			val bir_synth_list =
			    gen_bir_synth_from_contract bprog instr_types contract_obs_model;

			val bprog_w_cobs = repairing bprog Arbnum.zero bir_synth_list;
			(* val binary = bir_fileLib.get_simple_tempfile "./asm"; (* FIXME: placeholder *) *)
			val binary = binfilename;

			fun check_cexps [] = true
			  | check_cexps ((entry_and_exits, inputs)::rest) =
			    let
				val result =
				    bir_angrLib.angr_check_counterexamples bprog_w_cobs binary entry_and_exits (save_raw_expstates_json inputs);
			    in
				if List.null (fst result) (* sound *) then
				    check_cexps rest
				else
				    false (* no sound *)
			    end;
		    in
			if check_cexps cexps then
			    check_progs rest
			else
			    false (* no sound *)
		    end;

		fun next_threshold next =
		    if next then (t,high) (* try to remove obs *) else (low,t) (* try to add obs *);

		val skip = case (!current_contract_obs_model_min) of
			       NONE => false
			     | SOME c => compare_contracts c contract_obs_model;
		val next =
		    if List.null contract_obs_model then
			(* (run_log "Skipping empty contract...\n"; false) *)
			raise ERR "contract_obs_model_minimization" "empty contract: it should never happen"
		    else
			if skip then
			    (run_log "Skipping the same sound contract...\n";
			     (* next (* in case of current sound or unsound contract cached *) *)
			     true (* since we always save the last sound contract *))
			else (run_log ("Testing a new contract...\n" ^
				       "Running counterexamples...\n");
			      if check_progs cexps_progs_and_exps then
				  (current_contract_obs_model_min := SOME contract_obs_model; true)
			      else false);
		val (l,h) = next_threshold next;
	    in
		if (h - l) < e then ()
		else contract_exec_on_cexps (l,h) next
	    end;

    in
	(run_log "Contract obs model minimization\n";
	 contract_exec_on_cexps threshold s)
    end;

fun contract_obs_model_minimization_complete (contract_obs_model: contract_obsmodel) =
    let
	fun ind_p (ContractObs (_,exp1)) (ContractObs (_,exp2)) =
	    let
		val f1 = bir_exp_to_wordsLib.bir2bool (beq (exp1, primed_term exp1));
		val f2 = bir_exp_to_wordsLib.bir2bool (beq (exp2, primed_term exp2));
	    in
		(f1, f2)
	    end;

	fun is_strict c1 c2 =
	    let val (f1, f2) = ind_p c1 c2;
	    in z3_is_taut (mk_imp (f1, f2)) false end;

	fun is_eq c1 c2 =
	    let val (f1, f2) = ind_p c1 c2;
	    in z3_is_taut (mk_eq (f1, f2)) false end;

	fun check_strict x =
	    List.exists (fn y => not (is_eq x y) andalso is_strict y x) contract_obs_model;

	fun check_eq x set =
	    List.exists (is_eq x) set;

	fun filter [] acc = acc
	  | filter (x::xs) acc =
	    if check_strict x orelse check_eq x acc then
		filter xs acc
            else
		filter xs (x::acc);

    in
	filter contract_obs_model []
    end;

fun mk_partially_ordered_set exps exp_set =
    let fun nonstrict_porder (ContractObs (_,exp1)) (ContractObs (_,exp2)) =
	  let
	    val e1 = beq (exp1, primed_term exp1);
	    val f1 = bir_exp_to_wordsLib.bir2bool e1;
	    val e2 = beq (exp2, primed_term exp2);
	    val f2 = bir_exp_to_wordsLib.bir2bool e2;
	    val q = mk_imp (f2, f1); (* obs1 = obs1' ≤ obs2 = obs2' *)
	  in
	    z3_is_taut q false
	  end

	fun create_edges [] _ poset = poset
          | create_edges (x::xs) set poset =
            let
              (* check non-strict partial order for the current exp with all other exps *)
              fun check_porder [] acc = acc
                | check_porder (y::ys) acc =
		  (* Note: maybe here skip IF (contract_obs_eq_fun (x, y))
		           but then calculate_scores needs to start from 1 *)
		  if nonstrict_porder x y then
                    check_porder ys ((x, y)::acc)
                  else
		    check_porder ys acc

	      (* Note: maybe here add the type of partition:
		       (string * term list) or (string * contract_obs list) *)
	      val part_type = fstc (hd set);
	    in
	      if (fstc x) = part_type then
		create_edges xs set (check_porder set poset)
	      else
		create_edges xs set poset
            end

	fun eq_part [] = true
	  | eq_part (ContractObs (x,_)::xs) = List.all (fn ContractObs (t,_) => x = t) xs;
    in
      if eq_part exp_set then
        create_edges exps exp_set []
      else
	raise ERR "mk_partially_ordered_set" "check failed: different type"
    end

fun calculate_scores [] _ scores = scores
  | calculate_scores (x::xs) poset scores =
    let
      fun count_implies [] count = count
        | count_implies ((a, b)::ys) count =
	  if contract_obs_eq_fun (a, x) then
            count_implies ys (count + 1)
          else
            count_implies ys count
    in
      calculate_scores xs poset ((x, count_implies poset 0)::scores)
    end

fun mk_string_contract_obs_model com =
    List.foldl (fn (ContractObs(t,e),s) =>
	(t ^ ",\n" ^ (term_to_string e) ^ ";\n\n") ^ s) "" com;

fun mk_string_contract_obs_model_sorted com =
    List.foldr (fn ((ContractObs(t,e),s),str) =>
	(t ^ ",\n" ^ (term_to_string e) ^ " => " ^ (Real.toString s) ^ ";\n\n") ^ str) "" com;

fun mkstr_partition_counts contract_obs_partitions =
    "[" ^ (List.foldl (fn (p,s) =>
	s ^ ("(" ^ (fstc (hd p)) ^ ", " ^ (Int.toString (List.length p)) ^ "), "))
    "" contract_obs_partitions) ^ "]\n";

fun print_contract_obs_model com =
    let fun printing (ContractObs (t,e)) =
	    (print (t ^ ",\n");
	     print_term e);
    in (print "Contract Obs Model:\n";
	print "[\n";
	List.app printing com;
	print "]\n")
    end
fun print_poset poset =
    let fun printing (ContractObs (t1,n1),ContractObs (t2,n2)) =
	    (print (t1 ^ " - " ^ t2 ^ "\n");
	     print_term n1;
	     print " => ";
	     print_term n2;
	     print "\n");
    in List.app printing poset
    end
fun print_poset_scored poset_scored =
    let fun printing (ContractObs (t,e),s) =
	    (print (t ^ ",\n");
	     print_term e;
	     print " => ";
	     print (Int.toString s);
	     print "\n");
    in List.app printing poset_scored
    end

fun contract_obs_partitioning (contract_obs_m: contract_obsmodel)=
    let
      fun addToPartition (v, acc) =
	let
	  fun addToPartitionAux [] = [[v]]
	    | addToPartitionAux (l::ls) =
	      if (fstc v) = ((fstc o hd) l) then (v::l)::ls
	      else l :: addToPartitionAux ls
	in addToPartitionAux acc
	end
    in List.foldl (fn (x,l) => addToPartition (x, l)) [] contract_obs_m end;

(*
val contract_obs_model_test =
    [ContractObs
     ("load", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_BinExp BIExp_RightShift (BExp_Const (Imm64 0x7100000000005000w))
          (BExp_Const (Imm64 60w)))”),
     ContractObs
     ("store", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 6w))”),
     ContractObs
     ("load", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 6w))”),
     ContractObs
     ("store", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 6w))”),
     ContractObs
     ("load", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 5w))”),
     ContractObs
     ("add", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 5w))”),
     ContractObs
     ("load", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 6w))”),
     ContractObs
     ("store", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_0" (BType_Imm Bit64)))
       (BExp_Const (Imm64 6w))”),
     ContractObs
     ("add", “BExp_BinExp BIExp_RightShift
       (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
       (BExp_Const (Imm64 5w))”)];
*)

fun contract_obs_model_minimization_init contract_all_exps instr_types_occurrences =
    let
      val com = contract_rm_duplicates contract_all_exps;
      val com_p = contract_obs_partitioning contract_all_exps;
      (* val _ = print (mkstr_partition_counts com_p); *)

      val poset = List.concat (List.map (fn cp => mk_partially_ordered_set com cp) com_p);
      val poset_s = calculate_scores com poset [];

      val contract_obs_model_ordered =
	List.map (fn (c,s) =>
	let val occ = List.find (fn (t,_) => (fstc c) = t) instr_types_occurrences;
	in
	  case occ of
	    SOME (_,n) => (c, Real./ (Real.fromInt s, Real.fromInt n))
	  | NONE => raise ERR "contract_obs_model_minimization_init" "instruction type occurrence not found"
	end) poset_s;

      fun contract_obs_ordered_compare (((_,x),(_,y)): ((contract_obs * real) * (contract_obs * real))) = Real.compare(x,y);
      val contract_obs_model_sorted =
	  Listsort.sort contract_obs_ordered_compare contract_obs_model_ordered;
    in
      contract_obs_model_sorted
    end

fun add_obs_and_instr_types (pid, (bprog, binfilename, enexs)) =
    let
      val bprog_w_obs = add_obs_synth bprog;
      val instr_types = bir_instr_typeLib.addr_instr_type_map_of_birprog bprog;
    in
      (pid, bprog_w_obs, binfilename, enexs, instr_types)
    end;

fun add_obs_and_instr_types_from_contract (pid, (bprog, binfilename, enexs)) =
    let
      val disasm_instrs =
	bir_disasmLib.disassemble binfilename (experimentsLib.exp_arch_to_string experimentsLib.ArchARM8);

      val instr_types = bir_instr_typeLib.addr_instr_type_map_of_disasm_instrs disasm_instrs 64;

      val ground_truth_id = !bir_scamv_synthLib.ground_truth_eval;
      val obs_ref = isSome ground_truth_id;
      val bprog_w_obs = add_obs_from_contract bprog disasm_instrs "empty" obs_ref ground_truth_id;
    in
      (pid, bprog_w_obs, binfilename, enexs, instr_types)
    end;

fun get_progs run_name prog_entries =
    List.map (fn (prog_entry,prog_id) =>
      let
	val prog_name = Int.toString prog_entry;
	val prog = bir_prog_genLib.lift_prog_from_code prog_name prog_id run_name;
      in
	(prog_id, prog)
      end) prog_entries;

fun gen_contract_obs_model (run_name, prog_list_id, exp_list_id) use_contract =
    let
      val prog_entries = get_prog_list_entries prog_list_id;
      val prog_listname = get_prog_listname prog_list_id;
      val _ = print ("Prog ListName: " ^ prog_listname ^ "\n");

      fun get_prog_synth_rkt_output (pid,phid) =
	let
	  val synth_rkt_out =
	    (* slow *)
	    get_prog_metadata_value_by_kind_prefix phid "synth_rkt_output" (SOME run_name)
	    handle _ => [];
	  val _ =
	    if List.all (not o isSome) synth_rkt_out
	    then
	      run_log ("warning: prog (" ^ (Int.toString pid) ^
		       ", " ^ (prog_handle_toString phid) ^
		       ") without synthesis output\n")
	    else ();

	  fun fn_process_synth_rkt_out f =
	    (List.map (f o valOf)) o (List.filter isSome);
	in
	  ((pid,phid), fn_process_synth_rkt_out (fn sro => splitStringByChar sro #"|") synth_rkt_out)
	end;


      val synth_outs = List.map get_prog_synth_rkt_output prog_entries;
      val (synth_progs, synth_exps) =
	  List.foldr (fn ((p,es),(ps,allexps)) =>
			 if List.null es then (ps, allexps)
			 else (p::ps, es@allexps))
		     ([],[]) synth_outs;

      val contract_obs_model_parsed = bir_rosetteLib.parse_contract_obs_model synth_exps;
      val contract_obs_model_t =
	  List.map mk_contract_obs contract_obs_model_parsed;
      val _ = current_contract_obs_model := SOME contract_obs_model_t;

      val progs = get_progs (SOME run_name) synth_progs;
      val obs_fun = if use_contract then add_obs_and_instr_types_from_contract else add_obs_and_instr_types;
      val bprogs_and_instr_types = List.map obs_fun progs;

      fun get_prog_instr_types_occurrences instr_types init_counter =
	  bir_instr_typeLib.count_strings_in_list (List.map snd instr_types) init_counter;
      val instr_types_occurrences =
	  List.foldl (fn ((_,_,_,_,instr_types), c) =>
	    get_prog_instr_types_occurrences instr_types c) [] bprogs_and_instr_types;

      val timer = Time.now();
      val contract_obs_model_sorted =
	  contract_obs_model_minimization_init contract_obs_model_t instr_types_occurrences;

      val cexps_progs_and_exps =
	  get_counterexamples_full_experiments run_name exp_list_id bprogs_and_instr_types;
      val _ =
	  contract_obs_model_minimization cexps_progs_and_exps contract_obs_model_sorted;

      val contract_obs_model_t_min =
	  case (!current_contract_obs_model_min) of
	      SOME c => c
	    | NONE => raise ERR "gen_contract_obs_model" "no contract minimized is set";

      val contract_obs_model_t_final =
	  List.concat (map contract_obs_model_minimization_complete (contract_obs_partitioning contract_obs_model_t_min));
      val contract_obs_model_min_time = Time.toString (Time.- (Time.now(), timer));

      val _ = current_contract_obs_model_min := SOME contract_obs_model_t_final;
      val _ = if List.null contract_obs_model_t_final then
		  raise ERR "gen_contract_obs_model" "contract minimized empty" else ();

      val extra_metadata =
	  [("contract_obs_model_sorted", mk_string_contract_obs_model_sorted contract_obs_model_sorted),
	   ("contract_obs_model_min", mk_string_contract_obs_model contract_obs_model_t_min),
	   ("contract_obs_model_final", mk_string_contract_obs_model contract_obs_model_t_final),
	   ("num_contract_obs_model_exps", Int.toString (List.length contract_obs_model_t)),
	   ("num_contract_obs_model_sorted", Int.toString (List.length contract_obs_model_sorted)),
	   ("num_contract_obs_model_min", Int.toString (List.length contract_obs_model_t_min)),
	   ("num_contract_obs_model_final", Int.toString (List.length contract_obs_model_t_final)),
	   ("contract_obs_model_min_time", contract_obs_model_min_time)];
      val _ = save_synth_run_metadata extra_metadata;
    in
      contract_obs_model_t_final
    end

fun add_contract_min_to_prog prog_id bprog bprog_w_obs use_contract disasm_instrs =
    let
      val _ = print "Adding contract minimized...\n";
      val bvars = NONE;
      val contract_obs_model =
	case (!current_contract_obs_model_min) of
	    SOME c => c
	  | NONE => raise ERR "add_contract_min_to_prog" "contract minimized not available";

      val instr_types =
	if use_contract then
	  case disasm_instrs of
	      NONE => raise ERR "add_contract_min_to_prog" "disasm instructions not available"
	    | SOME d => bir_instr_typeLib.addr_instr_type_map_of_disasm_instrs d 64
	else
	  bir_instr_typeLib.addr_instr_type_map_of_birprog bprog;

      val bir_synth_list =
	gen_bir_synth_from_contract bprog_w_obs instr_types contract_obs_model;

      val _ = if List.null bir_synth_list then
		raise ERR "add_contract_min_to_prog" "contract failure: unable to get any results"
	      else ()
      val _ = min_verb 4 (fn () => (print "Contract obs model instance: \n";
		List.app (fn bir_synth {expr = obs_exp, addr = addr, ...} =>
			     (print_term obs_exp;
			      print ("at ");
			      print_term addr)) bir_synth_list));

      val prog_w_obs = repairing bprog_w_obs Arbnum.zero bir_synth_list;
      val _ = current_prog_repaired := SOME prog_w_obs;

      val (synth_metadata,_) =
	List.foldl (fn (bir_synth {expr = obs_exp, addr = addr, ...}, (lst,i))
	    => ((("synth_result" ^ Int.toString i),
		 (term_to_string obs_exp) ^ "\n" ^ (term_to_string addr))::lst, i+1))
	    ([],1) bir_synth_list;

      val _ = save_synth_prog_metadata prog_id synth_metadata;
    in
      prog_w_obs
    end;


end
    
end
