structure bir_scamv_driverLib :> bir_scamv_driverLib =
struct

open HolKernel boolLib liteLib simpLib Parse bossLib;

open bir_prog_genLib;

open bir_obs_modelLib;
open bir_exp_to_wordsLib;
open bir_rel_synthLib;
open bslSyntax;
open numSyntax;
open wordsSyntax;
open wordsLib;
open stringSyntax;
open listSyntax;
open experimentsLib;
open persistenceLib;
open bir_symb_execLib;
open bir_symb_masterLib;
open bir_typing_expTheory;
open bir_programSyntax;
open scamv_configLib;
open scamv_symb_exec_interfaceLib;
open bir_conc_execLib;
open scamv_path_structLib;
open visited_statesLib;
open bir_utilLib;
open scamv_trainingLib;
open bir_disasmLib;

  (* error handling *)
  val libname  = "bir_scamv_driverLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname 

fun print_exn_location_option printfun (lo: PolyML.location option) =
  case lo of
     NONE => printfun "NO EXCEPTION LOCATION\n\n"
   | SOME (l:{file: string, startLine: int, endLine: int, startPosition: int, endPosition: int}) => (
       let val s1 =
         "EXCEPTION LOCATION:\n" ^
         " - file:      " ^ (#file l) ^ "\n" ^
         " - lines:     " ^ (Int.toString (#startLine l))     ^ "-" ^ (Int.toString (#endLine l))     ^ "\n" ^
         " - positions: " ^ (Int.toString (#startPosition l)) ^ "-" ^ (Int.toString (#endPosition l)) ^ "\n" ^
         "\n";
       in printfun s1 end);

fun handle_locinfo printfun f =
  let
    val r =
      PolyML.Exception.traceException (f, (fn (l,e) => (
        printfun ("\nTRACE\n==================\nEXCEPTION: " ^ (PolyML.makestring e) ^ "\n");
        print "EXCEPTION TRACE:\n";
        List.map print l ;
        PolyML.Exception.reraise e)))
      (* PolyML.Exception.exception_trace f *)
      handle e => (
        printfun ("\nEXCEPTION: " ^ (PolyML.makestring e) ^ "\n");
        print_exn_location_option printfun (PolyML.Exception.exceptionLocation e);
        PolyML.Exception.reraise e);
  in r end;

fun log_prog_exception (e: exn) =
  let
    val message =
      "Skipping test case due to exception in pipeline:\n" ^
      PolyML.makestring e ^ "\n***\n"
  in
    run_log_prog message;
    print message
  end;

(*
 workflow:
 - (a) program generation
 - lifting
 - (b) obs model augmentation
 - symbolic execution
 - conversion to symbolic observation paths (n paths)
 - relation synthesis
 - (c) relation partitioning (m partitions)
 - somewhere around here: constraining memory accesses (and probably some registers or flags) for test setup
 - state generation using SMT solver
 - test execution
 - driver decision (jump to a, b or c)
 *)

exception NoObsInPath;
exception TestGenFailed of (int * string);
exception GenRetryLimitReached;

(* Prints a model, one variable per line. *)
fun print_model model =
    List.foldl
        (fn ((name, tm), _) =>
            (print (" - " ^ name ^ ": "); Hol_pp.print_term tm))
        () (rev model);


val hw_obs_model_id = ref "";
val do_enum = ref false;
val do_training = ref false;
val do_conc_exec = ref false;
val angr_symbexec = ref false;
val do_patching = ref false;
val do_obs_synth = ref false;
val do_extract_traces = ref false;
val do_contract_obs_model_synth = ref false;
val do_com_synth_eval = ref (NONE: int option);
val use_contract_obs_model = ref false;
val board_type = ref "";
val distinctness_constraint = ref true;

val (current_prog_id : embexp_logsLib.prog_handle option ref) = ref NONE;
val (current_prog : term option ref) = ref NONE;
val (current_prog_entry_and_exits : (Arbnum.num * Arbnum.num list) option ref) = ref NONE;
val (current_prog_binary_pathname : string option ref) = ref NONE;
val (current_prog_w_obs : term option ref) = ref NONE;
val (current_prog_w_refined_obs : term option ref) = ref NONE;
val (current_prog_disasm_instrs : disasm_instr list option ref) = ref NONE;
val (current_obs_model_id : string ref) = ref "";
val (current_refined_obs_model_id : string option ref) = ref NONE;
val (current_obs_projection : int ref) = ref 1;
val (current_pathstruct :
     path_struct option ref) = ref NONE;
val (current_full_specs : path_spec list ref) = ref [];
val (current_visited_map : visited_map ref) = ref (init_visited ());
val (current_word_rel : term option ref) = ref NONE;
(*val (next_iter_rel    : (path_spec * term) option ref) = ref NONE; *)

fun reset () =
    (current_prog_id := NONE;
     current_prog := NONE;
     current_prog_entry_and_exits := NONE;
     current_prog_binary_pathname := NONE;
     current_prog_w_obs := NONE;
     current_prog_w_refined_obs := NONE;
     current_pathstruct := NONE;
     current_visited_map := init_visited ();
     current_full_specs := [];
     current_word_rel := NONE;
     scamv_trainingLib.current_training_states := NONE;
     current_prog_disasm_instrs := NONE);

fun path_multicombinations (n, k) =
    let fun factorial 0 = 1
	  | factorial n = n * factorial (n - 1)
	fun binomialCoeff (n, k) =
	    factorial n div (factorial k * factorial (n - k))
    in binomialCoeff (n + k - 1, k)
    end

fun is_obs_projection_enabled () =
    let fun enable_obs_proj id =
            id = "cache_speculation" orelse
	    id = "cache_speculation_idx" orelse
	    id = "cache_speculation_first" orelse
	    id = "cache_straightline" orelse
	    id = "cache_st2ld_bypass" orelse
	    (id = "synth" andalso isSome (!bir_scamv_synthLib.ground_truth_eval));
    in enable_obs_proj (!current_obs_model_id) orelse
       (!do_obs_synth andalso isSome (!bir_scamv_synthLib.ground_truth_eval))
    end;

fun set_distinctness_constraint () =
    let val (manual_mode, enable) = (false, true);
	fun disable_constraint id =
	    id = "cache_st2ld_bypass";
	fun disable_constraint_for_synth id_ =
	    case id_ of
		SOME id =>
		id = "mem_address_pc" orelse
		id = "ibex_small" orelse
		id = "ibex_mult_div"
	      | NONE => false;
    in
	if manual_mode then enable
	else
	    enable andalso
	    not (disable_constraint (!current_obs_model_id)) andalso
	    not (disable_constraint_for_synth (!bir_scamv_synthLib.ground_truth_eval))
    end;

fun observe_line e =
    brshift (band (e, blshift (bconst64 0x7f, bconst64 6)), bconst64 6);

fun collect_observations observe_fun pathstruct =
    let fun collect_from_leaf NONE = []
          | collect_from_leaf (SOME leaf) =
            List.map (observe_fun o snd) leaf;

        val leaves = List.map snd pathstruct;
    in
        List.concat (List.map collect_from_leaf leaves)
    end

(* fun collect_targets observe_fun path pathstruct = *)
(*     let fun collect_from_leaf NONE = [] *)
(*           | collect_from_leaf (SOME leaf) = *)
(*             List.map (observe_fun o snd) leaf; *)

(*         val leaf = List.find (fn entry => fst entry = path) pathstruct; *)
(*     in *)
(*         case leaf of *)
(*             NONE => raise ERR "collect_targets" "wrong path given" *)
(*          | SOME l => *)
(*            List.concat (List.map collect_from_leaf leaves) *)
(*     end *)

fun enumerate_line_single_input path_struct =
    let val vars = extract_obs_variables path_struct
    in
        case vars of
            [] => ([], true)
          | (v::vs) => ([(observe_line (bden (bvarimm64 (fromHOLstring v))),
                          bir_rel_synthLib.enum_range (0,60))], true)
    end;

fun default_enumeration_targets paths =
    if !do_enum
    then enumerate_line_single_input paths
    else ([], true);

fun enumerate_vars bprog =
    let
      open bir_envSyntax;
      open bir_valuesSyntax;
      val vars = bir_scamv_synthLib.bir_free_vars bprog;
      val vars_filtered =
	List.filter (fn v =>
	  let val (_,vtyp) = (dest_BVar_string) v;
	  in
	    not (is_BType_Mem vtyp orelse is_BType_Imm1 vtyp)
	  end) vars;
      (*
       val env_test = [(“BExp_Den (BVar "R3" (BType_Imm Bit64))”,
			 enum_combine [“BExp_Den (BVar "R1" (BType_Imm Bit64))”,
					“BExp_Den (BVar "R2" (BType_Imm Bit64))”]),
		       (“BExp_Den (BVar "R1" (BType_Imm Bit64))”,
			 enum_combine [“BExp_Den (BVar "R2" (BType_Imm Bit64))”]),
		       (“BExp_Den (BVar "R2" (BType_Imm Bit64))”,
			 enum_combine [])];
      *)
      val add_sp = true;
      val incremental = false;
      val env_ =
        List.map (fn v =>
	  let val vars_to_comb =
		if incremental then
		  List.map bden (List.filter (fn v_ => not (identical v v_)) vars_filtered)
		else [];
	  in (bden v, enum_combine vars_to_comb)
	  end) vars_filtered;

      val env = if add_sp then env_@[(bden “(BVar "SP_EL0" (BType_Imm Bit64))”, enum_combine [])] else env_;
    in
      (env, false)
    end;

fun scamv_set_prog_state prog =
    let val (prog_id, lifted_prog, binfilename, entry_and_exits) = prog;
        val _ = current_prog_id := SOME prog_id;
        val _ = current_prog := SOME lifted_prog;
	val _ = current_prog_entry_and_exits := SOME entry_and_exits;
	val _ = current_prog_binary_pathname := SOME binfilename;
        val _ = min_verb 2 (fn () => print_term lifted_prog);
    in
      (prog_id, lifted_prog)
    end;

fun scamv_phase_add_obs () =
let 
  val _ = printv 1 "Adding obs\n";
  val obs_model = get_obs_model (!current_obs_model_id);
  val add_obs = #add_obs obs_model;
  val proginst_fun = proginst_fun_gen (#obs_hol_type obs_model);
  val entry = fst (valOf (!current_prog_entry_and_exits));
  val mem_bounds =
      let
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
	  raise ERR "scamv_phase_add_obs" "the experiment memory is not properly set"
      end;
  val obs_model_id_ref = if (!do_obs_synth) then (!bir_scamv_synthLib.ground_truth_eval) else NONE;
  val lifted_prog_w_obs = add_obs mem_bounds (proginst_fun (valOf (!current_prog))) entry obs_model_id_ref;
  val _ = printv 1 "Obs added\n";
  val _ = current_prog_w_obs := SOME lifted_prog_w_obs;
  val _ = min_verb 3 (fn () => print_term lifted_prog_w_obs);
in
  lifted_prog_w_obs
end;

fun scamv_phase_add_obs_from_contract obs_ref =
let
  val _ = printv 1 "Adding obs from Contract\n";
  val disasm_instrs =
    case !current_prog_disasm_instrs of
      SOME d => d
    | NONE => raise ERR "scamv_phase_add_obs_from_contract" "disasm instructions not available";

  val lifted_prog_w_obs =
    bir_contract_obsmodelLib.add_obs_from_contract
      (valOf (!current_prog))
      disasm_instrs
      (!current_obs_model_id)
      obs_ref
      (!bir_scamv_synthLib.ground_truth_eval);

  val _ = printv 1 "Obs added\n";
  val _ = current_prog_w_obs := SOME lifted_prog_w_obs;
  val _ = min_verb 3 (fn () => print_term lifted_prog_w_obs);
in
  lifted_prog_w_obs
end;

fun scamv_phase_symb_exec () =
    let
      val (paths, all_exps) =
        scamv_run_symb_exec
	  (valOf (!current_prog_w_obs))
	  (valOf (!current_prog_binary_pathname))
	  (valOf (!current_prog_entry_and_exits))
	  (!angr_symbexec);
      val _ = List.map (Option.map (List.map (fn (a,b,c) => print_term b)) o snd) paths;
      val ps_init = initialise (!do_obs_synth) paths;
      val ps = case filter_feasible_naive_paths ps_init of
		   [] => raise ERR "scamv_phase_symb_exec" "no feasible path"
		 | paths => paths ;
      val _ = current_pathstruct := SOME ps;
      val _ = min_verb 4 (fn () => (print_path_struct ps; print (PolyML.makestring ps)));
    in
      ps
    end;

fun scamv_get_model word_relation =
    let
(*
val mem1_var = mk_var ("MEM", “:word64 |-> word8”);
val mem2_var = mk_var ("MEM'", “:word64 |-> word8”);

val word_relation = “
(w2w (w2w (^mem1_var ' R1) :word64):word1)
=
w2w (^mem2_var ' R2)”;

to_new_name "MEM"
to_new_name "MEM'"
val t = hd vars
*)
      fun to_new_name n =
        "sv_" ^ (if String.isSuffix "'" n then (String.substring(n, 0, (String.size n)-1) ^ "_p") else n);
      fun var_to_new t =
        let
          val (vn, vt) = dest_var t;
        in
          (t, mk_var (to_new_name vn, vt))
        end;
      fun rev_model_name rev_maplist (n_new, v) =
        let
          val m_o = List.find (fn (_, x) => x = n_new) rev_maplist;
          val n = case m_o of
             SOME (n,_) => n
           | NONE => raise ERR "scamv_get_model" "unexpected error";
        in
          (n, v)
        end;

      val vars = free_vars word_relation;
      val vars_to_new = List.map var_to_new vars;
      val varnames_to_new = List.map (fn (a,b) => ((fst o dest_var) a, (fst o dest_var) b)) vars_to_new;

      val word_relation_newnames = subst (List.map (|->) vars_to_new) word_relation;
      val model_newnames = Z3_SAT_modelLib.Z3_GET_SAT_MODEL word_relation_newnames;
      val model = List.map (rev_model_name varnames_to_new) model_newnames;
      val _ = min_verb 4 (fn () => (print "SAT model:\n"; print_model model; print "\nSAT model finished.\n"));

    in
      model
    end;

(*
val model = [
 ("MEM", “FUN_FMAP ((K 0w) :word64->word8) 𝕌(:word64)”),
 ("MEM'", “FUN_FMAP ((K 0w) :word64->word8) 𝕌(:word64)”),
 ("R26", “0x80100020w:word64”),
 ("R26'", “0x80100000w:word64”),
 ("R28", “0x80100001w:word64”),
 ("R28'", “0x80100000w:word64”)
];
*)

fun scamv_process_model model =
    let
      val (s1, s2) =
        let
          val (primed, nprimed) = List.partition ((String.isSuffix "'") o fst) model;
          val primed_rm = List.map (fn (r,v) => ((remove_suffix "'") r,v)) primed;
        in
          (to_sml_Arbnums nprimed, to_sml_Arbnums primed_rm)
        end;

      val _ = List.app (fn (st_n, st) =>
          if embexp_params_checkmemrange st then () else
          raise ERR "scamv_process_model"
                    (st_n ^ " memory contains mapping out of experiment range." ^
                     "is there a problem with the constraints?")
        ) [("s1", s1), ("s2", s2)];

      fun mk_var_val_mapping m =
        let
          fun mk_var_val_eq (n,v) = mk_eq (mk_var (n, type_of v), v);
        in list_mk_conj (List.map mk_var_val_eq m) end;

      (* filter the model for registers to create the constraint "different from this state pair" *)
      fun is_a_mem (n,_) = List.exists (fn x => x = n) ["MEM'", "MEM"];
      val regs = List.filter (not o is_a_mem) model;
      val constraint = mk_neg (mk_var_val_mapping regs);
    in
      (s1, s2, constraint)
    end;

fun scamv_phase_rel_synth_init () =
    let
      val paths = valOf (!current_pathstruct);
      val enum_env = if (!do_obs_synth) andalso (!do_enum) then enumerate_vars (valOf (!current_prog_w_obs))
		     else default_enumeration_targets paths;
      val relation_enumeration =
          rel_synth_init paths (!current_obs_projection) (is_obs_projection_enabled ()) enum_env; (* TODO consider validity *)
    in
      relation_enumeration
    end;

fun scamv_phase_add_obs_default () =
    if !use_contract_obs_model then
	scamv_phase_add_obs_from_contract (!do_obs_synth andalso
					   isSome (!bir_scamv_synthLib.ground_truth_eval))
    else
	scamv_phase_add_obs ();

fun set_obs_model obs_model =
    case obs_model of
	NONE => scamv_phase_add_obs_default ()
      | SOME om => (printv 1 "Obs model set\n";
		    current_prog_w_obs := SOME om;
		    min_verb 3 (fn () => print_term om);
		    om);

fun scamv_per_program_init prog om =
    let
        val _ = reset ();

	val _ = min_verb 4 (fn () => (fn (_,_,_,(entry,_))=>
		print ("\nEntry: " ^ "0x" ^ (Arbnum.toHexString entry) ^ "\n")) prog);

        val _ = scamv_set_prog_state prog;

	val _ =
	    if !use_contract_obs_model then
		case !current_prog_binary_pathname of
		    SOME bin => current_prog_disasm_instrs :=
				SOME (bir_disasmLib.disassemble bin (exp_arch_to_string ArchARM8))
		  | NONE     => raise ERR "scamv_per_program_init" "binary filename not available"
	    else ();

	val _ = set_obs_model om;
        val _ = scamv_phase_symb_exec ();

        val result = scamv_phase_rel_synth_init ();
    in result end;

fun all_obs_not_present { a_run = (_,a_obs), b_run = (_,b_obs) } =
    let fun check xs = all (fn (b,_) => b = false) xs;
    in check a_obs andalso check b_obs
    end;

fun next_experiment all_exps next_relation =
    let
        open bir_expLib;

	(* measuring time*)
	val timer = (Time.now());

        (* ADHOC this constrains paths to only those where *)
	(* none of the observations appear *)
        val guard_path_spec =
            if !do_enum
            then if !do_obs_synth then (fn _ => true) else all_obs_not_present
            else (fn _ => true);

        val (path_spec, rel) =
	  (*   case !next_iter_rel of *)
		(* NONE        => valOf (next_relation guard_path_spec)  *)
	  (*     | SOME (p, r) => let val _ = next_iter_rel := NONE in (p, r) end *)
            valOf (next_relation guard_path_spec)
		        handle Option =>
                       raise ERR "next_experiment" "next_relation returned a NONE";
        val _ = min_verb 2 (fn () =>
                               (print "Selected path: ";
                                print (PolyML.makestring path_spec);
                                print "\n"));

        val _ = min_verb 3 (fn () =>
                               bir_exp_pretty_print rel);
        val _ = printv 4 ("Word relation\n");
        val new_word_relation = make_word_relation rel (!distinctness_constraint);
        val print_word_rel_wtypes = false;
        val term_to_string_sel = if print_word_rel_wtypes then term_to_string_wtypes else term_to_string;
        val _ = min_verb 4 (fn () =>
                               (print (term_to_string_sel new_word_relation);
                                print "\n"));
(*        val word_relation =
            case !current_word_rel of
                NONE => new_word_relation
	      (* r is a constraint used to build the next relation for path enumeration *)
              | SOME r => mk_conj (new_word_relation, r); *)
        val word_relation = mk_conj(new_word_relation, lookup_visited (!current_visited_map) path_spec)
                            handle NotFound => new_word_relation;

        val _ = printv 2 ("Calling Z3\n");
        val (s1, s2, new_constraint) = (scamv_process_model o scamv_get_model) word_relation;
        val _ = min_verb 1 (fn () =>
                               (print "s1:\n";
                                machstate_print s1;
                                print "\n"));
        val _ = min_verb 1 (fn () =>
                               (print "s2:\n";
                                machstate_print s2;
                                print "\n"));
        val _ = min_verb 4 (fn () =>
                               (print "new constraint:\n";
                                print (term_to_string_sel new_constraint);
                                print "\n"));

        val prog_id =
          case !current_prog_id of
             NONE => raise ERR "next_experiment" "currently no prog_id loaded"
           | SOME x => x;

        val _ =
            current_visited_map := add_visited (!current_visited_map) path_spec new_constraint;
        val _ =
            current_word_rel := SOME (lookup_visited_all_paths (!current_visited_map));
(*                        current_word_rel :=
            (case !current_word_rel of
                 NONE => SOME new_constraint
               | SOME cumulative =>
                 SOME ``^cumulative /\ ^new_constraint``); *)

	(* ------------------------- training start ------------------------- *)
        val paths = valOf (!current_pathstruct);
	(* list of training states *)
        val sts_o =
            if !do_training
            then
              SOME (
              compute_training_state (!current_full_specs)
                                     (!current_obs_projection)
				     false (* is_obs_projection_enabled () (* Note: no need *) *)
                                     (lookup_visited (!current_visited_map) path_spec)
                                     (fst (#a_run path_spec))
                                     paths)
            else
              NONE;
	(* ------------------------- training end ------------------------- *)
	(* val _ = print_term (valOf (!current_word_rel)); *)

        (* check with concrete-symbolic execution whether the observations are actually equivalent *)
        val lifted_prog_w_obs = case !current_prog_w_obs of
				    SOME x => x
				  | NONE => raise ERR "next_test" "no program found";

        val _ = if not (!do_conc_exec) then () else (
          let
            val ce_obs_comp = conc_exec_obs_compare (!current_obs_projection) lifted_prog_w_obs (s1, s2);
            val _ = if ce_obs_comp then () else
                raise ERR "next_experiment" "Experiment does not yield equal observations, won't generate an experiment.";
          in () end);

	(* show time *)
	(* Note: the first iteration takes longer if training states have to be computed, consider moving it *)
	val d_s = Time.- (Time.now(), timer) |> Time.toString;
	val _ = print ("Time to generate the experiment : "^d_s^"\n");
	(* val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n"); *)

	val dist =
	  if !do_obs_synth then
	    let
	      val dist = if isSome (!bir_scamv_synthLib.ground_truth_eval) then "true" else "false"
	    in [("distinguishable", dist)]
	    end
	  else [];

	val extra_metadata =
	    [("state_gen_id", !current_obs_model_id)
	   , ("time", d_s)
	   , ("run_ids", PolyML.makestring (path_id_of_runs path_spec))
	    (* , ("obs_rel", term_to_string_sel word_relation) *)]@
	    dist;
    in (prog_id, s1, s2, sts_o, extra_metadata)
    end;

fun save_experiments (prog_id, s1, s2, sts_o, extra_metadata) (entry,exits) =
    let
        (* create experiment files *)
	fun saving sts_o =
	  let
	    fun save_experiment (id, st_o) =
	      let
		val exp_id  =
		  run_create_exp
		    prog_id
		    ExperimentTypeStdTwo
		    (!hw_obs_model_id)
		    ([("1", s1), ("2", s2)]@(Portable.the_list (Option.map (fn st => ("train", st)) st_o)))
		    entry
		    exits
		    extra_metadata;
		val exp_gen_message = "Generated experiment: " ^ (embexp_logsLib.exp_handle_toString exp_id);
		val _ = if isSome st_o then
			  let
			    val _ = min_verb 1 (fn () =>
						 ((min_verb 2 (fn () =>
								print ("Train state path ID: " ^ (Int.toString id) ^ "\n")));
						  print "s_train:\n";
						  machstate_print (valOf st_o);
						  print "\n"));
			  in () end
			else ();
		val _ = run_log_prog exp_gen_message;
	      in () end
	  in
	    case sts_o of
		NONE => save_experiment (0, NONE)
	      | SOME [] => ()
	      | SOME ((id,st_o)::nil) => save_experiment (id, st_o)
	      | SOME ((id,st_o)::sts) => (save_experiment (id, st_o);
					  saving (SOME sts))
	  end
	val _ = saving sts_o;
    in ()
    end;

fun scamv_test_main tests (prog_id, prog_lifted, binfilename, entry_and_exits) test_om =
    let
	val _ = if ((List.null o snd) entry_and_exits) then
	            raise ERR "scamv_test_main" "no exit point defined" else ();

	val (full_specs, validity, next_relation) = scamv_per_program_init (prog_id, prog_lifted, binfilename, entry_and_exits) test_om;
	val _ = current_full_specs := full_specs;

	val pcomb =
	    case (!current_pathstruct) of
		SOME p => path_multicombinations ((num_paths p), 2)
	      | NONE => raise ERR "scamv_test_main" "no pathstruct is currently set up";

	val _ =
	    if pcomb = length (!current_full_specs) then () else
	    raise ERR "scamv_test_main" "path multi-combinations error";

	val exit_threshold = if (!do_obs_synth) then pcomb else tests;

	val retry_limit = 100;
	fun check_retry_limit r =
          if r >= exit_threshold + retry_limit * pcomb then (
            log_prog_exception GenRetryLimitReached;
            raise GenRetryLimitReached
          ) else ();

	fun init_tests () = (
	    current_word_rel := NONE;
	    current_full_specs := [];
	    current_visited_map := init_visited ());

	fun do_tests _ 0 = ()
	  | do_tests 0 n =
	    raise TestGenFailed (tests - n,
	              ("couldn't generate new test cases for " ^
	              (Int.toString exit_threshold) ^ " times"))
	  | do_tests r n =
	    (handle_locinfo print (fn () =>
		  let val exp_data = next_experiment [] next_relation;
		  in
		    (save_experiments exp_data entry_and_exits;
		     do_tests exit_threshold (n-1))
		    handle e as TestGenFailed _      => PolyML.Exception.reraise e
		         | e as GenRetryLimitReached => PolyML.Exception.reraise e
                         | e => (  
                           if !do_obs_synth then (
                             log_prog_exception e;
                             check_retry_limit r;
                             do_tests (r + pcomb) n
                           ) else
                             PolyML.Exception.reraise e
                         )
		  end))

	    handle e as Thread.Interrupt => (
              run_log_prog "Keyboard interrupt!\n";
	      PolyML.Exception.reraise e)
		 | e as TestGenFailed _      => PolyML.Exception.reraise e
		 | e as GenRetryLimitReached => PolyML.Exception.reraise e
		 | e => (
		    log_prog_exception e;
		    do_tests (r-1) n
		    )
    in
      ((do_tests exit_threshold tests;
        init_tests ())
       handle e =>
         (init_tests ();
          PolyML.Exception.reraise e))
    end;


local

exception ObsSynthEx of string
exception ContractObsSynthEx of string

fun run_log_prog_synth message =
    run_log_prog ("synthesis: " ^ message);

fun gen_positive_examples prog gtid =
    let
	val n_pexs =
	    case (!bir_scamv_synthLib.synth_w_pos_examples) of
		SOME n => n
	      | NONE => raise ERR "gen_positive_examples" "positive examples must be enabled";

	val t =	case (!bir_scamv_synthLib.do_synth_eval) of
		    NONE => n_pexs
		  | SOME n => n + n_pexs;

	val save_current_obs_model_id = !current_obs_model_id;
	val save_current_prog_w_obs = !current_prog_w_obs;

	fun restore () = (
	    current_obs_model_id := save_current_obs_model_id;
	    current_prog_w_obs := save_current_prog_w_obs;
	    bir_scamv_synthLib.ground_truth_eval := SOME gtid;
	    min_verb 6 (fn () =>
			   (print ("\nCurrent Obs Model: " ^ (!current_obs_model_id) ^ "\n")))
	);

	val _ = current_obs_model_id := gtid;
	val _ = bir_scamv_synthLib.ground_truth_eval := NONE;
	val _ = min_verb 6 (fn () =>
			       (print ("\nChange Obs Model: " ^ (!current_obs_model_id) ^ "\n")));

	val om = SOME (scamv_phase_add_obs_default ());

	val _ =
	    (scamv_test_main t prog om; restore ())
	    handle TestGenFailed (0,_) => (
	           restore ();
	           raise ERR "gen_positive_examples" "no positive examples generated")
		 | e => (
	           restore ();
	           PolyML.Exception.reraise e)
    in
	()
    end;

fun add_positive_examples prog =
    case (!bir_scamv_synthLib.ground_truth_eval) of
	NONE => ()
      | SOME gtid => gen_positive_examples prog gtid;

in


fun obs_synth_eval (prog_id, prog_lifted, binfilename, entry_and_exits) =
    case (!bir_scamv_synthLib.do_synth_eval) of
	NONE => ([],[],[])
      | SOME nt =>
	bir_scamv_synthLib.synth_eval_test_set binfilename entry_and_exits
	handle e => (bir_scamv_synthLib.reset ();
		     run_log_prog_synth (PolyML.makestring e);
		     PolyML.Exception.reraise e);

fun obs_synthesis_end (prog_id, prog_lifted, binfilename, entry_and_exits) message =
    let
      val (metrics,stats,eval_extra) =
	  if not (!bir_scamv_synthLib.do_synth_eval_iter) then
	      obs_synth_eval (prog_id, prog_lifted, binfilename, entry_and_exits)
	  else ([],[],[]);

      val extra_metadata =
	  [("synth_tot_time", bir_scamv_synthLib.synth_timer_stop ())]@
	  metrics@
	  eval_extra;

      val _ = bir_scamv_synthLib.save_synth_prog_metadata prog_id extra_metadata;
      val _ = print (embexp_logsLib.prog_handle_toString prog_id  ^ "\n");
    in
    (run_log_prog_synth message;
     print ("\n" ^ message ^ "\n");
     bir_scamv_synthLib.reset ()
    )
    end;

fun obs_synthesis current_synth_iter_count tests (prog_id, prog_lifted, binfilename, entry_and_exits) =
    let
	val _ =  if (isSome (!bir_scamv_synthLib.synth_w_pos_examples) andalso
		     not (isSome (!bir_scamv_synthLib.current_positive_exps))) then
		     add_positive_examples (prog_id, prog_lifted, binfilename, entry_and_exits)
		 else ();

	val _ = bir_scamv_synthLib.check_synth_iter_limit current_synth_iter_count
	        handle bir_scamv_synthLib.SynthIterationLimitExceeded =>
		    raise ObsSynthEx "synthesis iteration limit exceeded";

	val run_name = (SOME o snd) (get_holba_run_id_and_name ());
	val exp_list_id = get_holba_run_exp_list_id ();
	val exp_listname = get_exp_listname exp_list_id;
	val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");

	val bprog = prog_lifted;
	val bprog_w_obs = (valOf (!current_prog_w_obs));
	val is_ground_truth = isSome (!bir_scamv_synthLib.ground_truth_eval);
	(* val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n"); *)

	val (cexs,pexs) =
	    bir_scamv_synthLib.set_examples_for_synth prog_id exp_list_id run_name is_ground_truth
	    handle bir_scamv_synthLib.NoCounterexamplesFound => raise ObsSynthEx "no counterexamples found";

	(* Note: cache first positive examples *)
	val pexs_all =
	    case (!bir_scamv_synthLib.current_positive_exps) of
		NONE => (bir_scamv_synthLib.current_positive_exps := SOME pexs; pexs)
	      | SOME cached_pexs => bir_scamv_synthLib.combine_positive_exps cached_pexs pexs;

	val synth_output_list =
	    bir_scamv_synthLib.bir_synth_run bprog bprog_w_obs binfilename entry_and_exits is_ground_truth run_name (cexs,pexs_all) (!current_prog_disasm_instrs) (!use_contract_obs_model);

	val repaired_prog = bir_scamv_synthLib.bir_synth_repair prog_id bprog_w_obs synth_output_list;

	val (metrics,stats,eval_extra) =
	    if (!bir_scamv_synthLib.do_synth_eval_iter) then
		bir_scamv_synthLib.synth_eval_test_set binfilename entry_and_exits
	    else ([],[],[]);

(*
        val addIndents = true;
        val serialize = if addIndents then Json.serialiseIndented else Json.serialise;
        val synth_json = synth_data_to_json exp_listname exp_entries synth_output_list (metrics,stats);
*)
	val synth_metadata =
	    [(* ("synth_json", serialize synth_json), *)
	     (* ("ground_truth", valOf (!ground_truth_eval)), *)
	     ("repaired_prog", term_to_string repaired_prog)]@
	    bir_scamv_synthLib.synth_data_to_metadata synth_output_list@
	    metrics@
	    eval_extra;

	val _ = bir_scamv_synthLib.save_synth_prog_metadata prog_id synth_metadata;

	(* val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n"); *)

	val success =
	    scamv_test_main
		tests
		(prog_id, prog_lifted, binfilename, entry_and_exits)
		(!bir_scamv_synthLib.current_prog_repaired)
	    handle TestGenFailed (0,_) =>
	           raise ObsSynthEx "no experiments generated"
	         | TestGenFailed (k,_) =>
	           run_log_prog_synth ("only " ^ Int.toString k ^" experiments were generated\n")
    in
	obs_synthesis current_synth_iter_count tests (prog_id, prog_lifted, binfilename, entry_and_exits)
    end;

fun obs_synthesis_start tests prog =
  let
    val _ = bir_scamv_synthLib.reset ();

    val fresh_synth_iter_count = bir_scamv_synthLib.synth_iter_count_gen ();

    val synth_success =
      (handle_locinfo print (fn () =>
      obs_synthesis fresh_synth_iter_count tests prog
        handle ObsSynthEx msg => obs_synthesis_end prog msg); true)
	handle e => (
          log_prog_exception e;
	  false
	);
  in
    if synth_success then
      ()
    else
      (bir_scamv_synthLib.reset ();
       raise ERR "obs_synthesis::synth_success" "synthesis failure")
  end;

fun contract_obs_synthesis tests (prog_id, prog_lifted, binfilename, entry_and_exits) =
    let
	val _ =  if (isSome (!bir_scamv_synthLib.synth_w_pos_examples) andalso
		     not (isSome (!bir_scamv_synthLib.current_positive_exps))) then
		     add_positive_examples (prog_id, prog_lifted, binfilename, entry_and_exits)
		 else ();

	val run_name = (SOME o snd) (get_holba_run_id_and_name ());
	val exp_list_id = get_holba_run_exp_list_id ();
	val exp_listname = get_exp_listname exp_list_id;
	val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");

	val bprog = prog_lifted;
	val bprog_w_obs = (valOf (!current_prog_w_obs));
	val is_ground_truth = isSome (!bir_scamv_synthLib.ground_truth_eval);

	val _ =
	    bir_scamv_synthLib.set_examples_for_synth prog_id exp_list_id run_name is_ground_truth
	    handle bir_scamv_synthLib.NoCounterexamplesFound => raise ContractObsSynthEx "no counterexamples found";

	val repaired_prog = bir_contract_interfaceLib.add_contract_min_to_prog prog_id bprog bprog_w_obs (!use_contract_obs_model) (!current_prog_disasm_instrs);

	val (metrics,stats,eval_extra) =
	    if is_ground_truth andalso (!bir_scamv_synthLib.do_synth_eval_iter) then
		bir_scamv_synthLib.synth_eval_test_set binfilename entry_and_exits
	    else ([],[],[]);

	val synth_metadata =
	    [(* ("ground_truth", valOf (!ground_truth_eval)), *)
	     ("repaired_prog", term_to_string repaired_prog)]@
	    metrics@
	    eval_extra;

	val _ = bir_scamv_synthLib.save_synth_prog_metadata prog_id synth_metadata;

	val success = scamv_test_main
			  tests
			  (prog_id, prog_lifted, binfilename, entry_and_exits)
			  (!bir_scamv_synthLib.current_prog_repaired)
	              handle TestGenFailed (0,_) => raise ContractObsSynthEx "no experiments generated";
    in
	if isSome (!bir_scamv_synthLib.ground_truth_eval) then
	    (* Note: to continue to repair an unsound contract call again obs_synthesis_start *)
	    raise ContractObsSynthEx "contract failure, experiments generated"
	else
	    ()
    end;

fun synth_contract_obs_model run_name_o prog_store_fun tests obs_synth_tests =
    let
      val _ = print "\nSynthesis of contract obs model...\n";
      val (_, run_name, prog_list_id, exp_list_id) =
	case run_name_o of
	  NONE =>
	    let val (run_id, run_name) = get_holba_run_id_and_name ();
		val prog_list_id = get_holba_run_prog_list_id ();
		val exp_list_id = get_holba_run_exp_list_id ();
	    in (run_id, run_name, prog_list_id, exp_list_id) end
	| SOME rn => get_run_by_name rn;

      val contract_obs_model =
	  bir_contract_interfaceLib.gen_contract_obs_model (run_name, prog_list_id, exp_list_id) (!use_contract_obs_model);

      val _ = bir_contract_interfaceLib.print_contract_obs_model contract_obs_model;
      val _ =
	  if isSome (!bir_scamv_synthLib.current_last_exp_id) then ()
	  else bir_scamv_synthLib.set_current_last_exp_id exp_list_id;

      val contract_synth_tests = !do_com_synth_eval;
      (* Note: we don't need training data because we are only in the validation phase *)
      val num_tests = if obs_synth_tests <> 0 then tests - obs_synth_tests
		      else raise ERR "synth_contract_obs_model" "number of tests cannot be 0";
      val _ = if isSome (!bir_scamv_synthLib.ground_truth_eval)
	      then bir_scamv_synthLib.synth_w_pos_examples := SOME 0
	      else ();

      fun errmsgfun e = "Skipping program due to exception in pipeline:\n" ^ PolyML.makestring e ^ "\n***\n";

      fun scamv_test_main_core t (prog_id, prog_lifted, binfilename, list_entries_and_exits) =
	let
	  val _ = reset();

	  val obs_model_to_test = NONE;

	  fun test_main [] = ()
	    | test_main (enexs::rest) =
	      let
		val success =
		  (handle_locinfo print (fn () =>
		  scamv_test_main t (prog_id, prog_lifted, binfilename, enexs) obs_model_to_test); true)
		    handle e => (
		      log_prog_exception e;
		      false
		    );

		val _ =
		  if success then
		    let
		      val synth_success =
		        (handle_locinfo print (fn () =>
			contract_obs_synthesis obs_synth_tests (prog_id, prog_lifted, binfilename, enexs)
			  handle ContractObsSynthEx msg =>
				 obs_synthesis_end (prog_id, prog_lifted, binfilename, enexs) msg
			       | ObsSynthEx _ =>
				 synth_contract_obs_model run_name_o prog_store_fun num_tests obs_synth_tests); true)
			  handle e => (
				 log_prog_exception e;
				 false);
		    in
	              if synth_success then
			()
		      else
			(bir_scamv_synthLib.reset ();
			 raise ERR "contract_obs_synthesis::synth_success" "contract synthesis failure")
		    end
		  else ();
	      in
		test_main rest
	      end;
	in
	  test_main list_entries_and_exits
	end;

      fun contract_obs_model_validation 0 = ()
	| contract_obs_model_validation n =
            (printv 1 ("Iteration: " ^ PolyML.makestring (valOf contract_synth_tests - n) ^ "\n");
             ((handle_locinfo print (fn () =>
              let val _ = bir_scamv_synthLib.synth_timer_start ();
		  val prog = prog_store_fun ();
	      in
		scamv_test_main_core num_tests prog
		handle e => (run_log_prog (errmsgfun e); PolyML.Exception.reraise e)
              end))
              handle e as Thread.Interrupt => (
                        run_log "Keyboard interrupt!\n";
                        PolyML.Exception.reraise e)
                   | e => print (errmsgfun e));
             contract_obs_model_validation (n-1));

    in
      case contract_synth_tests of
	SOME t => contract_obs_model_validation t
      | NONE => ()
    end;

end (* local *)

fun scamv_extract_traces (prog_id, prog_lifted, binfilename, enexs) =
    let
	open embexp_logsLib;
	val run_name_o = NONE;
	val exp_list_id = get_holba_run_exp_list_id ();
	val exp_listname = get_exp_listname exp_list_id;
	val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");

	val exp_entries =
	    get_exp_list_entries exp_list_id;
	val exps =
	    get_exp_list_entries_by_prog_id exp_list_id prog_id;

	val current_entries_and_exps =
	    List.rev (List.foldl (fn ((eid1,logsexp),acc) =>
				     case (List.find (fn (eid2,_) => eid1 = eid2) exp_entries) of
					 SOME (_,ehid) => ((eid1,ehid),logsexp)::acc
				       | NONE => acc) [] exps);

	val _ =
	    print ((List.foldl (fn (((eid,_),_),s) => s ^ (Int.toString eid) ^ ", " )
			       "Current experiments:\n" current_entries_and_exps) ^ "\n");

	val ehlist = List.map fst current_entries_and_exps;
	val _ =  print "Checking the results of experiments...\n";
	val _ = check_exp_list_is_running ehlist;

	val exps_w_res =
	    List.map (fn ((eid,ehid),logsexp) =>
			 let
			     val states =
				 case logsexp of
				     LogsExp (_,_,_,Json.OBJECT inputs,_,_) => inputs
				   | _ => raise ERR "scamv_extract_traces" "exp inputs are not as expected";
			 in
			     case get_exp_metadata_value_by_kind ehid "result" run_name_o of
				 SOME res => (eid,res,states)
			       | NONE => raise ERR "scamv_extract_traces" "exp result not found"
			 end
		     ) current_entries_and_exps;

	val bprog_w_obs =
	    case !current_prog_w_obs of
		SOME d => d
	      | NONE => raise ERR "scamv_extract_traces" "bir program not available";

	val regs = NONE;

	val tracesfilename =
	    bir_extract_traceLib.extract_traces_to_file
		prog_lifted
		bprog_w_obs
		binfilename
		enexs
		exps_w_res
		regs
		(!current_prog_disasm_instrs)
		(!use_contract_obs_model);
    in ()
    end;

fun scamv_test_main_core tests (prog_id, prog_lifted, binfilename, list_entries_and_exits) =
    let
	val _ = reset();

	val obs_model_to_test = NONE;

	val obs_synth      = !do_obs_synth;
	val extract_traces = !do_extract_traces;
	val patching       = !do_patching;

	val obs_synth_tests = case (!bir_scamv_synthLib.do_synth_eval) of
				  NONE => tests
				| SOME tests_eval => tests - tests_eval;

	fun test_main [] = ()
	  | test_main (enexs::rest) =
	    let
	      val success =
		(handle_locinfo print (fn () =>
		scamv_test_main tests (prog_id, prog_lifted, binfilename, enexs) obs_model_to_test); true)
		  handle e => (
		    log_prog_exception e;
		    false
		  );

	      val _ =
		if success then (

		  if obs_synth then
		    obs_synthesis_start obs_synth_tests (prog_id, prog_lifted, binfilename, enexs)
		  else ();

		  if extract_traces then
		    scamv_extract_traces (prog_id, prog_lifted, binfilename, enexs)
		  else ()

		) else ();
	    in
	      test_main rest
	    end;

    in
	test_main list_entries_and_exits;

	(* Note: old code *)
	if patching then
	    (scamv_patchLib.reset ();
	     scamv_patchLib.test_last_exps (!board_type) patching)
	else
	    ()
    end;

fun scamv_test_single_file filename =
    let val prog = prog_gen_store_fromfile filename ();
    in scamv_test_main_core 1 prog
    end;

fun show_error_no_free_vars (id,_) =
    print ("Program " ^ id ^ " skipped because it has no free variables.\n");

fun match_prog_gen gen sz generator_param =
    case gen of
        gen_rand => (
          case generator_param of
              SOME x => prog_gen_store_rand x  sz
            | NONE   => prog_gen_store_rand "" sz)
      | qc => (case generator_param of
              SOME x => prog_gen_store_a_la_qc x sz
            | NONE   => raise ERR "match_prog_gen::qc" "qc type needs to be specified as generator_param")
      | slice => prog_gen_store_rand_slice sz
      | from_file => (case generator_param of
              SOME x => prog_gen_store_fromfile x
            | NONE   => raise ERR "match_prog_gen::from_file" "file needs to be specified as generator_param")
      | from_list    => (case generator_param of
              SOME x => prog_gen_store_list x
            | NONE   => raise ERR "match_prog_gen::from_list" "list needs to be specified as generator_param")
      | from_binary  => (case generator_param of
              SOME x => prog_gen_store_frombinary x NONE
            | NONE   => raise ERR "match_prog_gen::from_binary" "binary needs to be specified as generator_param")
      | from_llvm    => (case generator_param of
              SOME x => prog_gen_store_fromllvm x
            | NONE   => raise ERR "match_prog_gen::from_llvm" "llvm needs to be specified as generator_param")
      | prefetch_strides => prog_gen_store_prefetch_stride sz
      | _ => raise ERR "match_prog_gen" ("unknown generator type: " ^ (PolyML.makestring gen));

fun match_obs_model obs_model =
    case obs_model of
        mem_address_pc =>
        "mem_address_pc"
      | mem_address_pc_lspc =>
        "mem_address_pc_lspc"
      | cache_tag_index  =>
        "cache_tag_index"
      | cache_tag_only =>
        "cache_tag_only"
      | cache_index_only =>
        "cache_index_only"
      | cache_tag_index_pc =>
        "cache_tag_index_pc"
      | cache_tag_index_part =>
        "cache_tag_index_part"
      | cache_speculation =>
        "cache_speculation"
      | cache_speculation_idx =>
        "cache_speculation_idx"
      | cache_speculation_first =>
        "cache_speculation_first"
      | cache_straightline =>
        "cache_straightline"
      | cache_tag_index_part_page =>
        "cache_tag_index_part_page"
      | cache_st2ld_bypass =>
        "cache_st2ld_bypass"
      | pc_only =>
        "pc_only"
      | empty =>
        "empty"
      | rfc =>
        "rfc"
      | silent_store =>
        "silent_store"
      | mul =>
        "mul"
      | ibex_small =>
        "ibex_small"
      | ibex_mult_div =>
        "ibex_mult_div"
      | ibex_slice =>
        "ibex_slice"
      | ibex_opt =>
        "ibex_opt"
      | synth =>
        "synth"
      | _ => raise ERR "match_obs_model" ("unknown obs_model " ^ PolyML.makestring obs_model);

fun match_hw_obs_model hw_obs_model =
    case hw_obs_model of
        hw_cache_tag_index  =>
        "cache_multiw"
      | hw_cache_index_numvalid =>
        "cache_multiw_numinset"
      | hw_cache_tag_index_part =>
        "cache_multiw_subset"
      | hw_cache_tag_index_part_page =>
        "cache_multiw_subset_page_boundary"
      | hw_cycles =>
        "cycles"
      | _ => raise ERR "match_hw_obs_model" ("unknown hw_obs_model: " ^ (PolyML.makestring hw_obs_model));

fun scamv_run { max_iter = m, prog_size = sz, max_tests = tests, enumerate = enumerate
              , generator = gen, generator_param = generator_param
              , obs_model = obs_model, hw_obs_model = hw_obs_model
              , refined_obs_model = refined_obs_model, obs_projection = proj
              , verbosity = verb
	      , seed_rand = seed_rand
	      , seed_manual = seed_manual_o
	      , do_training = train
              , run_description = descr_o
	      , run_name = run_name_o
	      , exec_conc = doexecconc
	      , angr_symbexec = angr_se
	      , do_patching = patching
	      , do_obs_synthesis = obs_synth
	      , synth_depth = synth_depth
	      , synth_counterexamples = synth_cex
	      , do_synth_w_pos_examples = synth_w_pex
	      , do_synth_ground_truth_eval = ground_truth_obs_model
	      , do_synth_eval = synth_eval
	      , do_contract_obs_model_synth = contract_obs_model_synth
	      , do_com_synth_eval = com_synth_eval
	      , use_contract_obs_model = use_com } =
    let

	val _ = case seed_manual_o of
		    SOME s => bir_randLib.rand_seed_set s
		  | NONE => bir_randLib.rand_isfresh_set seed_rand;

	val _ = case run_name_o of
		    NONE => run_init descr_o
		  | SOME run_name => set_holba_run_id_by_name run_name descr_o;

        val _ = do_enum := enumerate;
        val _ = do_training := train;
        val _ = do_conc_exec := doexecconc;
        val _ = current_obs_projection := proj;
	val _ = angr_symbexec := angr_se;
	val _ = do_patching := patching;
	val _ = board_type := "rpi4";

	val _ = do_obs_synth := obs_synth;
	val _ = bir_scamv_synthLib.synth_counterexamples := synth_cex;
	val _ = bir_scamv_synthLib.synth_w_pos_examples := synth_w_pex;
	val _ = bir_scamv_synthLib.set_ground_truth_eval (Option.map match_obs_model ground_truth_obs_model);
	val _ = bir_scamv_synthLib.do_synth_eval := synth_eval;
	val _ = bir_scamv_synthLib.synth_depth := synth_depth;
	val _ = if isSome (!bir_scamv_synthLib.ground_truth_eval) then
		    (experimentsLib.allow_flags := true) else ();
	val _ = do_contract_obs_model_synth := contract_obs_model_synth;
	val _ = do_com_synth_eval := com_synth_eval;
	val _ = use_contract_obs_model := use_com;

	val _ =
	    (* Note: consistency check - ensure exactly one run exists in the db,
		     fix metadata names (e.g. "result"), etc. *)
	    if obs_synth then
		let val runs = embexp_logsLib.query_all_runs ();
		in
		  case runs of
		      [x] => ()
		    | _ => raise ERR "scamv_run" "temporary check: expected one run in the db"
		end
	    else ();

	val num_tests =
	    if (!do_obs_synth) then
		if (tests <> 0) then
		case (!bir_scamv_synthLib.do_synth_eval) of
		    NONE => (bir_scamv_synthLib.do_synth_eval_iter := false;
			     tests)
		  | SOME tests_eval => tests + tests_eval
		else
		    raise ERR "scamv_run" "synthesis cannot be done with 0 experiments"
	    else tests;
        
        val prog_store_fun =
            match_prog_gen gen sz generator_param;

        val _ =
            current_obs_model_id := match_obs_model obs_model;

	(* Note: based on obs_model_id and obs synthesis *)
	val _ = distinctness_constraint := set_distinctness_constraint ();

        val _ =
            current_refined_obs_model_id := Option.map match_obs_model refined_obs_model;

        val _ =
            hw_obs_model_id := match_hw_obs_model hw_obs_model;

        val config_str =
          "Scam-V set to the following test params:\n" ^
          ("Program generator    : " ^ PolyML.makestring gen ^ "\n") ^
          ("Prog gen params      : " ^ PolyML.makestring generator_param ^ "\n") ^
          ("Observation model    : " ^ !current_obs_model_id ^ "\n") ^
          ("Refined observation model: " ^ PolyML.makestring (!current_refined_obs_model_id) ^ "\n") ^
          ("Projection model: " ^ PolyML.makestring proj ^ "\n") ^
          ("HW observation model : " ^ !hw_obs_model_id ^ "\n") ^
          ("Enumerate            : " ^ PolyML.makestring (!do_enum) ^ "\n") ^
          ("Train branch pred.   : " ^ PolyML.makestring (!do_training) ^ "\n") ^
          ("Execute concretely   : " ^ PolyML.makestring (!do_conc_exec) ^ "\n") ^
          ("Run description text : " ^ PolyML.makestring descr_o ^ "\n") ^
	  ("Use angr symbolic execution : " ^ PolyML.makestring (!angr_symbexec) ^ "\n") ^
	  ("Patching : " ^ PolyML.makestring (!do_patching) ^ "\n") ^
	  ("Obs model synthesis             : " ^ PolyML.makestring (!do_obs_synth) ^ "\n") ^
	  ("Synthesis depth                 : " ^ PolyML.makestring (!bir_scamv_synthLib.synth_depth) ^ "\n") ^
	  ("Synthesis counterexamples       : " ^ PolyML.makestring (!bir_scamv_synthLib.synth_counterexamples) ^ "\n") ^
	  ("Synthesis with positve examples : " ^ PolyML.makestring (!bir_scamv_synthLib.synth_w_pos_examples) ^ "\n") ^
	  ("Synthesis ground truth model    : " ^ PolyML.makestring (!bir_scamv_synthLib.ground_truth_eval) ^ "\n") ^
	  ("Synthesis evaluation            : " ^ PolyML.makestring (!bir_scamv_synthLib.do_synth_eval) ^ "\n") ^
	  ("Contract Obs Model synthesis    : " ^ PolyML.makestring (!do_contract_obs_model_synth) ^ "\n") ^
	  ("Contract synthesis evaluation   : " ^ PolyML.makestring (!do_com_synth_eval) ^ "\n") ^
	  ("Use Contract Obs Model          : " ^ PolyML.makestring (!use_contract_obs_model) ^ "\n");

        val _ = run_log config_str;
        val _ = min_verb 1 (fn () => print config_str);

        fun skipProgExText e = "Skipping program due to exception in pipeline:\n" ^ PolyML.makestring e ^ "\n***\n";
        
        fun main_loop 0 = ()
         |  main_loop n =
            (printv 1 ("Iteration: " ^ PolyML.makestring (m - n) ^ "\n");
             ((handle_locinfo print (fn () =>
              let val _ = if obs_synth then bir_scamv_synthLib.synth_timer_start () else ();
		  (* val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n"); *)
		  val prog = prog_store_fun ();
	      in
		scamv_test_main_core num_tests prog
		handle e => (run_log_prog (skipProgExText e); PolyML.Exception.reraise e)
              end))
              handle e as Thread.Interrupt => (
                        run_log "Keyboard interrupt!\n";
                        PolyML.Exception.reraise e)
                   | e => print (skipProgExText e));
	     main_loop (n-1))

	fun contract_obs_model_synth_run () =
	    if (!do_contract_obs_model_synth) then
	    synth_contract_obs_model NONE prog_store_fun num_tests tests else ();

    in
        ((handle_locinfo print (fn () => (main_loop m;
					  contract_obs_model_synth_run ())))
         handle _ => ()); run_finalize ()(* ; print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n") *)
    end;

fun scamv_run_with_opts () =
    let val cfg = scamv_getopt_config ();
    in
        scamv_run cfg
    end;

end;
