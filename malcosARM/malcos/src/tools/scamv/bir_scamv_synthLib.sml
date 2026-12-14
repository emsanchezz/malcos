structure bir_scamv_synthLib =
struct

local
  open HolKernel Parse boolLib bossLib;

  open embexp_logsLib;
  open experimentsLib;
  open persistenceLib;
  open bir_fileLib;
  open bir_utilLib;
  open bir_synthLib;

  open bir_expSyntax bir_immSyntax bir_envSyntax bir_exp_immSyntax bir_exp_memSyntax;

  open bslSyntax;

  (* error handling *)
  val libname  = "bir_scamv_synthLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname


in

(* ====== Synthesis configuration parameters ====== *)
val (synth_depth : string option ref) = ref NONE;
val (synth_counterexamples : int option ref) = ref NONE;
val (synth_w_pos_examples : int option ref) = ref NONE;
val (ground_truth_eval : string option ref) = ref NONE;
val (do_synth_eval : int option ref) = ref NONE;
val (do_synth_eval_iter : bool ref) = ref true;
val (eval_training_data : bool ref) = ref false;


val (current_prog_repaired : term option ref) = ref NONE;
val (current_idx_metadata : int ref) = ref 0;
val (current_last_exp_id : (int * exp_handle) option ref) = ref NONE;
val (synth_timer_ref : Time.time option ref) = ref NONE;



type exp_inputs = (string * Json.json) list;
type label = string;
datatype expstates = ExpStates of (label * exp_inputs);
datatype runids = ExpRunIDs of (int * int);
datatype part_exp = PartExp of (runids * (int * expstates)) list;
type part_struct = part_exp list;

val (current_positive_exps : ((int * exp_handle) * expstates) list option ref) = ref NONE;
val (current_test_exps     : ((int * exp_handle) * expstates) list option ref) = ref NONE;
val (current_train_exps    : ((int * exp_handle) * expstates) list option ref) = ref NONE;


fun reset () =
  (current_prog_repaired := NONE;
   current_positive_exps := NONE;
   current_test_exps := NONE;
   current_train_exps := NONE;
   current_idx_metadata  := 0);

fun set_ground_truth_eval obs_model =
    ground_truth_eval := obs_model;

fun set_current_last_exp_id exp_list_id =
    current_last_exp_id := SOME (List.last (get_exp_list_entries exp_list_id));

fun save_all_current_train_exps train_exps_to_save =
    case (!current_train_exps) of
	NONE => current_train_exps := SOME train_exps_to_save
      | SOME train_exps => current_train_exps := SOME (train_exps @ train_exps_to_save);



(* ====== Exceptions ====== *)
exception NoCounterexamplesFound;
exception SynthIterationLimitExceeded;

fun synth_iter_count_gen () =
    stateful_tabulate (fn x => x);
fun check_synth_iter_limit curr_count =
    let val curr = curr_count ();
    in
      if curr >= 99 then
	raise SynthIterationLimitExceeded
      else ()
    end;

(* ====== Synthesis timer ====== *)
fun synth_timer_start () =
    synth_timer_ref := SOME (Time.now ());
fun synth_timer_stop () =
    case (!synth_timer_ref) of
	SOME t => Time.toString (Time.- (Time.now (), t))
      | NONE => raise ERR "synth_timer_stop" "no active timer to stop";



(* ================================================ *)
fun num_parts (ps : part_struct) = length ps;

fun compare_exp_runids (ExpRunIDs (x,y)) (ExpRunIDs (x',y')) =
    x = x' andalso y = y';

fun compare_exp (rids1, _) (rids2, _) =
    compare_exp_runids rids1 rids2;

fun add_exp_to_partition exp (PartExp p) =
    (PartExp (p@[exp]));

fun add_exps_to_partition exps (PartExp p) =
    (PartExp (p@exps));

fun merge_partitions (PartExp p1) (PartExp p2) =
    (PartExp (p1@p2));

fun unpack_expstates (PartExp p) =
    List.map (fn (_,(eid,ExpStates (res,states))) => (eid,res,states)) p;

fun print_partexps partexps =
    let fun print_partexp (PartExp p) =
	    let
	      val partexp_str = List.foldl (fn ((_,(eid,_)),s) =>
				  s ^ (Int.toString eid) ^ ", ") "" p;
	    in print ("[" ^ (partexp_str) ^ "]\n")
	    end;

	val _ = print "Experiment Partitions:\n";
    in List.app print_partexp partexps
    end

fun enable_all_positive_together () =
    case (!synth_w_pos_examples) of
	NONE => false
      | SOME 0 => false
      | SOME _ => true (* set this to false to disable all positive *);

fun extract_inputs_from_logexp logexp =
    case logexp of
	LogsExp (_,_,_,Json.OBJECT inputs,_,_) => inputs
      | _ => raise ERR "extract_inputs_from_logexp" "exp inputs are not as expected";

fun extract_full_from_logexp logexp =
    case logexp of
	LogsExp (prog_id,_,_,Json.OBJECT inputs,en,exs) =>
        (prog_id, inputs, en, exs)
      | _ => raise ERR "extract_full_from_logexp" "exp inputs are not as expected";

fun get_exp_prog_ids_w_inputs exp_list_id =
    List.map (fn (eid, logexp) => (eid, extract_full_from_logexp logexp))
             (get_exp_list_entries_full exp_list_id);

fun retrieve_exp_inputs_by_explistid exp_list_id =
    List.map (fn (eid, logexp) => (eid, extract_inputs_from_logexp logexp))
             (get_exp_list_entries_full exp_list_id);

fun retrieve_exp_inputs_by_expids exp_entries =
    let
      fun retrieve_exp_inputs_by_expid ehid =
	case get_exps [ehid] of
	    [logexp] => extract_inputs_from_logexp logexp
	  | _ => raise ERR "retrieve_exp_inputs_by_expids" "expected exactly one match"
    in
      List.map (fn (eid,ehid) => (eid, retrieve_exp_inputs_by_expid ehid)) exp_entries
    end;

fun parseIntPairStr str =
    let
      fun match_bracket left right s =
          if not (String.size s = 0) andalso
	     String.sub(s,0) = left andalso
	     String.sub(s,String.size s - 1) = right
        then String.extract(s,1,SOME(size s - 2))
	else raise ERR "parseIntPairStr::match_bracket" "brackets not as expected";

      fun parseIntPair s =
	case String.tokens (fn c => c = #",") s of
	    [x, y] => (Int.fromString x,
		       Int.fromString (case (String.explode y) of
					   #" "::ys => (String.implode ys)
					 | _ => raise ERR "parseIntPairStr::parseIntPair" "y not as expected"))
	  | _ => raise ERR "parseIntPairStr::parseIntPair" "x and y not as expected";
    in
      case (parseIntPair (match_bracket #"(" #")" str)) of
	  (SOME x, SOME y) => (x, y)
	| _ => raise ERR "parseIntPairStr" "pair parsing error"
    end

fun splitStringByChar str (c: char) =
    case (String.tokens (fn x => x = c) str) of
	[str1, str2] => (str1, str2)
      | [] => raise ERR "splitStringByChar" "empty list"
      | _ => raise ERR "splitStringByChar" "output is not as expected";

fun mk_mem_constraints (wsz, defval, memmap) =
    let
	fun defmem defval = raise ERR "mk_mem_constraints::defmem" "not implemented";
	fun mk_mem_const (a,v) =
	    let
		val default_mem = mk_BExp_MemConst (“Bit64”, “Bit8”,  mk_var ("MEM",Type`:num |-> num`));
		(* val mvar = ``BVar "MEM" (BType_Mem Bit64 Bit8)``; *)
		val addr = ``BExp_Const (Imm64 ^(wordsSyntax.mk_wordi (a, 64)))``;
		val mem_ldr_tm = bloadi_le default_mem addr wsz;
		val val_tm = bconstii wsz (Arbnum.toInt v);
	    in
		beq (mem_ldr_tm, val_tm)
	    end
    in
	((defmem defval) @ List.map mk_mem_const (Redblackmap.listItems memmap))
    end

fun mk_regs_constraints regmap =
    let fun mk_reg_const (n,v) =
	  let
	    val reg_tm = bden (bvarimm64 n);
	    val val_tm = ``BExp_Const (Imm64 ^(wordsSyntax.mk_wordi (v, 64)))``;
	  in
	    beq (reg_tm, val_tm)
	  end
    in
      List.map mk_reg_const (Redblackmap.listItems regmap)
    end

fun mk_state_constraint (MACHSTATE (regmap, (wsz, defval, memmap))) =
    let
	val mem_constraints = mk_mem_constraints (wsz, defval, memmap);
	val regs_constraints = mk_regs_constraints regmap;
    in
	bandl (mem_constraints@regs_constraints)
    end

fun debug_exp_states [] = ()
  | debug_exp_states (x::xs) =
    let fun print_state (s::ss) =
	    ((print ((fst s) ^ "\n"); machstate_print (Json_to_machstate (snd s)));
	     if List.null ss then () else print_state ss)
    in
      ((fn (eid, states) => (print ((Int.toString eid) ^ "\n");
			     print_state states)) x;
       if List.null xs then () else debug_exp_states xs)
    end

fun print_synth_results_from_output xs =
    List.app (print_synth_result o get_synth_result) xs;

fun synth_data_to_metadata synth_output_list =
    let fun synth_bir_metadata (bir_synth { expr = e, idx = i, addr = a, pos = p }) =
	    "expr:\n"     ^ (bir_expLib.bir_exp_to_string e) ^ "\n" ^
	    "bir_expr:\n" ^ (term_to_string e)               ^ "\n" ^
	    "index: "     ^ (Arbnum.toString i)              ^ "\n" ^
	    "address: "   ^ (term_to_string a)               ^ "\n" ^
	    "position: "  ^ (Int.toString p);

	fun synth_except_metadata e = synth_except_to_string e;

	fun synth_res_metadata sr =
	    case sr of
		SynthBIR bs => synth_bir_metadata bs
	      | SynthException e => synth_except_metadata e;

	fun synth_res_rkt_output (inst_typ_o,out_expr_o) i =
	    case (inst_typ_o,out_expr_o) of
		(NONE, SOME srkto) => (("synth_rkt_exc_output" ^ (Int.toString i)), srkto)
	      | (SOME inst_typ, SOME srkto) => (("synth_rkt_output" ^ (Int.toString i)), (inst_typ ^ "|" ^ srkto))
	      | _ => (("synth_rkt_exc_output" ^ (Int.toString i)), "");

	fun synth_output_metadata (SynthOutput (sr,it_o,(soe_o,so),sf,st,sd_o)) i =
	    [(("synth_result" ^ (Int.toString i)), synth_res_metadata sr),
	     (synth_res_rkt_output (it_o,soe_o) i),
	     (("synth_output" ^ (Int.toString i)), so),
	     (("synth_file_rkt" ^ (Int.toString i)), sf),
	     (("synth_time" ^ (Int.toString i)), st)]
	    @ (case (sd_o) of
		   NONE => []
		 | SOME sd => [(("synth_debug_info" ^ (Int.toString i)), sd)]);
    in List.foldl (fn (sr, l) =>
		      let val _ = current_idx_metadata := (!current_idx_metadata) + 1;
		      in l@(synth_output_metadata sr (!current_idx_metadata))
		      end) [] synth_output_list
    end

fun synth_data_to_json listname exp_entries synth_output_list (metrics,stats) =
    let
	val listname_json = ("listname", Json.STRING listname);

	fun save_examples_json exps =
	    case exps of
		NONE => Json.NULL
	      | SOME xs => Json.ARRAY (map (fn ((eid,_),_) => Json.NUMBER (Arbnum.fromInt eid)) xs);

	val train_exps_json      = ("train_examples"         , Json.STRING (Json.serialise (Json.ARRAY (map (fn (eid,_) => Json.NUMBER (Arbnum.fromInt eid)) exp_entries))));
	val first_pexps_json     = ("first_positive_examples", Json.STRING (Json.serialise (save_examples_json (!current_positive_exps))));
	val test_exps_json       = ("test_examples"          , Json.STRING (Json.serialise (save_examples_json (!current_test_exps))));
	val all_train_exps_json  = ("all_train_examples"     , Json.STRING (Json.serialise (save_examples_json (!current_train_exps))));


	val metrics_json = ("metrics", Json.OBJECT (List.map (fn (k,v) => (k, Json.STRING v)) metrics));
	val stats_json   = ("stats"  , Json.OBJECT (List.map (fn (k,v) => (k, Json.STRING v)) stats));

	fun synth_addr_conv imm =
	    let open wordsSyntax;
		val (sz,wv) = bir_immSyntax.gen_dest_Imm imm;
	    in
		if is_word_literal wv then
		    (Arbnum.fromInt sz, dest_word_literal wv)
		else raise ERR "synth_data_to_json::synth_addr_conv" "can only handle word literals"
	    end;

	fun synth_addr_json (v,sz) =
	    Json.OBJECT [("value", Json.NUMBER v),
			 ("size" , Json.NUMBER sz)];

	fun synth_bir_json (bir_synth { expr = e, idx = i, addr = a, pos = p }) =
	    Json.OBJECT [("expr"    , Json.STRING (bir_expLib.bir_exp_to_string e)),
			 ("bir_expr", Json.STRING (term_to_string e)),
			 ("index"   , Json.NUMBER i),
			 ("address" , synth_addr_json (synth_addr_conv a)),
			 ("position", Json.NUMBER (Arbnum.fromInt p))];

	fun synth_except_json e =
	    Json.OBJECT [("exception", Json.STRING (synth_except_to_string e))];

	fun synth_res_json sr =
	    case sr of
		SynthBIR bs => synth_bir_json bs
	      | SynthException e => synth_except_json e;

	fun str_opt_json str_o =
	    case str_o of
		NONE => Json.NULL
	      | SOME str => Json.STRING str;

	fun synth_output_json (SynthOutput (sr,it_o,(soe_o,_),_,st,_)) =
	    Json.OBJECT [("synth_result", synth_res_json sr),
			 ("instr_type"  , str_opt_json it_o),
			 ("out_expr"    , str_opt_json soe_o),
			 ("synth_time"  , Json.STRING st)];

	val synth_output_json = ("synth_output", Json.ARRAY (map synth_output_json synth_output_list));

	val synth_json =  Json.OBJECT [synth_output_json,
				       metrics_json,
				       stats_json,
				       listname_json,
				       train_exps_json,
				       first_pexps_json,
				       test_exps_json,
				       all_train_exps_json];
    in
	synth_json
    end;

fun synth_data_json_update synth_json (k,v) =
    case synth_json of
	Json.OBJECT json => Json.OBJECT ((k,v)::json)
      | _ => raise ERR "synth_data_json_update" "json not as expected";

fun repair_obsm_bprog (bir_synth {expr = exp, addr = addr, pos = pos, ... }) oid bprog_t =
    let
      open bir_programSyntax;
      open listSyntax;

      fun add_obs_to_block obs bb =
	  let
	    val (bbl, bbs, bbes) = dest_bir_block bb;
	    val (stmt_list, obs_ty) = (dest_list) bbs;
	    val new_stmts =
		case pos of
		    0 => obs::stmt_list
		  | 1 => stmt_list@[obs]
		  | _ => raise ERR "repair_obsm_bprog" ("unexpected pos: " ^ Int.toString pos);
	  in
	    mk_bir_block (bbl, mk_list (new_stmts, obs_ty), bbes)
	  end

      val obs = “BStmt_Observe ^(numSyntax.mk_numeral oid) (BExp_Const (Imm1 1w)) [^exp] HD”;
      val baddr = (mk_BL_Address addr);
      val (blocks, obs_ty) = (dest_list o dest_BirProgram) bprog_t;

      val repaired_blocks = List.map (fn bb => let val (bbl,_,_) = dest_bir_block bb;
					       in
						 if (identical baddr bbl) then
						     add_obs_to_block obs bb
						 else bb
					       end) blocks;
    in
      mk_BirProgram (mk_list (repaired_blocks, obs_ty))
    end;

fun repairing bprog oid synthres =
    case synthres of
	[] => bprog
      | (synthres::rest) =>
	let
	  val repaired_prog = repair_obsm_bprog synthres oid bprog;
	in repairing repaired_prog oid rest
	end;

fun add_runids_to_exps run_name entries_and_exps =
    List.map (fn ((eid,ehid),exp) =>
    let
      val runids = get_exp_metadata_value_by_kind ehid "run_ids" run_name;
      val exprunids = ExpRunIDs (parseIntPairStr (valOf runids));
    in
      (exprunids, (eid,exp))
    end) entries_and_exps;

fun partition_by_run_ids run_name entries_and_exps partitions =
    let
      val exps_w_runids = add_runids_to_exps run_name entries_and_exps;

      fun partitioning [] p = p
	| partitioning (x::xs) p =
	  let
	    fun find_partition v [] = [(add_exp_to_partition v (PartExp []))]
	      | find_partition v (p::ps) =
		let fun findval v (PartExp p) =
			case List.find (fn l => compare_exp v l) p of
			    SOME _ => true
			  | NONE => false
		in
		  case findval v p of
		      false => p :: find_partition v ps
		    | true => (add_exp_to_partition v p) :: ps
		end
	  in
	    partitioning xs (find_partition x p)
	  end
    in
      partitioning exps_w_runids partitions
    end;

fun separate_exps_by_result [] (nodist, dist) = (nodist, dist)
  | separate_exps_by_result ((res,(eid,_))::xs) (nodist, dist) =
    case res of
	"true" => separate_exps_by_result xs ((nodist@[Arbnum.fromInt eid]), dist)
      | "false" => separate_exps_by_result xs (nodist, (dist@[Arbnum.fromInt eid]))
      | _ => raise ERR "separate_exps_by_result" "unexpected experiment result";

fun set_distinguishable_result_exp run_name eid =
    let val res = get_exp_metadata_value_by_kind eid "distinguishable" run_name
    in
      case res of
        SOME "true" => "false"
      | SOME "false" => "true"
      | SOME _ => raise ERR "set_distinguishable_result_exp" "unexpected experiment result"
      | NONE => raise ERR "set_distinguishable_result_exp" "exp result not found"
    end;

fun get_result_exp run_name eid =
    let val res = get_exp_metadata_value_by_kind eid "result" run_name
    in
      case res of
        SOME s => s
      | NONE => raise ERR "get_result_exp" "exp result not found"
    end;

fun add_exp_result result_fun ((entry,ehid),states) =
    let val results = result_fun ehid;
    in
      ((entry, ehid), ExpStates (results, states))
    end;
fun add_exp_results run_name entries_and_exps =
    let
      val _ =
        if isSome (!ground_truth_eval) then ()
        else
          let
	    val ehlist = List.map fst entries_and_exps;
	    val _ =  print "Checking the results of experiments...\n";
	  in
	    check_exp_list_is_running ehlist
	  end;

      val result_fun =
        if isSome (!ground_truth_eval)
        then set_distinguishable_result_exp run_name
        else
        (* TODO: metadata name is different - do not use run_name for now *)
        get_result_exp NONE;

    in
      List.map (add_exp_result result_fun) entries_and_exps
    end;

fun save_synth_prog_metadata prog_id metadata =
    let
      val (_,run_name) = get_holba_run_id_and_name ();

      val metaname = "synth." ^ run_name ^ "." ^ get_dotfree_time ();
      val _ = List.app (fn (kind,value) =>
		init_meta (mk_prog_meta_handle (prog_id, SOME kind, metaname)) (SOME value)) metadata;
    in
      ()
    end

fun save_synth_run_metadata metadata =
    let
      val (run_id, run_name) = get_holba_run_id_and_name ();

      val metaname = "synth." ^ run_name ^ "." ^ get_dotfree_time ();
      val _ = List.app (fn (kind,value) =>
		init_meta (mk_run_meta_handle (run_id, SOME kind, metaname)) (SOME value)) metadata;
    in
      ()
    end

fun get_new_experiments exp_list_id =
    let
      val exp_entries = get_exp_list_entries exp_list_id;

	  (*
      val exp_inputs_list =
	  (* this function uses “get_exps” seems slower than “get_exp_list_entries_full”
	     retrieve_exp_inputs_by_expids (List.map (fn (_,(_,eh)) => eh) current_exp_entries); *)
	  retrieve_exp_inputs_by_explistid exp_list_id;
      (* val _ = debug_exp_states exp_inputs_list; *)

      val entires_and_exps =
        ListPair.mapEq (fn ((entry,ehid),(eid,exp_inputs)) =>
        if entry = eid then ((entry,ehid),exp_inputs)
        else raise ERR "get_new_experiments" "check failed") (exp_entries, exp_inputs_list);

      fun find_last_exp_id _ [] _ =
	  raise ERR "get_new_experiments::find_last_exp_id" "last experiment not set"
	| find_last_exp_id (leid,lehid) (((eid,ehid),exp_inputs)::exps) idx =
	  if leid = eid andalso exp_handle_compare (lehid, ehid) = EQUAL then idx
	  else
	      find_last_exp_id (leid,lehid) exps (idx+1);

      val current_entries_and_exps =
	  case (!current_last_exp_id) of
	      NONE => entires_and_exps
	    | SOME last_eid => let val idx = find_last_exp_id last_eid entires_and_exps 1
			       in List.drop (entires_and_exps, idx) end
	   *)

(* Note: "get_exp_list_entries_full" fetches all experiments, even those not needed, using a single query;
         "get_exps" issues one query per experiment. *)

      fun find_last_exp_id _ [] _ =
	  raise ERR "get_new_experiments::find_last_exp_id" "last experiment not set"
	| find_last_exp_id (leid,lehid) ((eid,ehid)::exps) idx =
	  if leid = eid andalso exp_handle_compare (lehid, ehid) = EQUAL then idx
	  else
	      find_last_exp_id (leid,lehid) exps (idx+1);

      val current_exp_entries =
	  case (!current_last_exp_id) of
	      NONE => exp_entries
	    | SOME last_eid => let val idx = find_last_exp_id last_eid exp_entries 1
			       in List.drop (exp_entries, idx) end

      val current_entries_and_exps =
	  List.map (fn (eid,ehid) =>
	      ((eid,ehid),
	       case get_exps [ehid] of
		   [logexp] => extract_inputs_from_logexp logexp
		 | _ => raise ERR "get_new_experiments" "expected exactly one match")) current_exp_entries;

      val _ = current_last_exp_id := SOME (List.last exp_entries);

    in
      current_entries_and_exps
    end

fun split_train_and_test_set num_tests (cexs,pexs) =
    if isSome (!current_test_exps) then (cexs,pexs)
    else
      let
	val tests_str = Int.toString num_tests;

	val _ = if num_tests <= List.length cexs then ()
		else raise ERR "split_train_and_test_set" ("insufficient number of counterexamples! " ^ tests_str ^ " test experiments set")

	val _ = if isSome (!synth_w_pos_examples) then ()
		else raise ERR "split_train_and_test_set" ("evaluation of " ^ tests_str ^ " experiments cannot happen with positive examples disabled! enable positive examples and set them to 0 with '-synth_w_pex 0'");

	val _ = if num_tests <= List.length pexs then ()
		else raise ERR "split_train_and_test_set" ("insufficient number of positive examples! " ^ tests_str ^ " test experiments set");

	val test_cexs = List.take (cexs, num_tests);
	val test_pexs = List.take (pexs, num_tests);

	val _ = current_test_exps := SOME (test_cexs @ test_pexs);
      in
	((List.drop (cexs, num_tests)),(List.drop (pexs, num_tests)))
      end;

fun select_examples (exs, n) =
  let
    fun take ([], _) = []
      | take (_, 0) = []
      | take (x::xs, n) = x :: take (xs, n-1);
  in
    take (exs, n)
  end;

fun set_examples_for_synth prog_id exp_list_id run_name is_ground_truth =
    let
      val current_entries_and_exps = get_new_experiments exp_list_id;
      val entries_and_exps_w_res = add_exp_results run_name current_entries_and_exps;

      (*
	 val _ = if List.all (fn ExpStates (epid,_,_,_,_,_) =>
		     prog_handle_compare (prog_id, epid) = EQUAL) current_exps then ()
		 else
		     raise ERR "set_examples_for_synth" "failed the check on the program id";
       *)

      val (exps_filtered, exps_unknown) =
	  List.partition (fn es => case es of (_,ExpStates (r,_)) => r = "true" orelse r = "false"
		      | _ => raise ERR "set_examples_for_synth" "wrong type") entries_and_exps_w_res;

      val _ = if is_ground_truth then
		  if List.null exps_unknown then ()
		  else raise ERR "set_examples_for_synth" "experiment result unknown"
	      else ();

      val (cexs,pexs) =
	  List.partition (fn es => case es of (_,ExpStates (r,_)) => r = "false"
			 | _ => raise ERR "set_examples_for_synth" "wrong type") exps_filtered;

      val _ = if List.null cexs then
		  raise NoCounterexamplesFound
	      else
		  ();

      val n_cexs =
	  case (!synth_counterexamples) of
	      NONE   => raise ERR "set_examples_for_synth" "counterexamples must be >= 1"
	    | SOME n => n;

      val n_pexs =
	  case (!synth_w_pos_examples) of
	      NONE   => 0
	    | SOME n => n;

      val (train_cexs,train_pexs) =
	  case (!do_synth_eval) of
	      NONE =>
	        (select_examples (cexs, n_cexs),
	         select_examples (pexs, n_pexs))
	    | SOME n =>
	      split_train_and_test_set n
		(select_examples (cexs, n_cexs + n),
		 select_examples (pexs, n_pexs + n));

    in
      (train_cexs,train_pexs)
    end;

fun combine_positive_exps pexs1 pexs2 =
    case (!synth_w_pos_examples) of
	NONE => raise ERR "combine_positive_exps" "positive examples disabled"
      | SOME n_pexs =>
	let val remaining = n_pexs - (length pexs1);
        in
          if remaining > 0 then
            pexs1 @ select_examples(pexs2, remaining)
          else if remaining = 0 then
            pexs1
          else
            raise ERR "combine_positive_exps" "too many positive examples"
        end;

fun process_examples_for_synth (cexs,pexs) run_name use_all_positive_together is_ground_truth =
    let
      val part_cexs = partition_by_run_ids run_name cexs [];

      val partitioned_exps =
	  if use_all_positive_together then
	  let
	    val pexs_w_runids = add_runids_to_exps run_name pexs;
	    val part_cexs_and_pexs = List.map (add_exps_to_partition pexs_w_runids) part_cexs;
	  in
	    part_cexs_and_pexs
	  end
	  else
	    partition_by_run_ids run_name pexs part_cexs;

      val unpack_exps = List.map unpack_expstates partitioned_exps;
      fun discard_exps_by_res expslist =
	  let val discard_no_positive_exps = is_ground_truth;
	      fun discard_only_positive_exps exps =
		  List.all (fn (_,res,_) => res <> "false") exps
	      fun discard_only_negative_exps exps =
		  List.all (fn (_,res,_) => res <> "true") exps
	      fun discard exps =
		  (discard_only_positive_exps exps) orelse
		  if (isSome (!synth_w_pos_examples) andalso (valOf (!synth_w_pos_examples)) <> 0)
		  then discard_no_positive_exps andalso (discard_only_negative_exps exps) else false
	  in List.filter (not o discard) expslist
	  end;
      val exps_unwrapped = discard_exps_by_res unpack_exps;

      val debug_exps = true;
      val _ = if debug_exps then
		  (print ((List.foldl (fn (((eid,_),_),s) => s ^ (Int.toString eid) ^ ", " )
			"Current counterexamples:\n" cexs) ^ "\n");
		   print ((List.foldl (fn (((eid,_),_),s) => s ^ (Int.toString eid) ^ ", " )
			"Current positive examples:\n" pexs) ^ "\n");
		   if isSome (!current_positive_exps) then
		   print ((List.foldl (fn (((eid,_),_),s) => s ^ (Int.toString eid) ^ ", ")
			"Current cached positive examples:\n" (valOf (!current_positive_exps))) ^ "\n") else ();
		   print ("Last exp ID: " ^ (Int.toString o fst o valOf) (!current_last_exp_id) ^ "\n");
		   print_partexps partitioned_exps;
		   print ("Valid partitions: " ^ (Int.toString o length) exps_unwrapped ^ "\n"))
	      else ();
    in
      exps_unwrapped
    end;

fun bir_free_vars exp =
    let
      val fvs =
	if is_comb exp then
	    let val (con,args) = strip_comb exp
	    in
              if identical con ``BExp_Den``
	      then
		if (List.length args) = 1 then
		  args
		else
		  raise ERR "bir_free_vars" "not expected"
	      else
		List.concat (map bir_free_vars args)
	    end
	else []
    in nub_with (fn (x,y) => identical x y) fvs
    end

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
            (var)::(bir_free_vars exp)
          end
        else
          bir_free_vars stmt_b;
    in nub_with (fn (x,y) => identical x y) fvs
    end

fun extract_no_mem_bvars bprog_t =
    let
      open bir_programSyntax;
      open listSyntax;
      open bir_valuesSyntax;

      fun extract_bvars [] bvars = bvars
	| extract_bvars (bvar::rest) bvars =
	  let val (vname, vtype) = (dest_BVar_string) bvar;
	  in
	    if is_BType_Mem vtype then extract_bvars rest bvars
	    else
	      extract_bvars rest ((vname,
		if is_BType_Imm64 vtype then "imm64" else
		if is_BType_Imm32 vtype then "imm32" else
		if is_BType_Imm16 vtype then "imm16" else
		if is_BType_Imm8 vtype then "imm8" else
		if is_BType_Imm1 vtype then "imm1" else
		raise ERR "extract_regs" ("unknown variable type: " ^ (term_to_string vtype)))::bvars)
	  end;

      val (blocks,_) = (dest_list o dest_BirProgram) bprog_t;
      val free_bvars =
	  nub_with (uncurry identical)
		   (List.concat (List.map (fn bb =>
			let val (_,bbs,_) = dest_bir_block bb;
			    val stmts = (fst o dest_list) bbs;
			in
			  List.concat (map bir_free_vars_stmt_b stmts)
			end) blocks));
    in extract_bvars free_bvars []
    end

fun primed_term t =
    let open stringSyntax numSyntax;
      fun primed_subst tm =
	List.map (fn bvar =>
		  let val v = if is_BVar bvar then ((fst o dest_BVar) bvar)
				else raise ERR "primed_term::primed_subst" "not a BVar"
		      val vp = lift_string string_ty (fromHOLstring v ^ "'")
		  in ``^v`` |-> ``^vp`` end)
		 (bir_free_vars_stmt_b tm)
    in
      List.foldl (fn (record, tm) => subst[#redex record |-> #residue record] tm) t (primed_subst t)
    end

fun save_raw_expstates_json exps =
    let fun mk_json [] jsonlist = rev jsonlist
	  | mk_json (x::xs)  jsonlist =
	    let fun mk_exp (exp_id, states) =
		  let val (s1,s2) =
			case states of
			    [s1,s2] => (s1,s2)
			  | [s1,s2,st] => if (fst st) = "input_train" then (s1,s2)
					  else
					    raise ERR "save_raw_expstates_json::mk_exp" "training state was expected"
			  | _ => raise ERR "save_raw_expstates_json::mk_exp" "pair of states not as expected";
		      val expjson = (Json.OBJECT
					 [("id", Json.NUMBER (Arbnum.fromInt exp_id)),
					  s1,
					  s2])
		  in expjson
		  end
	    in
	      mk_json xs ((mk_exp x)::jsonlist)
	    end
    in
      mk_json exps []
    end

fun save_expstates_json exps =
    let fun mk_json [] jsonlist = rev jsonlist
	  | mk_json (x::xs)  jsonlist =
	    let fun mk_exp (exp_id, states) =
		  let val (s1,s2) =
			case states of
			    [s1,s2] => (s1,s2)
			  | [s1,s2,st] => if (fst st) = "input_train" then (s1,s2)
					  else
					    raise ERR "save_expstates_json::mk_exp" "training state was expected"
			  | _ => raise ERR "save_expstates_json::mk_exp" "pair of states not as expected";
		      val expjson = (Json.OBJECT
					 [("id", Json.NUMBER (Arbnum.fromInt exp_id)),
					  s1,
					  s2])
		  in expjson
		  end
	    in
		case x of
		    ((eid,_), ExpStates (_,exp)) => mk_json xs ((mk_exp (eid,exp))::jsonlist)
		  | _ => raise ERR "save_expstates_json" "experiment states not as expected"
	    end
    in
      mk_json exps []
    end

fun classpartition (l1, l2) =
	  let fun partition [] l2 noteq eq = (noteq@l2, eq)
		| partition (x::xs) l2 noteq eq =
		  if List.exists (fn y => x = y) l2
		  then partition xs (List.filter (fn z => z <> x) l2) noteq (eq@[x])
		  else partition xs l2 (noteq@[x]) eq
	  in partition l1 l2 [] []
	  end

fun synth_eval_run binary entry_and_exits exps_to_eval metadata_kind_suffix =
    let
      val time_eval_init = Time.now();

      val debug_exps = true;
      val _ = if debug_exps then
		  (print ((List.foldl (fn (((eid,_),_),s) => s ^ (Int.toString eid) ^ ", " )
			"Current experiments:\n" exps_to_eval) ^ "\n");
		   print ("Last exp ID: " ^ (Int.toString o fst o valOf) (!current_last_exp_id) ^ "\n"))
	      else ();
      val expsjson = save_expstates_json exps_to_eval;

      val exp_msg = ("Exps: " ^ (List.foldl (fn (((eid,ehid),_),s) =>
			s ^ ("(" ^ (Int.toString eid) ^ "," ^ (exp_handle_toString ehid) ^ ")") ^ ", " )
			"" exps_to_eval) ^ "\n");
      val _ = min_verb 5 (fn () =>
			     print "Evaluation of Ground Truth Model\n");
      val exp_entries_w_res =
	 List.map (fn (eh, exp) =>
		      case exp of
			  ExpStates (res,_) => (res,eh)
			| _ => raise ERR "synth_eval_run" "experiment states not as expected"
		  ) exps_to_eval;

      val (C0_NoDist,C0_Dist) =
	  separate_exps_by_result exp_entries_w_res ([], []);
      val C0_data_msg = ("C0 Distinguishable: (" ^ ((Int.toString o List.length) C0_Dist) ^ ")[" ^
			(List.foldl (fn (n,s) => s ^ (Arbnum.toString n) ^ ", " )
			"" C0_Dist) ^ "]\n" ^
			"C0 No Distinguishable: (" ^ ((Int.toString o List.length) C0_NoDist) ^ ")[" ^
			(List.foldl (fn (n,s) => s ^ (Arbnum.toString n) ^ ", " )
			"" C0_NoDist) ^ "]\n");
      val _ = min_verb 5 (fn () =>
			     (print C0_data_msg));

      val _ = min_verb 5 (fn () =>
			     (print "Evaluation of the Learned Model\n";
			      print_term (valOf (!current_prog_repaired))));
      val (C1_NoDist,C1_Dist) =
	  bir_angrLib.angr_compare_obs (valOf (!current_prog_repaired)) binary entry_and_exits expsjson;
      val C1_data_msg = ("C1 Distinguishable: (" ^ ((Int.toString o List.length) C1_Dist) ^ ")[" ^
			(List.foldl (fn (n,s) => s ^ (Arbnum.toString n) ^ ", " )
			"" C1_Dist) ^ "]\n" ^
			"C1 No Distinguishable: (" ^ ((Int.toString o List.length) C1_NoDist) ^ ")[" ^
			(List.foldl (fn (n,s) => s ^ (Arbnum.toString n) ^ ", " )
			"" C1_NoDist) ^ "]\n");
      val _ = min_verb 5 (fn () =>
			     (print C1_data_msg));

      val (_, Dist) = classpartition (C1_Dist, C0_Dist);
      val (_, NoDist) = classpartition (C1_NoDist, C0_NoDist);
      val (_, C1_Dist_only) = classpartition (C1_Dist, C0_NoDist);
      val (_, C0_Dist_only) = classpartition (C0_Dist, C1_NoDist);
      val TP = List.length Dist;
      val TN = List.length NoDist;
      val FP = List.length C1_Dist_only;
      val FN = List.length C0_Dist_only;
      val TP_str = (Int.toString TP);
      val TN_str = (Int.toString TN);
      val FP_str = (Int.toString FP);
      val FN_str = (Int.toString FN);
      val data_msg = ("Evaluation of Ground Truth Model\n" ^
		      C0_data_msg ^
		      "Evaluation of the Learned Model\n" ^
		      C1_data_msg);
      val evaldata_msg =  ("| TP = " ^ TP_str ^
			  " | TN = " ^ TN_str ^
			  " | FP = " ^ FP_str ^
			  " | FN = " ^ FN_str);
      val _ = min_verb 4 (fn () => (print (evaldata_msg ^ "\n")));

      val precision = Real.toString (Real./ (Real.fromInt TP, Real.fromInt (TP + FP)));
      val soundness = Real.toString (Real./ (Real.fromInt TN, Real.fromInt (TN + FN)));
      val _ = min_verb 3 (fn () =>
			     (print ("Precision: " ^ precision ^ "\n" ^
				     "Soundness: " ^ soundness ^ "\n")));

      val time_eval = Time.toString (Time.- (Time.now(), time_eval_init));

      val metrics = [("precision" ^ metadata_kind_suffix, precision),
		     ("soundness" ^ metadata_kind_suffix, soundness)];
      val stats = [("TP", TP_str),
		   ("TN", TN_str),
		   ("FP", FP_str),
		   ("FN", FN_str)];
      val extra_metadata =
	  [("synth_eval_data" ^ metadata_kind_suffix, (exp_msg ^ data_msg ^ evaldata_msg)),
	   ("synth_eval_time", time_eval)];

    in
      (metrics, stats, extra_metadata)
    end;

fun synth_eval_test_set binary entry_and_exits =
    case (!current_test_exps) of
	SOME exps => synth_eval_run binary entry_and_exits exps ""
      | NONE => raise ERR "synth_eval_test_set" "no experiment cached for evaluation";

fun synth_eval_train_set binary entry_and_exits =
    case (!current_train_exps) of
	SOME exps => synth_eval_run binary entry_and_exits exps "_train"
      | NONE => raise ERR "synth_eval_train_set" "no experiment cached for evaluation";


fun bir_synth_run bprog bprog_w_obs binary (entry, exits) is_ground_truth run_name exps disasm_instrs use_com =
    let
      (* synthesize counterexamples with all positive examples but
	 only as long as they share the trace/path, therefore trim it *)
      val use_all_positive_together = enable_all_positive_together ();

      val exps_unwrapped =
	  process_examples_for_synth exps run_name use_all_positive_together is_ground_truth;

      val bvars = if false then (* enable dynamic registers *)
		      SOME (extract_no_mem_bvars bprog_w_obs) else NONE;

      val _ = print "Synthesis...\n";
 (* val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n"); *)

      val synth_output_list =
	List.map (fn el =>
	  bir_rosetteLib.do_rosette_synth
	    bprog
	    bprog_w_obs
	    binary
	    (entry, exits)
	    (!synth_depth)
	    el
	    bvars
	    disasm_instrs
	    use_com)
	  exps_unwrapped;

      val _ = min_verb 2 (fn () => print_synth_results_from_output synth_output_list);
 (* val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n"); *)

    in
      synth_output_list
    end;

fun bir_synth_repair prog_id bprog synth_output_list =
    let
      val synth_results = List.map get_synth_result synth_output_list;
      val bir_synth_results = filter_bir_synth synth_results;
      val bir_synth_list = rm_bir_synth_duplicates (List.map get_bir_synth bir_synth_results);

      val _ = if List.null bir_synth_list then
		(save_synth_prog_metadata prog_id (synth_data_to_metadata synth_output_list);
		 raise ERR "bir_synth_run" "synthesis failure: unable to get any results")
	      else ();

      (* val bir_synth_test = bir_synth {expr = “(BExp_Den (BVar "R1" (BType_Imm Bit64)))” *)
      (* 					     , idx =  Arbnum.fromInt 0 *)
      (* 					     , addr =  “Imm64 0x400010w”}; *)
      (* val repaired_prog = repair_obsm_bprog bir_synth_test bprog; *)

      val repaired_prog = repairing bprog Arbnum.zero bir_synth_list;
      val _ = current_prog_repaired := SOME repaired_prog;
      val _ = min_verb 4 (fn () =>
			     (print "Prog repaired\n";
			      print_term repaired_prog));

      (* val _ = OS.Process.exit OS.Process.success; *)
    in
      repaired_prog
    end;


fun add_obs_synth bprog =
    let
      open bir_obs_modelLib;
      val obs_model = get_obs_model "synth";
      val add_obs = #add_obs obs_model;
      val proginst_fun = proginst_fun_gen (#obs_hol_type obs_model);
      val entry = Arbnum.zero; (* Note: this can also be passed as a parameter, but we don't actually need *)
      val mem_bounds =
	let
	  open wordsSyntax;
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
	    raise ERR "add_obs_synth" "the experiment memory is not properly set"
	end;
      val obs_model_id_ref = !ground_truth_eval;
      val bprog_w_obs = add_obs mem_bounds (proginst_fun bprog) entry obs_model_id_ref;
    in
      bprog_w_obs
    end;

fun get_counterexamples_exp_inputs run_name exp_list_id =
    let
      val exp_listname = get_exp_listname exp_list_id;
      val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");
      val _ = raise ERR "get_counterexamples_exp_inputs" "not tested";

      val exp_entries  = get_exp_list_entries exp_list_id;
      val result_fun = if isSome (!ground_truth_eval)
                       then set_distinguishable_result_exp run_name
                       else get_result_exp NONE;

      val exps_w_res =
	  List.map (fn (eid,ehid) => (result_fun ehid, (eid, ehid))) exp_entries;

      fun filter_counterexamples [] acc = acc
	| filter_counterexamples ((r,exp)::rest) acc =
	  if r="false" then filter_counterexamples rest (exp::acc) else filter_counterexamples rest acc;

      val cexps_exp_ids = filter_counterexamples exps_w_res [];

      val all_exps = get_exp_prog_ids_w_inputs exp_list_id;
      val cexps_exps =
	List.filter (fn (id,_) => List.exists (fn (cid,_) => id = cid) cexps_exp_ids) all_exps;
    in
      cexps_exps
    end;

fun get_counterexamples_exp_inputs_fast run_name exp_list_id =
    let
      val exp_listname = get_exp_listname exp_list_id;
      val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");

      val cexps_exp_ids =
	let
	  fun get_all_exp_metadata_value_by_kind query_res =
	    case query_res of
		(["exp_exps_id"], jsons) =>
		List.map (fn x =>
		case x of
		    [Json.NUMBER i] => Arbnum.toInt i
		  | _ => raise ERR "get_all_exp_metadata_value_by_kind" "result not as expected") jsons
	      | _ => raise ERR "get_all_exp_metadata_value_by_kind" "result not as expected";

	  val (kind,value) = if isSome (!ground_truth_eval) then
			       ("distinguishable", "true")
			     else
			       ("result","false");
	  (* TODO: add option for run_name in the query (metadata name of "result" is different) *)
	  val res = query_sql ("SELECT exp_exps_id FROM exp_exps_meta WHERE kind = \"" ^
			       kind ^ "\" AND value = \"" ^ value ^ "\"");
	in
	  get_all_exp_metadata_value_by_kind res
	end;

      val all_exps = get_exp_prog_ids_w_inputs exp_list_id;
      val cexps_exps =
	List.filter (fn (id,_) => List.exists (fn cid => id = cid) cexps_exp_ids) all_exps;
    in
      cexps_exps
    end;

fun get_counterexamples_full_experiments run_name exp_list_id bprogs_w_obs_n_enexs =
    (* return : [(bprog, [(entry_and_exits, [inputs, ...]), ...]), ...] *)
    let
      val cexps_exps = get_counterexamples_exp_inputs_fast run_name exp_list_id;
      val _ = print (Int.toString (length cexps_exps) ^ " counterexamples found\n");
      val cexps_exps_grouped = exps_group_by_prog_id cexps_exps;

      (* TESTING...
      (* val _ = List.map (prog_handle_toString o fst) cexps_exps_grouped; *)
      (* val _ = List.map (fn (_,x) => if length x = 1 then (fst (hd x)) else raise ERR "" "error") cexps_exps_grouped; *)
      (* val _ = List.map (fn (_,[(_,x)]) => List.map (fn (_,y) => if length y = 2 then y else raise ERR "" "error") x) cexps_exps_grouped; *)
      val cexps_exps_ungrouped =
	List.concat (List.map (fn (pid,eeis) =>
	  (List.rev o List.concat) (List.map (fn ((en,exs),inputs) =>
	     List.map (fn (eid,[(str1,s1),(str2,s2)]) =>
	       (eid, (pid, [(str1,s1),(str2,s2)], en, exs))) inputs) eeis)) cexps_exps_grouped);

      val _ = if length cexps_exps_ungrouped = length cexps_exps then
		  (if (List.all (fn ((eid1,(pid1,[(str11,s11),(str21,s21)],en1,exs1)),
				  (eid2,(pid2,[(str12,s12),(str22,s22)],en2,exs2))) =>
				 eid1 = eid2 andalso
				 prog_handle_compare (pid1,pid2) = EQUAL andalso
				 str11 = str12 andalso
				 str21 = str22 andalso
				 s11 = s12 andalso
				 s21 = s22 andalso
				 en1 = en2 andalso
				 exs1 = exs2) (zip cexps_exps_ungrouped cexps_exps))
		   then print "OK\n"
		   else raise ERR "get_counterexamples_full_experiments" "check failed")
	      else raise ERR "get_counterexamples_full_experiments" "check failed";
       *)

      val cexps_progs_and_exps =
	List.foldr (fn ((pid1,exps), acc) =>
	  let
	    val prog = List.find (fn (pid2,_,_,_,_) =>
		         prog_handle_compare (pid1,pid2) = EQUAL) bprogs_w_obs_n_enexs;
	  in
	    (case prog of
	       SOME (_, bprog_w_obs, binfilename, (en2,exs2), instr_types) =>
	       (case exps of
		  [((en1,exs1),inptus)] =>
		  let
		    fun unpack_json_exits exs =
		      case exs of
			Json.ARRAY es => (List.map (fn e =>
			  (case e of
			     Json.NUMBER exit => exit
			   | _ => raise ERR "get_counterexamples_full_experiments::unpack_json_exits" "json number expected")) es)
		      | _ => raise ERR "get_counterexamples_full_experiments::unpack_json_exits" "json array expected";

		    val _ = if en1 = en2 andalso (unpack_json_exits exs1) = exs2 then ()
			    else raise ERR "get_counterexamples_full_experiments" "entry and exits do not match";
		  in (((bprog_w_obs, binfilename, instr_types), exps) :: acc) end
		| _ => raise ERR "get_counterexamples_full_experiments" "more entry and exits")
	     | NONE =>
	       ((raise ERR "get_counterexamples_full_experiments" "program not found")
		handle _ => (run_log ("warning: counterexamples for " ^ (prog_handle_toString pid1) ^ " have been filtered out\n"); acc)))
	  end) [] cexps_exps_grouped;

    in
      cexps_progs_and_exps
    end;

end
    
end
