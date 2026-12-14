open HolKernel;
open bir_scamv_synthLib;
open embexp_logsLib;
open persistenceLib;

val do_test = false;

fun measure_time s f x =
  let
    val timer = bir_miscLib.timer_start 0;
    val y = f x;
    val _ = bir_miscLib.timer_stop (fn time_s => print (s ^ " took " ^ time_s ^ "\n")) timer;
  in
    y
  end;

fun test () =
  let
    val _ = print "warm up the database\n";
    val _ = measure_time "warmup" query_all_exp_lists ();
    val _ = print "finished warming up the database\n";

    val run_name = NONE (* (SOME o snd) (get_holba_run_id_and_name ()); *)
    val exp_list_id = get_last_exp_list_id ();
    val exp_listname = measure_time "get_exp_listname" get_exp_listname exp_list_id;
    val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");

    val exp_entries  = measure_time "get_exp_list_entries" get_exp_list_entries exp_list_id;

    val _ = measure_time "get_1_metadata" (get_exp_metadata_value_by_kind (snd (List.nth(exp_entries,133))) "distinguishable") run_name;

    val _ = measure_time "get_10_metadata" (List.map (fn (_,e) => get_exp_metadata_value_by_kind e "distinguishable" run_name)) (List.take (exp_entries, 10));

    val _ = measure_time "get_all_exp_metadata" (List.map (fn (_,e) => get_exp_metadata_value_by_kind e "log" run_name)) exp_entries;


    val prog_list_id = get_last_prog_list_id ();
    val prog_listname = measure_time "get_prog_listname" get_prog_listname prog_list_id;
    val _ = print ("Prog ListName: " ^ prog_listname ^ "\n");

    val prog_entries = measure_time "get_prog_list_entries" get_prog_list_entries prog_list_id;

    (* val _ = measure_time "get_all_prog_metadata" (List.map (fn (_,p) => get_prog_metadata_value_by_kind_prefix p "synth_rkt_output" run_name)) prog_entries; *)

    val _ = measure_time "get_all_prog_metadata" (List.map (fn (_,e) => get_prog_metadata_value_by_kind_prefix e "log" run_name)) prog_entries;

    val _ = measure_time "query_all_prog_metadata" (fn () => query_all_prog_metadata_by_kind "log" run_name) ();

    val _ = Profile.print_profile_results (Profile.results ());

  in () end;

fun test_memory_usage () =
  let
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print "warm up the database\n";
    val _ = measure_time "warmup" query_all_exp_lists ();
    val _ = print "finished warming up the database\n";
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_list_id = get_last_exp_list_id ();
    val exp_listname = measure_time "get_exp_listname" get_exp_listname exp_list_id;
    val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_entries  = measure_time "get_exp_list_entries" get_exp_list_entries exp_list_id;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
  (* val exps = measure_time "get_exp_list_entries_full" get_exp_list_entries_full exp_list_id; *)
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val _ = print ("\nrunning full GC\n");
    (* val _ = measure_time "PolyML.fullGC" PolyML.fullGC (); *)
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val _ = print ("\nrunning full GC\n");
    (* val _ = measure_time "PolyML.fullGC" PolyML.fullGC (); *)
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

	val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
	val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

	    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
	    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

		val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
		val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

		    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
		    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

			val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
			val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

			    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
	val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

	    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
	    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

		val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
		val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

		    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
		    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

			val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
			val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

			    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
	val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

	    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
	    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

		val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
		val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

		    val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
		    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

			val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
			val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");


  in () end;


fun test_memory_usage2 () =
  let
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print "warm up the database\n";
    val _ = measure_time "warmup" query_all_exp_lists ();
    val _ = print "finished warming up the database\n";
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_list_id = get_last_exp_list_id ();
    val exp_listname = measure_time "get_exp_listname" get_exp_listname exp_list_id;
    val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_entries  = measure_time "get_exp_list_entries" get_exp_list_entries exp_list_id;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val e = List.nth(exp_entries,1);

    fun repeat 0 = ()
      | repeat n =
      let
	val exp_metadata = (fn (_,logsmeta) => get_exp_metadata logsmeta) e;
        (* val _ = (get_exp_metadata_value_by_kind (List.nth(exp_entries,1)) "log") listname; *)
	(* val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n"); *)
      in
	repeat (n-1)
      end;

    val _ = print ("\nquerying the db 100000 times\n");
    val _ = repeat 100000;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print ("\nquerying the db 100000 times\n");
    val _ = repeat 100000;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print ("\nrunning full GC\n");
    val _ = PolyML.fullGC ();
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print ("\nquerying the db 100000 times\n");
    val _ = repeat 100000;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print ("\nrunning full GC\n");
    val _ = PolyML.fullGC ();
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print ("\nquerying the db 100000 times\n");
    val _ = repeat 100000;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

  in () end;

fun test_memory_usage3 () =
  let
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print "warm up the database\n";
    val _ = measure_time "warmup" query_all_exp_lists ();
    val _ = print "finished warming up the database\n";
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_list_id = get_last_exp_list_id ();
    val exp_listname = measure_time "get_exp_listname" get_exp_listname exp_list_id;
    val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_entries  = measure_time "get_exp_list_entries" get_exp_list_entries exp_list_id;
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    fun repeat 0 = ()
      | repeat n =
	let
	  val exp_inputs = measure_time "retrieve_exp_inputs_by_expids" retrieve_exp_inputs_by_expids exp_entries;
	  val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
	in
	  repeat (n-1)
	end;

    val _ = repeat 10;

  in () end;

fun test_memory_usage4 () =
  let
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
    val _ = print "warm up the database\n";
    val _ = measure_time "warmup" query_all_exp_lists ();
    val _ = print "finished warming up the database\n";
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_list_id = get_last_exp_list_id ();
    val exp_listname = measure_time "get_exp_listname" get_exp_listname exp_list_id;
    val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    val exp_entries  = measure_time "get_exp_list_entries" get_exp_list_entries exp_list_id;
    val _ = if length exp_entries > 1000 then () else raise Fail "error: test_memory_usage4";

    val exp_entries_ = List.drop (exp_entries, (length exp_entries - 1000));
    val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");

    fun repeat 0 = ()
      | repeat n =
	let
	  val exp_inputs = measure_time "retrieve_exp_inputs_by_expids" retrieve_exp_inputs_by_expids exp_entries_;
	  val _ = print (PolyML.makestring (PolyML.Statistics.getLocalStats ()) ^ "\n");
	in
	  repeat (n-1)
	end;

    val _ = repeat 10;

  in () end;

fun test_compare () =
  let
    val _ = print "warm up the database\n";
    val _ = measure_time "warmup" query_all_exp_lists ();
    val _ = print "finished warming up the database\n";

    val exp_list_id = get_last_exp_list_id ();
    val exp_listname = measure_time "get_exp_listname" get_exp_listname exp_list_id;
    val _ = print ("Exp ListName: " ^ exp_listname ^ "\n");

    val exp_entries = measure_time "get_exp_list_entries" get_exp_list_entries exp_list_id;

    fun check exps1 exps2 =
	if length exps1 = length exps2 then
	    (if (List.all (fn ((eid1,([(str11,s11),(str21,s21)])),
			       (eid2,([(str12,s12),(str22,s22)]))) =>
			      eid1 = eid2 andalso
			      str11 = str12 andalso
			      str21 = str22 andalso
			      s11 = s12 andalso
			      s21 = s22) (zip exps1 exps2))
	     then ()
	     else raise Fail "test_compare: check failed")
	else raise Fail "test_compare: check failed";

    fun test_all () =
      let
	val exp_inputs1 = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
	val _ = print (Int.toString (length exp_inputs1) ^ "\n");

	val exp_inputs2 = measure_time "retrieve_exp_inputs_by_expids" retrieve_exp_inputs_by_expids exp_entries;
	val _ = print (Int.toString (length exp_inputs2) ^ "\n");

	val _ = check exp_inputs1 exp_inputs2;
      in
	()
      end;

    fun test_some n =
      let
	val exp_inputs = measure_time "retrieve_exp_inputs_by_explistid" retrieve_exp_inputs_by_explistid exp_list_id;
	val exp_inputs1 = List.drop (exp_inputs, n);
	val _ = print (Int.toString (length exp_inputs1) ^ "\n");

	val exp_entries_ = List.drop (exp_entries, n);
	val exp_inputs2 = measure_time "retrieve_exp_inputs_by_expids" retrieve_exp_inputs_by_expids exp_entries_;
	val _ = print (Int.toString (length exp_inputs2) ^ "\n");

	val _ = check exp_inputs1 exp_inputs2;
      in
	()
      end;

    val n_exps = Real.trunc (Real./ (Real.fromInt (length exp_entries), 2.0));
    val tot_exps = length exp_entries;
  in
    test_all ();
    test_some n_exps;
    if tot_exps > 10000 then test_some (tot_exps - 10000) else ();
    if tot_exps > 1000 then test_some (tot_exps - 1000) else ();
    if tot_exps > 100 then test_some (tot_exps - 100) else ()
  end;



val _ = if do_test then
	    test ()
	    (* test_memory_usage () *)
	    (* test_memory_usage2 () *)
	    (* test_memory_usage3 () *)
	    (* test_memory_usage4 () *)
	    (* test_compare () *)
	else ();
