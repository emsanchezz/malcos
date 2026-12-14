structure bir_extract_traceLib =
struct

local
  open HolKernel Parse boolLib bossLib;

  (* error handling *)
  val libname = "bir_extract_traceLib"
  val ERR = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

in

  fun save_exps_json exps =
     let fun mk_json [] jsonlist = rev jsonlist
	   | mk_json (x::xs) jsonlist =
	     let fun mk_exp (exp_id, exp_res, states) =
		 let
		   val (s1,s2) = case states of
				     [s1,s2] => (s1,s2)
				   | [s1,s2,st] => if (fst st) = "input_train" then
						       (s1,s2)
						   else
						       raise ERR "save_exps_json::mk_exp" "training state was expected"
				   | _ => raise ERR "save_exps_json::mk_exp" "pair of states not as expected";
		   val expjson = (Json.OBJECT
				      [("id", Json.NUMBER (Arbnum.fromInt exp_id)),
				       ("result", Json.STRING exp_res),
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

  fun angr_extract_traces
	  bprog_w_obs
	  binary
	  (entry, exits)
	  exps
	  instr_data_json
	  regs
	  use_com =
      let
	  val magicinputfilename = (bir_angrLib.get_pythondir()) ^ "/magicinput.bir";
	  val _ = bir_fileLib.makedir true (bir_angrLib.get_pythondir());
	  val (bprog_t_m, obsrefmap) = bir_angrLib.obsrefmap_conv_prog bprog_w_obs;
	  val obsrefmapjson = bir_angrLib.save_obsrefmap_json obsrefmap;

	  val bprog_json_str = birprogjsonexportLib.birprogtojsonstr bprog_t_m;
	  val _ = bir_fileLib.write_to_file magicinputfilename bprog_json_str;
	  val entryjsonfilename = (bir_angrLib.get_pythondir()) ^ "/entry.json";
	  val usePythonPackage = not (Option.getOpt(OS.Process.getEnv("HOLBA_ANGR_USE_PYTHONDIR"), "") = "1");

	  val exps_json = Json.ARRAY (save_exps_json exps);
	  val tracesfilename = bir_fileLib.get_tempfile "traces" ".json";

	  val addIndents = true;
	  val serialize = if addIndents then Json.serialiseIndented else Json.serialise;

	  val entry_json_list =
	      [("bin", Json.STRING binary),
	       ("birprogram", Json.STRING magicinputfilename),
	       ("entry", Json.NUMBER entry),
	       ("exits", Json.ARRAY (List.map Json.NUMBER exits)),
	       ("use_com", Json.BOOL use_com),
	       ("obsrefmap", obsrefmapjson),
	       ("align_positive", Json.BOOL false),
	       ("traces_filename", Json.STRING tracesfilename),
	       ("instr_data", instr_data_json),
	       ("experiments", exps_json)]
	      @ (bir_angrLib.save_regs_json regs);

	  val entry_json_str = serialize (Json.OBJECT (entry_json_list));
	  val _ = bir_fileLib.write_to_file entryjsonfilename entry_json_str;

	  val out = bir_angrLib.run_angr_exec usePythonPackage entryjsonfilename ["-dc", "-ce" , "-et", "-eop"];

	  val marker_line = "Finished exporting traces.";
	  val split_lines = String.tokens (fn x => x = #"\n") out;
	  val last_line = if List.null split_lines then
			      raise ERR "angr_extract_traces" "empty output"
			  else List.last split_lines;
	  val _ = if last_line = marker_line then ()
		  else raise ERR "angr_extract_traces" "check on marker line failed";
      in
	  tracesfilename
      end;

  fun extract_traces_to_file
	  bprog
	  bprog_w_obs
	  binary
	  (entry, exits)
	  expslist
	  regs
	  disasm_instrs
	  use_com =
      let
	  val instr_data_json =
	      bir_instr_dataLib.gen_instr_data_json bprog disasm_instrs use_com;

	  val tracesfilename =
	      angr_extract_traces
		  bprog_w_obs
		  binary
		  (entry, exits)
		  expslist
		  instr_data_json
		  regs
		  use_com;

      in
	  tracesfilename
      end;



end (* local *)

end (* struct *)
