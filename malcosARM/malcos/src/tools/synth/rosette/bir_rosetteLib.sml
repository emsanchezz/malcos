structure bir_rosetteLib =
struct

type res_type = string * string;
type error_info = string * string;
datatype synth_result = SynthSolution of (res_type * res_type * res_type * res_type)
		      | ErrorCase of error_info;

local
  open HolKernel Parse boolLib bossLib;

  open Json bslSyntax bir_quotationLib listSyntax;
  open bir_exp_memTheory bir_exp_memSyntax;
  open bir_valuesTheory bir_valuesSyntax;
  open bir_expTheory bir_expSyntax;
  open bir_immTheory bir_immSyntax;
  open bir_interval_expTheory;
  open bir_typing_expTheory;
  open bir_bool_expSyntax;
  open bir_envSyntax;
  open numSyntax;
  open bir_synthLib;

  (* error handling *)
  val libname = "bir_rosetteLib"
  val ERR = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

  infix 9 <?>;
  infix 8 <|>;
  fun init [x] = []
    | init (x::y::ys) = let val zs = init (y::ys) in x::zs end;
  fun intercalate x zs = foldr (fn (z,zs) => if null zs then z::zs else z::x::zs) [] zs;


  fun racket_dir () =
      case Option.mapPartial (fn p => if p <> "" then SOME p else NONE)
                             (OS.Process.getEnv("HOLBA_RACKET_DIR")) of
          NONE => raise ERR "racket_dir" "the environment variable HOLBA_RACKET_DIR is not set"
        | SOME p => (p ^ "/bin/racket");

  val rosette_bircore_dynamic_regs_path =
      case Option.mapPartial (fn p => if p <> "" then SOME p else NONE)
                             (OS.Process.getEnv("HOLBA_DIR")) of
          NONE => raise ERR "get_rosette_bircore_path" "the environment variable HOLBA_DIR is not set"
        | SOME p => (p ^ "/src/tools/synth/rosette/bir-core-dynamic-regs.rkt");

  val rosette_bircore_com_path_default =
      case Option.mapPartial (fn p => if p <> "" then SOME p else NONE)
                             (OS.Process.getEnv("HOLBA_DIR")) of
          NONE => raise ERR "get_rosette_bircore_com_path" "the environment variable HOLBA_DIR is not set"
        | SOME p => (p ^ "/src/tools/synth/rosette/bir-core-com.rkt");

  fun get_rosette_bircore_com_path () =
      case Option.mapPartial (fn p => if p <> "" then SOME p else NONE)
                             (OS.Process.getEnv("ROSETTE_BIR_CORE_PATH")) of
          NONE => rosette_bircore_com_path_default
        | SOME p => p;

  val rosette_bircore_path =
      case Option.mapPartial (fn p => if p <> "" then SOME p else NONE)
                             (OS.Process.getEnv("HOLBA_DIR")) of
          NONE => raise ERR "get_rosette_bircore_path" "the environment variable HOLBA_DIR is not set"
        | SOME p => (p ^ "/src/tools/synth/rosette/bir-core.rkt");


  fun set_pos fname pos expected =
      case !pos of
	  NONE => pos := SOME expected
	| SOME p => if p = expected then () else raise ERR (fname ^"::set_pos") ("expected " ^ Int.toString expected ^ ", got " ^ Int.toString p);

  fun gen_extract_post_operand_rosette_ bprog addr pos =
      seq (token (string "POST-OPERAND")) (bind (token dec) (fn opernum =>
	(set_pos "gen_extract_post_operand_rosette_" pos 1;
	 return (bir_operand_helpersLib.find_operand (Arbnum.toInt opernum) bprog addr true))));

  fun gen_extract_operand_rosette_ bprog addr pos =
      seq (token (string "OPERAND")) (bind (token dec) (fn opernum =>
	(set_pos "gen_extract_operand_rosette_" pos 0;
	 return (bir_operand_helpersLib.find_operand (Arbnum.toInt opernum) bprog addr false))));

  fun gen_extract_operand_rosette bprog addr pos =
      try (gen_extract_operand_rosette_ bprog addr pos) <|>
	  (gen_extract_post_operand_rosette_ bprog addr pos);

  fun gen_post_operand_var_rosette_ sz pos =
      seq (token (string "POST-OPERAND")) (bind (token dec) (fn opernum =>
	(set_pos "gen_post_operand_var_rosette_" pos 1;
	 return (bden (bvar ("POST_OPERAND_" ^ Arbnum.toString opernum) (gen_mk_BType_Imm sz))))));

  fun gen_operand_var_rosette_ sz pos =
      seq (token (string "OPERAND")) (bind (token dec) (fn opernum =>
	(set_pos "gen_operand_var_rosette_" pos 0;
	 return (bden (bvar ("OPERAND_" ^ Arbnum.toString opernum) (gen_mk_BType_Imm sz))))));

  fun gen_operand_var_rosette sz pos =
      try (gen_operand_var_rosette_ sz pos) <|>
	  (gen_post_operand_var_rosette_ sz pos);

  fun gen_operand_rosette bprog addr pos =
      case (bprog, addr) of
	  (SOME bp, SOME a) => gen_extract_operand_rosette bp a pos
	| (NONE, NONE) => gen_operand_var_rosette 64 pos
	| _ => raise ERR "gen_operand_rosette" "something worng";

  val binary =
      choicel [seq (string "BIExp_And") (return band)
              ,seq (string "BIExp_Or") (return bor)
	      ,seq (string "BIExp_Xor") (return bxor)
	      ,seq (string "BIExp_Plus") (return bplus)
              ,seq (string "BIExp_Minus") (return bminus)
              ,seq (string "BIExp_Mult") (return bmult)
	      ,seq (string "BIExp_Div") (return bdiv)
	      ,seq (string "BIExp_SignedDiv") (return bsdiv)
              ,seq (string "BIExp_Mod") (return bmod)
              ,seq (string "BIExp_SignedMod") (return bsmod)
	      ,seq (string "BIExp_LeftShift") (return blshift)
	      ,seq (string "BIExp_RightShift") (return brshift)
	      ,seq (string "BIExp_SignedRightShift") (return bsrshift)] <?> "binary operator";
      
  val binary_pred =
      choicel [seq (string "BIExp_Equal") (return beq)
              ,seq (string "BIExp_NotEqual") (return bneq)
              ,seq (string "BIExp_LessThan") (return blt)
	      ,seq (string "BIExp_SignedLessThan") (return bslt)
	      ,seq (string "BIExp_LessOrEqual") (return ble)
              ,seq (string "BIExp_SignedLessOrEqual") (return bsle)] <?> "binary predicate operator";

  val bunary =
      choicel [seq (string "BIExp_ChangeSign") (return bchsign)
              ,seq (string "BIExp_Not") (return bnot)
              ,seq (string "BIExp_CLZ") (return bclz)
              ,seq (string "BIExp_CLS") (return bcls)] <?> "unary operator";

  val bcast =
      choicel [seq (string "BIExp_UnsignedCast") (return BIExp_UnsignedCast_tm)
              ,seq (string "BIExp_SignedCast") (return BIExp_SignedCast_tm)
              ,seq (string "BIExp_HighCast") (return BIExp_HighCast_tm)
              ,seq (string "BIExp_LowCast") (return BIExp_LowCast_tm)] <?> "cast operator";

  val birexp_t =
      choicel [seq (string "BExp_Const") (return BExp_Const_tm)
              ,seq (string "BExp_MemConst") (return BExp_MemConst_tm)
              ,seq (string "BExp_Den") (return BExp_Den_tm)
	      ,seq (string "BExp_Cast") (return BExp_Cast_tm)
	      ,seq (string "BExp_UnaryExp") (return BExp_UnaryExp_tm)
              ,seq (string "BExp_BinExp") (return BExp_BinExp_tm)
	      ,seq (string "BExp_BinPred") (return BExp_BinPred_tm)
              ,seq (string "BExp_MemEq") (return BExp_MemEq_tm)
	      ,seq (string "BExp_IfThenElse") (return BExp_IfThenElse_tm)
              ,seq (string "BExp_Load") (return BExp_Load_tm)
	      ,seq (string "BExp_Store") (return BExp_Store_tm)] <?> "bir term expression";

  val gen_instr_type_rosette =
      bind (many1 (letter <|> (char #"-"))) (fn n =>
        return (String.implode (List.map Char.toLower n)));

(* val tbv = "(bv #x0000000000000008 64)"; *)
(* parse (bitvector ()) tbv; *)
   fun bitvector () =
      let
	val hex_num = bind (many1 hexdigit) (fn n =>
					return (String.implode n)) <?> "hex number";
	val bv_val = seq (char #"#") (seq (char #"x") (bind hex_num (fn v =>
					return (Arbnum.fromHexString ("0x" ^ v)))));
	val bv = seq (token (string "bv")) (bind (token (bv_val <|> dec)) (fn n =>
					(bind dec (fn sz => return (mk_Imm_of_num (Arbnum.toInt sz) n)))));
      in
        bracket (char #"(") bv (char #")")
      end;

(* val tbvar = "(BVar (REG R23))"; *)
(* parse (gen_var_rosette 64 NONE) tbvar; *)
   fun gen_var_rosette sz pos extracted_regs =
       let
	 fun parse_extracted_reg regn regs =
	   case (Int.fromString regn) of
	       SOME rn => if rn < List.length regs then
			    fst (List.nth (regs, rn))
			  else
			    raise ERR "gen_var_rosette::parse_extracted_reg" "reg number is out of bounds"
	     | NONE => raise ERR "gen_var_rosette::parse_extracted_reg" "register is expected to be a number"

	 fun reg_enc1 () = (seq (token (string "REG"))
				(bind (many1 (letter <|> digit <|> char #"_")) (fn rname =>
				return (String.implode rname))));
	 fun reg_enc2 regs = (seq (token (string "REGn"))
				  (bind (many1 (digit)) (fn rnum =>
				return (parse_extracted_reg (String.implode rnum) regs))));
	 val parse_reg =
	     case extracted_regs of
		 NONE => reg_enc1 ()
	       | SOME rs => reg_enc2 rs;
	 val reg = bracket (char #"(") parse_reg (char #")");
	 fun set_sz reg =
	     if String.isPrefix "ProcState_" reg
	     then 1
	     else sz;

	 val b = seq (token (string "BVar")) (bind reg (fn r =>
		     (set_pos "gen_var_rosette" pos 0;
		      return (r, (set_sz r)))));
       in
	 bracket (char #"(") b (char #")")
       end;

   fun gen_reg_rosette sz (n,t) =
       let
	 val bvar_exp = bvar n (gen_mk_BType_Imm t);
	 val bden_exp = bden bvar_exp;
       in
	 if String.isPrefix "ProcState_" n
	 then bucasti sz bden_exp
	 else bden_exp
       end;

  fun gen_bir_exp_rosette bprog addr pos extracted_regs =
      fix (fn bir_exp =>
              let open Word;
		  val sz = 64;
		  val bimm = (seq (string "Bit") dec);
		  val bvect_exp = bitvector ();
		  val var = gen_var_rosette sz pos extracted_regs;
		  val bconst_exp = seq (token (string "BExp_Const")) (bind (token bvect_exp) (fn bv =>
					return (bconstimm bv))) <?> "bconst";
		  val bden_exp = seq (token (string "BExp_Den")) (fmap (gen_reg_rosette sz) (token var)) <?> "bden_exp";
		  val operand_exp = gen_operand_rosette bprog addr pos;
		  val bunary_exp = seq (token (string "BExp_UnaryExp")) (bind (token bunary) (fn buop => fmap buop (token bir_exp))) <?> "bunary";
		  val bcast_exp = seq (token (string "BExp_Cast")) (bind (token bcast) (fn bc =>
					(bind (token bir_exp) (fn be => (bind (token bimm) (fn sz =>
					return (bcasti bc (Arbnum.toInt sz) be))))))) <?> "bcast";
		  val default_mem = mk_BExp_MemConst (“Bit64”, “Bit8”,  mk_var ("MEM",Type`:num |-> num`));
		  val mem_load =
                      seq (token (string "BExp_Load"))
			  (seq (token (string "(BExp_Den (BVar MEM))")) (bind (token bir_exp) (fn baddr =>
				(seq (token (string "BEnd_LittleEndian")) (bind (token bimm) (fn sz =>
                        (return (bloadi_le default_mem baddr (Arbnum.toInt sz)))))))));
		  val bifthenelse = seq (token (string "BExp_IfThenElse"))
                                 (bind (token bir_exp) (fn bc =>
                                 (bind (token bir_exp) (fn bt =>
                                 (bind (token bir_exp) (fn bf =>
                                 return (bite (bc,bt,bf))))))))
                                 <?> "if-then-else";
		  val cbirexp =  choicel [bracket (char #"(") bir_exp (char #")")
					 ,try bunary_exp
					 ,try bcast_exp
		  			 ,try bconst_exp
					 ,try mem_load
					 ,try bifthenelse
					 ,try bden_exp
					 ,try operand_exp] <?> "bir expression";
		  val bbin_exp = seq (token (string "BExp_BinExp")) (bind (token binary) (fn bop => return (curry bop))) <?> "bbin-exp";
		  val bpred_exp = seq (token (string "BExp_BinPred")) (bind (token binary_pred) (fn bp => return (curry bp))) <?> "bpred-exp";
		  val binpred = bind (token (try bpred_exp <|> bbin_exp)) (fn bop =>
                                bind (token cbirexp) (fn be1 =>
                                bind (token cbirexp) (fn be2 =>
                                return (bop be1 be2)))) <?> "BIR binary expression"

		  val birexp = (bind (token binpred) (fn be => return be));
	      in
		try birexp <|> cbirexp
              end
          ) <?> "rosette expression";

  fun bir_rosette_bexp bprog baddr pos extracted_regs =
      (bracket (char #"(")
	       (seq (token (string "BEXP"))
	            (token (gen_bir_exp_rosette bprog baddr pos extracted_regs)))
	       (char #")"))

  fun bir_rosette_exp_wo_t bprog baddr pos extracted_regs =
      bind (bir_rosette_bexp bprog baddr pos extracted_regs)
	   (fn be => return ((NONE: string option), be))

  fun bir_rosette_exp bprog baddr pos extracted_regs =
      bracket (char #"(") (seq (token (string "IF"))
	      (bind (token gen_instr_type_rosette) (fn t =>
		(bind (bir_rosette_bexp bprog baddr pos extracted_regs)
		      (fn be => return ((SOME t), be))))))
	      (char #")")

  fun gen_rosette_exp bprog baddr pos extracted_regs =
      try (bir_rosette_exp bprog baddr pos extracted_regs) <|>
	  (bir_rosette_exp_wo_t bprog baddr pos extracted_regs);

  fun start_rosette_def p =
      bracket (char #"(") (seq (token (string "define")) p) (char #")")

  (* Note: with (print-forms sol) *)
  fun gen_rosette_exp_from_print_forms bprog baddr pos extracted_regs =
      start_rosette_def (seq (token (string "myexpr"))
	      (gen_rosette_exp bprog baddr pos extracted_regs))

(* val tidx = "(define idx 4)"; *)
(* parse (rosette_idx ()) tidx; *)
  fun rosette_idx p =
      start_rosette_def (seq (token (string "idx"))
	(bind (many1 digit) (fn i =>
		return (Arbnum.fromString (String.implode i)))))

  fun rosette_addr p =
      bitvector ()

in  (* local *)
 local
  open String;

  fun match p str = parse (seq junk p) str
                    handle e => raise ERR "match" (make_string_parse_error e)
                    handle Match => raise ERR "parser match error" ("cannot deal with: " ^ str);

  fun parse_rosette_exp str bprog baddr pos extracted_regs =
      match (gen_rosette_exp_from_print_forms bprog baddr pos extracted_regs) str;

  fun parse_rosette_idx str =
      match (rosette_idx ()) str;

  fun parse_rosette_addr str =
      match (rosette_addr ()) str;

 in
  (* make this function available for mechanized testing (test scripts) *)
  val parse_rosette_exp = parse_rosette_exp;
  val racket_dir_fun = racket_dir;

  fun rosette_result (e,i,a) bprog bprog_w_obs extracted_regs disasm_instrs =
      let val pos = ref (NONE: int option);
	  val bimm = parse_rosette_addr a;

	  val (typ_o, bexpr) =
	    parse_rosette_exp e (SOME bprog_w_obs) (SOME bimm) pos extracted_regs;

	  val instr_type =
	    case typ_o of
	      SOME typ => typ
	    | NONE =>
	      case disasm_instrs of
	        NONE   => bir_instr_typeLib.extract_instr_type_from_birprog bprog bimm
	      | SOME d => bir_instr_typeLib.extract_instr_type_from_disasm_instrs d bimm;

	  val pos =
	    case !pos of
              SOME p => p
	    | NONE => raise ERR "rosette_result" "pos not available";
      in
      (SynthBIR (bir_synth { expr = bexpr
			   , idx  = parse_rosette_idx i
			   , addr = bimm
			   , pos  = pos }), SOME instr_type)
      end;

  fun rosette_except (exc_type, str) =
      let
	val except =
	  if exc_type = "Unsat" then SynthUnsat
	  else if exc_type = "Timeout" then SynthTimeout
	  else if exc_type = "Exception" then SynthError (SOME str)
	  else if exc_type = "Error" then SynthError NONE
	  else raise ERR "rosette_except" "undefined exception";
      in
	(SynthException except, NONE)
      end;

  fun parse_rosette_contract_obs_model contract_obs_model_str =
      List.map (fn (typ,exp_str) =>
	let
	  val (_,exp) = parse_rosette_exp exp_str NONE NONE (ref NONE) NONE
	in
	  (typ, exp)
	end) contract_obs_model_str;

 end;

  fun parse_contract_obs_model contract_obs_model_str =
      parse_rosette_contract_obs_model contract_obs_model_str;

  fun process_rosette_out str =
     let
       val marker_line_print_forms = ".rkt:"; (* Note: with (print-forms sol) *)
       val marker_line_addr        = "Address:";
       val marker_line_debug       = "DEBUG INFO";
       val lines = String.tokens (fn x => x = #"\n") str;

       fun splitStrList ([], acc) = acc
	 | splitStrList (x::xs, acc) =
	   if (String.isSubstring marker_line_print_forms x orelse
	       marker_line_addr  = x orelse
	       marker_line_debug = x)
	   then splitStrList (xs, acc@[[]])
	   else let fun appendStrList ([]) = []
		      | appendStrList (y::[]) = [y@[x]]
		      | appendStrList (y::ys) = y :: appendStrList (ys)
		in
		  splitStrList (xs, appendStrList acc)
		end;

       fun parse_rosette_err s =
	 let
	   val marker_line_unsat   = "Solution UNSAT";
	   val marker_line_timeout = "with-limit: out of time";
	   val marker_line_except  = "Exception:";
	 in
	   if String.isSubstring marker_line_unsat s then ("Unsat", s)
	   else if String.isSubstring marker_line_timeout s then ("Timeout", s)
	   else if String.isSubstring marker_line_except s then ("Exception", s)
	   else ("Error", s)
	 end;
     in
       case (splitStrList (lines, []: string list list)) of
	 [exp_list, idx_list, addr_list, dbg_list] =>
	     SynthSolution
	       (("Exp", String.concat exp_list),
		("Idx", String.concat idx_list),
		("Addr", String.concat addr_list),
		("Debug", String.concat dbg_list))
       | _ => ErrorCase (parse_rosette_err str)
     end;

   fun parse_rosette_result output_str bprog bprog_w_obs extracted_regs disasm_instrs debug =
      case (process_rosette_out output_str) of
	SynthSolution (("Exp", exp),
		       ("Idx", idx),
		       ("Addr", addr),
		       ("Debug", dbg)) =>
	let
	  val _ = if not debug andalso dbg <> "" then
		  raise ERR "parse_rosette_result" "parser check on debug into failed" else ();
	in
	  ((rosette_result (exp, idx, addr) bprog bprog_w_obs extracted_regs disasm_instrs),
	   SOME exp,
	   if dbg = "" then NONE else SOME dbg)
	end
      | ErrorCase es => (rosette_except es, NONE, NONE)
      | _ => raise ERR "parse_rosette_result" "Rosette parser error";

  fun save_exps_json exps =
    let fun mk_json [] tracesfilelist jsonlist = (rev tracesfilelist, rev jsonlist)
	  | mk_json (x::xs) tracesfilelist jsonlist =
	    let fun mk_exp (exp_id, exp_res, states) =
		  let
		    val (s1,s2) = case states of
				      [s1,s2] => (s1,s2)
				    | [s1,s2,st] => if (fst st) = "input_train" then
							(s1,s2)
						    else
							raise ERR "save_exps_json::mk_exp" "training state was expected"
				    | _ => raise ERR "save_exps_json::mk_exp" "pair of states not as expected";
		    val tracesfilename =  bir_fileLib.get_simple_tempfile ("rosette-traces/" ^ (Int.toString exp_id) ^ ".rkt");
		    val expjson = (Json.OBJECT
						     [("id", Json.NUMBER (Arbnum.fromInt exp_id)),
						      ("filename", Json.STRING tracesfilename),
						      ("result", Json.STRING exp_res),
						      s1,
						      s2])
		  in
		    (tracesfilename, expjson)
		  end
	    in
	      let val (tfile, ejson) = mk_exp x;
	      in
		mk_json xs (tfile::tracesfilelist) (ejson::jsonlist)
	      end
	    end
    in
      mk_json exps [] []
    end

  fun do_rosette_exp_traces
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

	val addIndents = true;
	val serialize = if addIndents then Json.serialiseIndented else Json.serialise;
	val _ = bir_fileLib.makedir true (bir_fileLib.get_simple_tempfile "rosette-traces/");
	val (tracesfilename, expsjson) = save_exps_json exps;
	val entry_json_list = [("bin", Json.STRING binary),
			       ("birprogram", Json.STRING magicinputfilename),
			       ("entry", Json.NUMBER entry),
			       ("exits", Json.ARRAY (List.map Json.NUMBER exits)),
			       ("use_com", Json.BOOL use_com),
			       ("obsrefmap", obsrefmapjson),
			       ("instr_data", instr_data_json),
			       ("experiments", Json.ARRAY expsjson)];
	val entry_json_str = serialize (Json.OBJECT (entry_json_list@(bir_angrLib.save_regs_json regs)));
	val _ = bir_fileLib.write_to_file entryjsonfilename entry_json_str;
	val out = bir_angrLib.run_angr_exec usePythonPackage entryjsonfilename ["-dc", "-ce" , "-et", "-eop", "-rt"];
	val marker_line = "Finished exporting traces.";
	val split_lines = String.tokens (fn x => x = #"\n") out;
	val last_line = if List.null split_lines then
			    raise ERR "do_rosette_exp_traces" "empty output"
			else List.last split_lines;
	val _ = if last_line = marker_line then ()
		else raise ERR "do_rosette_exp_traces" "check on marker line failed";
      in
	tracesfilename
      end

  fun gen_rosette_inputs inputfiles =
      (List.foldr (fn (i,str) => "\n" ^ (bir_fileLib.read_from_file i) ^ str) "" inputfiles);

  fun gen_rosette_trace_name exps =
      let fun mk_exp_run_string (eid,eres,_) =
	      let val (exp_typ, rosette_fun_typ) =
		      if (eres = "false") then ("c", "diff1") else
		      if (eres = "true") then ("p", "no-diff1") else
		      raise ERR "gen_rosette_trace_name::mk_exp_run_string" "unexpected experiment result"
	      in
		(rosette_fun_typ,
		 (exp_typ ^ (Int.toString eid) ^ "-r0",
		  exp_typ ^ (Int.toString eid) ^ "-r1"))
	      end
      in
        List.map (fn exp => mk_exp_run_string exp) exps
      end

  fun mk_debug_info info =
      ("(when debug?\n\t(begin\n\t\t" ^ info ^ "))\n");

  fun mk_hard_constraint (fname,(trace1,trace2)) =
      ("(assert (" ^ fname ^ " " ^ trace1 ^ " " ^ trace2 ^ " myexpr idx))\n");

  fun gen_rosette_hard_constraints f_and_t_names =
      List.foldr (fn (exp,str) => "\t\t\t\t" ^ (mk_hard_constraint exp) ^ str) "" f_and_t_names;

  fun mk_count_procedure expr =
      "(count false? (list\n" ^ expr ^ "\t\t\t\t))";

  fun mk_soft_constraint (fname,(trace1,trace2)) =
      ("(" ^ fname ^ " " ^ trace1 ^ " " ^ trace2 ^ " myexpr idx)\n");

  fun gen_rosette_constraints_split f_and_t_names fun_constraint_c fun_constraint_p =
      List.foldr (fn ((fname,traces),(str1,str2)) =>
	if fname = "diff1" then
	    ("\t\t\t\t" ^ (fun_constraint_c (fname,traces)) ^ str1, str2)
	else
	    if fname = "no-diff1" then
		(str1, "\t\t\t\t" ^ (fun_constraint_p (fname,traces)) ^ str2)
	    else
		raise ERR "gen_rosette_constraints" ("unexpected rosette function name: " ^ fname)
		 ) ("","") f_and_t_names;

  fun gen_rosette_hard_and_soft_constraints f_and_t_names =
      let val (hc,sc) = gen_rosette_constraints_split f_and_t_names mk_hard_constraint mk_soft_constraint;
      in
	(hc, mk_count_procedure sc)
      end;

  fun gen_rosette_soft_constraints f_and_t_names (sc_cn, sc_pn) =
      let val (sc_c,sc_p) =
	    gen_rosette_constraints_split f_and_t_names mk_soft_constraint mk_soft_constraint;
	  val defsc_c = ("(define " ^ sc_cn ^ " " ^ (mk_count_procedure sc_c) ^ ")\n");
	  val defsc_p = ("(define " ^ sc_pn ^ " " ^ (mk_count_procedure sc_p) ^ ")\n");
      in
	(defsc_c, defsc_p)
      end;

  val except_sol =
      "(unless (sat? sol)\n" ^
      "\t(when (unsat? sol)\n\t\t(printf \"Solution UNSAT\\n\"))\n" ^
      "\t(when (exn:fail? sol)\n\t\t(printf \"Exception: ~a\\n\" (exn-message sol)))\n" ^
      "\t(exit))\n";

  fun gen_rosette_optimize opt exprs constraints =
      (* The expressions exprs can be integer, real or bitvector. *)
      let val t = String.concatWith " " exprs;
	  val opt =
	      "(define sol (optimize\n" ^
	      "\t\t\t#:" ^ opt ^ " (list " ^ t ^ ")\n" ^
	      "\t\t\t#:guarantee\n\t\t\t(begin\n" ^
	      constraints ^
	      "\t\t\t\t)))\n\n" ^
	      except_sol ^
	      "(print-forms sol)\n\n";
      in opt end

  fun gen_rosette_optimize_w_timeout opt exprs constraints =
      (* The expressions exprs can be integer, real or bitvector. *)
      let val t = String.concatWith " " exprs;
	  val opt =
	      "(define sol (with-handlers ([exn:fail? (lambda (e) e)])\n" ^
	      "(with-limits 3000 #f ; seconds and megabytes limits\n" ^
	      "\t\t(optimize\n" ^
	      "\t\t\t#:" ^ opt ^ " (list " ^ t ^ ")\n" ^
	      "\t\t\t#:guarantee\n\t\t\t(begin\n" ^
	      constraints ^
	      "\t\t\t\t)))))\n\n" ^
	      except_sol ^
	      "(print-forms sol)\n\n";
      in opt end

  fun gen_rosette_optimize_relaxed_w_timeout opt exprs constraints constraints_relaxed =
      (* The expressions exprs can be integer, real or bitvector. *)
      let val t = String.concatWith " " exprs;
	  val opt =
	      "(define sol1 (with-handlers ([exn:fail? (lambda (e) e)])\n" ^
	      "(with-limits 3000 #f ; seconds and megabytes limits\n" ^
	      "\t\t(optimize\n" ^
	      "\t\t\t#:" ^ opt ^ " (list " ^ t ^ ")\n" ^
	      "\t\t\t#:guarantee\n\t\t\t(begin\n" ^
	      constraints ^ (* at least one counterexample and one positive-examples are true *)
	      "\t\t\t\t)))))\n\n" ^
	      "(define sol (with-handlers ([exn:fail? (lambda (e) e)])\n" ^
	      "(with-limits 3000 #f\n" ^
	      "\t(if (unsat? sol1)\n" ^
	      "\t\t(optimize\n" ^
	      "\t\t\t#:" ^ opt ^ " (list " ^ t ^ ")\n" ^
	      "\t\t\t#:guarantee\n\t\t\t(begin\n" ^
	      constraints_relaxed ^ (* at least one counterexample is true *)
	      "\t\t\t\t))\n" ^
	      "\t\tsol1))))\n\n" ^
	      except_sol ^
	      "(print-forms sol)\n\n";
      in opt end

  fun gen_rosette_solution constraints =
      let val sol =
	      "(define sol (solve\n\t\t\t(begin\n" ^
	      constraints ^
	      "\t\t\t\t)))\n\n" ^
	      except_sol ^
	      "(print-forms sol)\n\n";
      in sol end

  fun gen_rosette_postamble depth fsolution (exprun0, exprun1) debug_o =
      let val debug_str =
	      case debug_o of
		  NONE => ""
		| SOME d => d ^ "\n";
	  val postamble =
	      "(define myexpr (birexp #:depth " ^ depth ^ "))\n\n" ^
	      "(define idx (index #:depth 1))\n\n" ^
	      fsolution ^
	      "(define addr1 (run-addr (list-ref " ^ exprun0 ^ " (sol idx))))\n" ^
	      "(define addr2 (run-addr (list-ref " ^ exprun1 ^ " (sol idx))))\n" ^
	      "(assert (eq? addr1 addr2))\n" ^
	      "(printf " ^ "\"Address:\\n\"" ^ ")\n" ^
	      "(printf " ^ "\"~a\"" ^ " addr1)\n\n" ^
	      "(printf \"\\nDEBUG INFO\\n\")\n" ^
	      debug_str;
      in postamble end

  fun gen_rosette_file exps tracesfiles synth_depth extracted_regs use_soft_constraints use_com debug =
      let
	val core_rkt_file =
	    if extracted_regs then
		bir_fileLib.read_from_file rosette_bircore_dynamic_regs_path
	    else if use_com then
		bir_fileLib.read_from_file (get_rosette_bircore_com_path ())
	    else
		bir_fileLib.read_from_file rosette_bircore_path;

	val outfile = bir_fileLib.get_tempfile "theory" ".rkt";
	val inputs = gen_rosette_inputs tracesfiles;
	val fn_and_tn_list = gen_rosette_trace_name exps;
	val depth = case synth_depth of NONE => "2" | SOME d => d;
	val (exprun0, exprun1) = ((fst o snd o hd) fn_and_tn_list, (snd o snd o hd) fn_and_tn_list);

	val (sol, debug_o) =
	  if use_soft_constraints then
	    let val (sc_cn, sc_pn) = ("c-soft-constraints", "p-soft-constraints");
		val (sc_c, sc_p) = gen_rosette_soft_constraints fn_and_tn_list (sc_cn, sc_pn);
		val (num_cexps, num_pexps) =
		    List.foldl (fn ((ft,_),(nc,np)) =>
				   if ft = "diff1" then (nc + 1, np)
				   else if ft = "no-diff1" then (nc, np + 1)
				   else raise ERR "gen_rosette_file" "error in counting experiments")
			       (0,0) fn_and_tn_list;
		val cconstraints = "\t\t\t\t(assert (< c-soft-constraints " ^ (Int.toString num_cexps) ^ "))\n"
		val pconstraints = "\t\t\t\t(assert (< p-soft-constraints " ^ (Int.toString num_pexps) ^ "))\n";
		val opt_expr = "(+ " ^ sc_cn ^ " " ^ sc_pn ^ ")";
		val opt = gen_rosette_optimize_relaxed_w_timeout "minimize" [opt_expr] (cconstraints ^ pconstraints) cconstraints;
		val debug_s =
		  if debug then
		    let
		      val info = "(evaluate (list " ^ sc_cn ^ " " ^ sc_pn ^ ") sol)";
		    in
	              SOME (mk_debug_info info)
		    end
		  else NONE;
	    in
	      (sc_c ^ sc_p ^ opt, debug_s)
	    end
	  else
	    let val constraints = gen_rosette_hard_constraints fn_and_tn_list;
	    in
	      (gen_rosette_solution constraints, NONE)
	    end;
	val postamble = gen_rosette_postamble depth sol (exprun0, exprun1) debug_o;

	(* maximize idx *)
	(* val opt = gen_rosette_optimize "maximize" ["idx"] constraints; *)
	(* val postamble = gen_rosette_postamble depth opt (exprun0, exprun1); *)

	(*
	val (hc,sc) = gen_rosette_hard_and_soft_constraints fn_and_tn_list;
	val opt = gen_rosette_optimize "minimize" [sc] hc;
	val debug_o = NONE;
	val postamble = gen_rosette_postamble depth opt (exprun0, exprun1) debug_o;
	 *)

	val file_rkt_txt = core_rkt_file ^ inputs ^ postamble;
	val _ = bir_fileLib.write_to_file outfile file_rkt_txt;
	val _ = print ("Rosette file genereted.\n");
      in
	(outfile, file_rkt_txt)
      end

  fun exec_rosette filerkt debug =
      bir_exec_wrapLib.get_exec_output (racket_dir () ^ " " ^ filerkt ^ (if debug then " -d" else ""));


  fun do_rosette_synth
	bprog
	bprog_w_obs
	binary
	(entry, exits)
	synth_depth
	expslist
	regs
	disasm_instrs
	use_com =
    let
      val instr_data_json =
	  bir_instr_dataLib.gen_instr_data_json bprog disasm_instrs use_com;

      val tracesfilename =
	  do_rosette_exp_traces
	      bprog_w_obs
	      binary
	      (entry, exits)
	      expslist
	      instr_data_json
	      regs
	      use_com;

      val debug = true;
      val use_soft_constraints = true;
      val (filename, file_rkt_txt) =
	  gen_rosette_file expslist tracesfilename synth_depth (isSome regs) use_soft_constraints use_com debug;

      val timer = (Time.now());
      val rosette_out_str = exec_rosette filename debug;
      val d_s = Time.- (Time.now(), timer) |> Time.toString;
      val _ = if false then (print (rosette_out_str ^ "\n");
			     print ((PolyML.makestring regs) ^ "\n")) else ();
      val ((result, instr_type), rktoutexpr, debug_info) =
	  parse_rosette_result rosette_out_str bprog bprog_w_obs regs disasm_instrs debug;
    in
      SynthOutput (result, instr_type, (rktoutexpr, rosette_out_str), file_rkt_txt, d_s, debug_info)
    end;


end (* local *)


end (* struct *)
