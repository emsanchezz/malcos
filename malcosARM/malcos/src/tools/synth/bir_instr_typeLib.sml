structure bir_instr_typeLib =
struct

local
  open HolKernel Parse bossLib;;

  (* error handling *)
  val libname  = "bir_instr_typeLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

in


(* Disassembly *)
(* ==================================================================== *)
local
  open bir_disasmLib;
in

  fun instr_type_of_mnemonic m =
      case m of
	  "ldr"    => "load"
	| "ldrb"   => "load"
	| "ldrh"   => "load"
	| "ldrsb"  => "load"
	| "ldrsh"  => "load"
	| "ldrsw"  => "load"
	| "ldtr"   => "load"
	| "ldtrb"  => "load"
	| "ldtrh"  => "load"
	| "ldtrsb" => "load"
	| "ldtrsh" => "load"
	| "ldtrsw" => "load"
	| "ldur"   => "load"
	| "ldurb"  => "load"
	| "ldurh"  => "load"
	| "ldursb" => "load"
	| "ldursh" => "load"
	| "ldursw" => "load"
	| "ldp"    => "load-pair"
	| "ldpsw"  => "load-pair"
	| "str"   => "store"
	| "strb"  => "store"
	| "strh"  => "store"
	| "sttr"  => "store"
	| "sttrb" => "store"
	| "sttrh" => "store"
	| "stur"  => "store"
	| "sturb" => "store"
	| "sturh" => "store"
	| "stp"   => "store-pair"
	| "add"  => "add"
	| "sub"  => "sub"
	| "and"  => "and"
	| "mul"  => "mul"
	| "cmp"  => "cmp"
	| "cmn"  => "cmp"
	| "udiv" => "div"
	| "sdiv" => "sdiv"
	| "nop"  => "nop"
	| "mov"  => "mov"
	| "movz" => "mov"
	| "movn" => "mov"
	| "movk" => "mov"
	| "b"    => "branch"
	| "ret"  => "branch-indirect"
	| "cbz"  => "branch-cond"
	| "cbnz" => "branch-cond"
	| "tbz"  => "branch-cond"
	| "tbnz" => "branch-cond"
	| "b.eq" => "branch-cond"
	| "b.ne" => "branch-cond"
	| "b.cs" => "branch-cond"
	| "b.hs" => "branch-cond"
	| "b.cc" => "branch-cond"
	| "b.lo" => "branch-cond"
	| "b.mi" => "branch-cond"
	| "b.hi" => "branch-cond"
	| "b.ls" => "branch-cond"
	| "b.ge" => "branch-cond"
	| "b.lt" => "branch-cond"
	| "b.gt" => "branch-cond"
	| "b.le" => "branch-cond"
	| _ => raise ERR "instr_type_of_mnemonic" ("unknown instruction type: " ^ m);

  fun instr_type_of_disasm_instr (disasm_instr { mnemonic = m, ... }) =
      instr_type_of_mnemonic m;

  fun find_disasm_instr disasm_instrs a =
      List.find (fn disasm_instr { address = addr, ... } => a = addr) disasm_instrs;

  fun extract_instr_type_from_disasm_instrs disasm_instrs bimm =
      let
	val (_,wv) = bir_immSyntax.gen_dest_Imm bimm;
	val addr = if wordsSyntax.is_word_literal wv then
		     wordsSyntax.dest_word_literal wv
		   else raise ERR "extract_instr_type_from_disasm_instrs" "can only handle word literals";

	val instr = find_disasm_instr disasm_instrs addr;
      in
	case instr of
	  SOME i => instr_type_of_disasm_instr i
	| NONE => raise ERR "extract_instr_type_from_disasm_instrs" "disasm instruction not found"
      end;

  fun addr_instr_type_map_of_disasm_instrs disasm_instrs sz =
      map (fn disasm_instr { address = a, mnemonic = m, ... } =>
        let
	  val baddr = bir_immSyntax.mk_Imm_of_num sz a;
	  val instr_type = instr_type_of_mnemonic m;
	in
	  (baddr, instr_type)
	end) disasm_instrs;

end;


(* ==================================================================== *)


(* BIR *)
(* ==================================================================== *)
local
  open listSyntax;
  open bir_programSyntax;
  open bir_expSyntax;
  open bir_envSyntax;
  open bir_exp_immSyntax;
  open bir_program_labelsSyntax;
in

fun extract_instr_opcode_from_assembly "" = "null"
  | extract_instr_opcode_from_assembly c =
    case (String.tokens (fn x => x = #" ") c) of
	opcode :: _ => opcode
      | _ => raise ERR "extract_instr_opcode_from_assembly" "opcode not found";

fun extract_instr_from_comment c =
    let
	val cs = snd (bir_auxiliaryLib.list_split_pred #" " (String.explode c));

	fun match_brackets left right s =
	    if not (String.size s = 0) andalso
	       String.sub(s,0) = left andalso
	       String.sub(s,String.size s - 1) = right
	    then String.extract(s,1,SOME(size s - 2))
	    else raise ERR "match_brackets" "brackets not as expected";
    in
	match_brackets #"(" #")" (String.implode cs)
    end;

fun extract_assembly_from_bir_label bbl =
    if is_BL_Address_HC bbl then
	extract_instr_from_comment (stringSyntax.fromHOLstring ((snd o dest_BL_Address_HC) bbl))
    else
	"";

  fun check_flags [] = true
    | check_flags (stmt::stmts) =
      if is_BStmt_Assign stmt then
	  let val (var,exp) = dest_BStmt_Assign stmt;
	      val (varname, vartype) = (dest_BVar_string) var;
	  in
	      case (varname, vartype) of
		  ("ProcState_C", Bit1_tm) => check_flags stmts
		| ("ProcState_N", Bit1_tm) => check_flags stmts
		| ("ProcState_V", Bit1_tm) => check_flags stmts
		| ("ProcState_Z", Bit1_tm) => check_flags stmts
		| _ => false
	  end
      else
	  check_flags stmts;

  fun dest_bir_address bbl =
      if is_BL_Address_HC bbl then
	  fst (dest_BL_Address_HC bbl)
      else if is_BL_Address bbl then
	  dest_BL_Address bbl
      else
	  raise ERR "dest_bir_address" "unknown bir address";

  fun extract_addr_num bbl =
      let
	val baddr = dest_bir_address bbl;
	val (wsz,wv) = bir_immSyntax.gen_dest_Imm baddr;
      in
	if wordsSyntax.is_word_literal wv then
	  wordsSyntax.dest_word_literal wv
	else
	  raise ERR "extract_addr_num" "can only handle word literals"
      end;

  fun empty_stmts_instr_type lbl estmt =
    if is_BStmt_Jmp estmt then
      if is_BL_Address lbl then
	let
	  val instr_size = 4;
	  val jump = dest_BStmt_Jmp estmt;
	in
	  if is_BLE_Label jump then
	    let
	      fun get_addr bla =
		let open wordsSyntax;
		    val (_,wv) = (bir_immSyntax.gen_dest_Imm o dest_bir_address) bla;
		in
		  if is_word_literal wv then
		    (Arbnum.toInt o dest_word_literal) wv
		  else raise ERR "empty_stmts_instr_type::get_addr" "can only handle word literals"
		end;

	      val jump_addr = get_addr (dest_BLE_Label jump);
	      val addr = get_addr lbl;
	    in
	      if jump_addr <> (addr + instr_size)
	      then "branch" else "nop"
	    end
	  else
	    raise ERR "empty_stmts_instr_type" ("unknown bir jump: : " ^ (term_to_string jump))
	end
      else raise ERR "empty_stmts_instr_type" ("bir label is not an address: " ^ (term_to_string lbl))
    else if is_BStmt_CJmp estmt then "branch"
    else if is_BStmt_Halt estmt then "null"
    else raise ERR "empty_stmts_instr_type" ("unknown bir end statement: " ^ (term_to_string estmt));

  fun bexp_instr_type exp =
      if is_BExp_Load exp then "load"
      else if is_BExp_Store exp then
	  let val (sm,_,_,_)  = dest_BExp_Store exp;
	  in
	    if is_BExp_Store sm then "store-pair"
	    else "store"
	  end
      else if is_BExp_Den exp then "den"
      else if is_BExp_Cast exp then
	  let val (_,e,_) = (dest_BExp_Cast) exp;
	  in
	    bexp_instr_type e
	  end
      else if is_BExp_Const exp then "const"
      else if is_BExp_BinExp exp then
	  let val (bop,_,_) = (dest_BExp_BinExp) exp;
	  in
            if is_BIExp_And bop then "and"
	    else if is_BIExp_Or bop then "or"
	    else if is_BIExp_Xor bop then "xor"
	    else if is_BIExp_Plus bop then "add"
	    else if is_BIExp_Minus bop then "sub"
	    else if is_BIExp_Mult bop then "mul"
	    else if is_BIExp_Div bop then "div"
	    else if is_BIExp_SignedDiv bop then "sdiv"
	    else if is_BIExp_Mod bop then "mod"
	    else if is_BIExp_SignedMod bop then "smod"
	    else if is_BIExp_LeftShift bop then "lsl"
	    else if is_BIExp_RightShift bop then "lsr"
	    else if is_BIExp_SignedRightShift bop then "asr"
	    else
	      raise ERR "bexp_instr_type" ("unexpected BExp_BinExp operator: " ^ (term_to_string bop))
	  end
      else
	raise ERR "bexp_instr_type" ("unexpected BIR expression: " ^ (term_to_string exp));

  fun four_assigns_instr_type stmts =
      case stmts of
	[stmt1, stmt2, stmt3, stmt4] =>
	let
	  val be1 = (snd o dest_BStmt_Assign) stmt1;
	  val be2 = (snd o dest_BStmt_Assign) stmt2;
	  val be3 = (snd o dest_BStmt_Assign) stmt3;
	  val be4 = (snd o dest_BStmt_Assign) stmt4;
	  val t1 = bexp_instr_type be1;
	  val t2 = bexp_instr_type be2;
	  val t3 = bexp_instr_type be3;
	  val t4 = bexp_instr_type be4;
	in
	  case (t1,t2,t3,t4) of
	      ("load",_,"load",_) => "load-pair"
	    | (_,"load","load",_) => "load-pair"
	    | _ => raise ERR "four_assigns_instr_type" "unknown instruction type"
	end
      | _ => raise ERR "four_assigns_instr_type" "4 bir assign were expected";

  fun three_assigns_instr_type stmts =
      case stmts of
	[stmt1, stmt2, stmt3] =>
	let
	  val be1 = (snd o dest_BStmt_Assign) stmt1;
	  val be2 = (snd o dest_BStmt_Assign) stmt2;
	  val be3 = (snd o dest_BStmt_Assign) stmt3;
	  val t1 = bexp_instr_type be1;
	  val t2 = bexp_instr_type be2;
	  val t3 = bexp_instr_type be3;
	in
	  case (t1,t2,t3) of
	      ("load","load",_) => "load-pair"
	    | (_,"store",_) =>
	      let
		val (sm,_,_,_)  = dest_BExp_Store be2;
	      in
		if is_BExp_Store sm then "store-pair"
		else "store2"
	      end
	    | _ => raise ERR "three_assigns_instr_type" "unknown instruction type"
	end
      | _ => raise ERR "three_assigns_instr_type" "3 bir assign were expected";

  fun two_assigns_instr_type stmts =
      case stmts of
	[stmt1, stmt2] =>
	let
	  val t1 = bexp_instr_type ((snd o dest_BStmt_Assign) stmt1);
	  val t2 = bexp_instr_type ((snd o dest_BStmt_Assign) stmt2);
	in
	  case (t1,t2) of
	    ("load","load") => "load-pair"
	  | ("load",_) => "load2"
	  | _ => raise ERR "two_assigns_instr_type" "unknown instruction type"
	end
      | _ => raise ERR "two_assigns_instr_type" "2 bir assign were expected";

  fun instr_type_of_bir_block bb =
      let
	val (bbl,bbs,bbes) = dest_bir_block bb;
	val (stmt_list,_) = dest_list bbs;
      in
	case (List.filter is_BStmt_Assign stmt_list) of
	    []        => "null" (* empty_stmts_instr_type bbl bbes *)
	  | [bassign] => bexp_instr_type ((snd o dest_BStmt_Assign) bassign)
	  | bassigns  => if check_flags bassigns then
			   "cmp"
			 else if length bassigns = 2 then
			   two_assigns_instr_type bassigns
			 else if length bassigns = 3 then
			   three_assigns_instr_type bassigns
			 else if length bassigns = 4 then
			   four_assigns_instr_type bassigns
			 else
			   raise ERR "instr_type_of_bir_block" "too many bir assign statements"
      end;

  fun extract_instr_type_from_bir_label bb =
      let
	val (bbl,_,_) = dest_bir_block bb;

	val asm = extract_assembly_from_bir_label bbl;
	val opcode = extract_instr_opcode_from_assembly asm;
	val typ = instr_type_of_mnemonic opcode;
      in
	typ
      end;

  val instr_type_of_bir_block_ = instr_type_of_bir_block (* extract_instr_type_from_bir_label *);

  fun extract_instr_type_from_birprog bprog bimm =
      let
	val (blocks,_) = (dest_list o dest_BirProgram) bprog;
	val block = List.find (fn bb =>
			let val (bbl,_,_) = dest_bir_block bb;
			in
			  (identical bimm (dest_bir_address bbl))
			end) blocks;
      in
	case block of
	  SOME bb => instr_type_of_bir_block_ bb
	| NONE => raise ERR "extract_instr_type_from_birprog" "bir basic block not found"
      end;

  fun addr_instr_type_map_of_birprog bprog =
      let
	val (blocks,_) = (dest_list o dest_BirProgram) bprog;
      in
	map (fn bb =>
	  let val (bbl,_,_) = dest_bir_block bb;
	  in
	    ((dest_bir_address bbl), instr_type_of_bir_block_ bb)
	  end) blocks
      end;

end;



(* ==================================================================== *)

  fun count_strings_in_list (strs: string list) (init_counter: (string * int) list) =
      let
	fun update_counter str [] = [(str, 1)]
	  | update_counter str ((s,c)::xs) =
	    if str = s then ((s, c+1))::xs
	    else (s,c) :: update_counter str xs;

	fun counting [] counter = counter
	  | counting (s::ss) counter =
	    counting ss (update_counter s counter);
      in
	counting strs init_counter
      end;

end

end
