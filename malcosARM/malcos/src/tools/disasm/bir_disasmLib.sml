structure bir_disasmLib =
struct

local
  open HolKernel Parse boolLib bossLib;
  open Json;

  open bslSyntax;
  open bir_valuesSyntax;

  (* error handling *)
  val libname  = "bir_disasmLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname


in

datatype op_type   = Reg | Imm | Mem;
datatype op_access = Invalid | Read | Write | Read_Write;
datatype op_value  =
    RegVal of string
  | ImmVal of Arbnum.num
  | MemVal of { base  : string,
		index : string option,
		disp  : Arbnum.num };

datatype operand =
    operand of {
	 op_type   : op_type,
	 op_access : op_access,
	 op_value  : op_value };

datatype disasm_instr =
    disasm_instr of {
         address  : Arbnum.num,
         instr_id : Arbnum.num,
         mnemonic : string,
         op_str   : string,
         operands : operand list };

val get_disasm_path =
    case Option.mapPartial (fn p => if p <> "" then SOME p else NONE)
                           (OS.Process.getEnv("HOLBA_DIR")) of
        NONE => raise ERR "get_disasm_path" "the environment variable HOLBA_DIR is not set"
      | SOME p => (p ^ "/src/tools/disasm/disasm_arm64.py");


fun exec_disasm binfilename outfile arch =
    bir_exec_wrapLib.get_exec_output (get_disasm_path ^ " " ^ binfilename ^ " " ^ outfile);

fun op_type_toString op_type =
    case op_type of
	Reg => "Reg"
      | Imm => "Imm"
      | Mem => "Mem"

fun op_access_toString op_access =
    case op_access of
	Read       => "Read"
      | Write      => "Write"
      | Read_Write => "Read_Write"
      | Invalid    => "Invalid"

fun bir_arm_parse_operand_reg op_reg =
    if op_reg = "sp" then
      bden (bvar "SP_EL0" (gen_mk_BType_Imm 64))
    else if op_reg = "fp" then
      bden (bvar "R29" (gen_mk_BType_Imm 64))
    else if op_reg = "lr" then
      bden (bvar "R30" (gen_mk_BType_Imm 64))
    else if op_reg = "xzr" orelse op_reg = "wzr" then
      bconstii 64 0
    else if String.isPrefix "x" op_reg orelse String.isPrefix "w" op_reg then
      let
	val reg_num = String.extract (op_reg, 1, NONE);
	val _ = if isSome (Int.fromString reg_num) then ()
		else raise ERR "bir_arm_parse_operand_reg" ("expected number in register: " ^ op_reg);
      in
	bden (bvar ("R" ^ reg_num) (gen_mk_BType_Imm 64))
      end
    else
      raise ERR "bir_arm_parse_operand_reg" ("unknown register: " ^ op_reg);

fun bir_arm_parse_operand_imm op_imm =
    bconstimm (bir_immSyntax.mk_Imm_of_num 64 op_imm);

fun bir_arm_parse_operand_mem { base, index, disp } =
    let
      val base_val = bir_arm_parse_operand_reg base;
      val addr =
	  case index of
	      NONE => base_val
	    | SOME reg_index => bplus (base_val, bir_arm_parse_operand_reg reg_index);
    in
      if disp = Arbnum.zero then addr
      else bplus (addr, bconstimm (bir_immSyntax.mk_Imm_of_num 64 disp))
    end;

fun bir_arm_operand_value op_value =
    case op_value of
	RegVal r => bir_arm_parse_operand_reg r
      | ImmVal n => bir_arm_parse_operand_imm n
      | MemVal m => bir_arm_parse_operand_mem m;


fun op_type_to_json op_type =
    Json.NUMBER (Arbnum.fromInt
	(case op_type of
	     Reg => 1
	   | Imm => 2
	   | Mem => 3));

fun op_access_to_json op_access =
    Json.NUMBER (Arbnum.fromInt
	(case op_access of
	     Read       => 1
	   | Write      => 2
	   | Read_Write => 3
	   | Invalid    => 0));

fun op_value_to_json op_value =
    case op_value of
	RegVal r => ("reg", Json.STRING r)
      | ImmVal i => ("imm", Json.NUMBER i)
      | MemVal { base, index, disp } =>
	("mem", Json.OBJECT [
		("base", Json.STRING base),
		("index", case index of
			      NONE => Json.NULL
			    | SOME r => Json.STRING r),
		("disp", Json.NUMBER disp)
	]);

fun operand_to_json
	(operand {
	 op_type   = op_type,
	 op_access = op_access,
	 op_value  = op_value
	}) =
    Json.OBJECT [
    ("type",   op_type_to_json   op_type),
    ("access", op_access_to_json op_access),
    (          op_value_to_json  op_value)
    ];

fun disasm_instr_to_json
	(disasm_instr {
	 address  = addr,
	 instr_id = instr_id,
	 mnemonic = mnemonic,
	 op_str   = op_str,
	 operands = operands
	}) =
    Json.OBJECT [
    ("address",  Json.NUMBER addr),
    ("instr_id", Json.NUMBER instr_id),
    ("mnemonic", Json.STRING mnemonic),
    ("op_str",   Json.STRING op_str),
    ("operands", Json.ARRAY (List.map operand_to_json operands))
    ];

fun disasm_instrs_to_json disasm_instrs =
    Json.ARRAY (List.map disasm_instr_to_json disasm_instrs);

fun parse_operand_reg op_reg =
    case op_reg of
	Json.STRING r => RegVal r
      | _ => raise ERR "parse_operand_reg" "register opernad parsing error";

fun parse_operand_imm op_imm =
    case op_imm of
	Json.NUMBER i => ImmVal i
      | _ => raise ERR "parse_operand_imm" "immediate opernad parsing error";

fun parse_operand_mem op_mem =
    case op_mem of
	Json.OBJECT [("base",  Json.STRING base),
                     ("index", index_json),
                     ("disp",  Json.NUMBER disp)] =>
	let
	    val index =
		case index_json of
		    Json.NULL     => NONE
		  | Json.STRING r => SOME r
		  | _ => raise ERR "parse_operand_mem" "memory index parsing error"
	in
	    MemVal { base  = base,
		     index = index,
		     disp  = disp }
	end
      | _ => raise ERR "parse_operand_imm" "immediate opernad parsing error";

fun parse_operand_value op_value =
    case op_value of
	("reg", op_reg) => parse_operand_reg op_reg
      | ("imm", op_imm) => parse_operand_imm op_imm
      | ("mem", op_mem) => parse_operand_mem op_mem
      | _ => raise ERR "parse_operand_value" "opernad parsing error";

fun parse_op_type op_type =
    case op_type of
	1 => Reg
      | 2 => Imm
      | 3 => Mem
      | _ => raise ERR "parse_op_type" ("unknown type " ^ Int.toString op_type);

fun parse_op_access op_access =
    case op_access of
	1 => Read
      | 2 => Write
      | 3 => Read_Write
      | 0 => Invalid
      | _ => raise ERR "parse_op_access" ("unknown access " ^ Int.toString op_access);

fun parse_operand oper =
    case oper of
	Json.OBJECT [("type", Json.NUMBER op_type),
		     ("access", Json.NUMBER op_access),
		     op_value] =>
	operand { op_type   = parse_op_type (Arbnum.toInt op_type),
		  op_access = parse_op_access (Arbnum.toInt op_access),
		  op_value  = parse_operand_value op_value }
      | _ => raise ERR "parse_operand" "unexpected JSON format";

fun parse_disasm_instr dinstr =
    case dinstr of
	Json.OBJECT [("address",  Json.NUMBER addr),
		     ("instr_id", Json.NUMBER instr_id),
		     ("mnemonic", Json.STRING mnemonic),
		     ("op_str",   Json.STRING op_str),
		     ("operands", Json.ARRAY operands)] =>
	disasm_instr
	    { address  = addr,
	      instr_id = instr_id,
	      mnemonic = mnemonic,
	      op_str   = op_str,
	      operands = List.map parse_operand operands }
      | _ => raise ERR "parse_disasm_instr" "unexpected JSON format";

fun parse_disasm_instrs disasm_instrs =
    case disasm_instrs of
	Json.ARRAY xs => List.map parse_disasm_instr xs
      | _ => raise ERR "parse_disasm_instrs" "unexpected JSON format";

fun parse_json_output disasm_json =
    case Json.parse disasm_json of
	Json.OK j => parse_disasm_instrs j
      | Json.ERROR e => raise ERR "parse_json_output" ("JSON parsing error: " ^ e);

fun disassemble binfilename arch =
    let
      val _ = if arch = "arm8" then ()
	      else raise ERR "disassemble" ("Unsupported architecture: " ^ arch);

      (* Note: binfilename should be in tempdir *)
      val outfile = binfilename ^ ".disasm.json";
      val _ = exec_disasm binfilename outfile arch;
      val disasm_json = bir_fileLib.read_from_file outfile;
      val disasm_out = parse_json_output disasm_json;
    in
      disasm_out
    end;

end
    
end
