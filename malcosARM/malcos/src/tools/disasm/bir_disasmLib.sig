signature bir_disasmLib =
sig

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

  val op_type_toString   : op_type   -> string;
  val op_access_toString : op_access -> string;

  val disasm_instr_to_json  : disasm_instr      -> Json.json;
  val disasm_instrs_to_json : disasm_instr list -> Json.json;

  val bir_arm_operand_value : op_value -> Abbrev.term;

  val disassemble : string -> string -> disasm_instr list;

end
