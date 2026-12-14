structure bir_instr_dataLib =
struct

local
  open HolKernel Parse bossLib;;

  (* error handling *)
  val libname  = "bir_instr_dataLib"
  val ERR      = Feedback.mk_HOL_ERR libname
  val wrap_exn = Feedback.wrap_exn libname

  open bir_programSyntax;
  open listSyntax;
  open bir_disasmLib;
  open bir_instr_typeLib;

in

fun extract_instr_data_from_bir_blocks blocks =
    let
	fun extract_instr_data bb =
	    let
		val (bbl,_,_) = dest_bir_block bb;

		val addr = extract_addr_num bbl;
		val asm  = extract_assembly_from_bir_label bbl;
		val typ  = instr_type_of_bir_block_ bb;

	    in
		(addr, asm, typ, NONE)
	    end;
    in
	List.map extract_instr_data blocks
    end;

fun extract_instr_data_from_disasm_instrs blocks disasm_instrs =
    let
	val _ =
	    if length blocks = length disasm_instrs then ()
	    else
		raise ERR "extract_instr_data_from_disasm_instrs"
			  "block and disasm instruction count mismatch";

	fun extract_instr_data (bb, i as (disasm_instr { address = a, ... })) =
	    let
		val (bbl,_,_) = dest_bir_block bb;

		val addr = extract_addr_num bbl;

		val _ = if addr = a then () else
			raise ERR "extract_instr_data_from_disasm_instrs::extract_instr_data"
				  "block address mismatch";

		val asm = extract_assembly_from_bir_label bbl;
		val typ = instr_type_of_disasm_instr i;

	    in
		(addr, asm, typ, SOME i)
	    end;
    in
	ListPair.mapEq extract_instr_data (blocks, disasm_instrs)
    end;

fun instr_data_to_json instr_data =
    let
	fun instr_data_json (addr,asm,typ,i_o) =
	    Json.OBJECT ([
	    ("address", Json.NUMBER addr),
	    ("asm",     Json.STRING asm),
	    ("type",    Json.STRING typ)
	    ]
	    @ (case i_o of
		   NONE => []
		 | SOME i => [("disasm", disasm_instr_to_json i)]
	      ));
    in
	Json.ARRAY (List.map instr_data_json instr_data)
    end;

fun strip_final_halt_block blocks =
    let
        fun is_halt_block bb =
	    let val (_,_,bbes) = dest_bir_block bb;
	    in is_BStmt_Halt bbes
	    end;
    in
        case rev blocks of
            [] => []
          | bb :: rest =>
            if is_halt_block bb then rev rest else blocks
    end;

fun gen_instr_data_json bprog disasm_instrs use_com =
    let
	val (blocks,_) = (dest_list o dest_BirProgram) bprog;

	val blocks = strip_final_halt_block blocks;

	val instr_data =
	    if use_com then
		case disasm_instrs of
		    SOME d => extract_instr_data_from_disasm_instrs blocks d
		  | NONE => raise ERR "gen_instr_data_json" "disasm instructions not available"
	    else
		extract_instr_data_from_bir_blocks blocks;

	val instr_data_json = instr_data_to_json instr_data;
    in
	instr_data_json
    end


end

end
