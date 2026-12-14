signature armv8_ldst_genLib =
sig
    include qc_genLib;

    datatype Index = PreIndex | PostIndex
    type extend = string * int;
    datatype Offset =
	 OffImm of int * Index option |
	 OffReg of string * extend option
    datatype Operand =
	 Imm of int
       | Reg of string
       | MemAddr of string * Offset option

    datatype ArmLdStInstruction =
         LoadP    of Operand * Operand * Operand   (* Load pair of registers *)
       | LoadPSW  of Operand * Operand * Operand   (* Load pair of registers signed word *)
       | Load     of Operand * Operand             (* Load register *)
       | LoadB    of Operand * Operand             (* Load register byte *)
       | LoadH    of Operand * Operand             (* Load register halfword *)
       | LoadSB   of Operand * Operand             (* Load register signed byte *)
       | LoadSH   of Operand * Operand             (* Load register signed halfword *)
       | LoadSW   of Operand * Operand             (* Load register signed word *)
       | LoadT    of Operand * Operand             (* Load register (unprivileged) *)
       | LoadTB   of Operand * Operand             (* Load register byte (unprivileged) *)
       | LoadTH   of Operand * Operand             (* Load register halfword (unprivileged) *)
       | LoadTSB  of Operand * Operand             (* Load register signed byte (unprivileged) *)
       | LoadTSH  of Operand * Operand             (* Load register signed halfword (unprivileged) *)
       | LoadTSW  of Operand * Operand             (* Load register signed word (unprivileged) *)
       | LoadU    of Operand * Operand             (* Load register (unscaled) *)
       | LoadUB   of Operand * Operand             (* Load register byte (unscaled) *)
       | LoadUH   of Operand * Operand             (* Load register halfword (unscaled) *)
       | LoadUSB  of Operand * Operand             (* Load register signed byte (unscaled) *)
       | LoadUSH  of Operand * Operand             (* Load register signed halfword (unscaled) *)
       | LoadUSW  of Operand * Operand             (* Load register signed word (unscaled) *)
       | StoreP   of Operand * Operand * Operand   (* Store pair of registers *)
       | Store    of Operand * Operand             (* Store register *)
       | StoreB   of Operand * Operand             (* Store register byte *)
       | StoreH   of Operand * Operand             (* Store register halfword *)
       | StoreT   of Operand * Operand             (* Store register (unprivileged) *)
       | StoreTB  of Operand * Operand             (* Store register byte (unprivileged) *)
       | StoreTH  of Operand * Operand             (* Store register halfword (unprivileged) *)
       | StoreU   of Operand * Operand             (* Store register (unscaled) *)
       | StoreUB  of Operand * Operand             (* Store register byte (unscaled) *)
       | StoreUH  of Operand * Operand             (* Store register halfword (unscaled) *)

    val prog_gen_a_la_qc : ArmLdStInstruction list Gen -> int -> string list;
    val prog_gen_a_la_qc_noresize : ArmLdStInstruction list Gen -> int -> string list;

    val arb_program_ldst : ArmLdStInstruction list Gen;

end

