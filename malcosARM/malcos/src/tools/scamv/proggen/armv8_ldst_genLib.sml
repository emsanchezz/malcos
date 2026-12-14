structure armv8_ldst_genLib : armv8_ldst_genLib =
struct

open HolKernel boolLib liteLib simpLib Parse bossLib;

open qc_genLib;
infix 5 <$>;
infix 5 >>=;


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

(* pp *)
local
fun pp_operand (Imm n) = "#0x" ^ Int.fmt StringCvt.HEX n
  | pp_operand (Reg str) = str
  | pp_operand (MemAddr (base, NONE)) =
    "[" ^ base ^ "]"
  | pp_operand (MemAddr (base, SOME (OffImm (imm, NONE)))) =
    "[" ^ base ^ ", #" ^ Int.toString imm ^ "]"
  | pp_operand (MemAddr (base, SOME (OffImm (imm, SOME PreIndex)))) =
    "[" ^ base ^ ", #" ^ Int.toString imm ^ "]!"
  | pp_operand (MemAddr (base, SOME (OffImm (imm, SOME PostIndex)))) =
    "[" ^ base ^ "]" ^ ", #" ^ Int.toString imm
  | pp_operand (MemAddr (base, SOME (OffReg (reg, NONE)))) =
    "[" ^ base ^ ", " ^ reg ^ "]"
  | pp_operand (MemAddr (base, SOME (OffReg (reg, SOME (extend, amount))))) =
    "[" ^ base ^ ", " ^ reg ^ ", " ^ extend ^ " #" ^ Int.toString amount ^ "]"

fun pp_opcode (LoadP _)   = "ldp"
  | pp_opcode (LoadPSW _) = "ldpsw"
  | pp_opcode (Load _)    = "ldr"
  | pp_opcode (LoadB _)   = "ldrb"
  | pp_opcode (LoadH _)   = "ldrh"
  | pp_opcode (LoadSB _)  = "ldrsb"
  | pp_opcode (LoadSH _)  = "ldrsh"
  | pp_opcode (LoadSW _)  = "ldrsw"
  | pp_opcode (LoadT _)   = "ldtr"
  | pp_opcode (LoadTB _)  = "ldtrb"
  | pp_opcode (LoadTH _)  = "ldtrh"
  | pp_opcode (LoadTSB _) = "ldtrsb"
  | pp_opcode (LoadTSH _) = "ldtrsh"
  | pp_opcode (LoadTSW _) = "ldtrsw"
  | pp_opcode (LoadU _)   = "ldur"
  | pp_opcode (LoadUB _)  = "ldurb"
  | pp_opcode (LoadUH _)  = "ldurh"
  | pp_opcode (LoadUSB _) = "ldursb"
  | pp_opcode (LoadUSH _) = "ldursh"
  | pp_opcode (LoadUSW _) = "ldursw"
  | pp_opcode (StoreP _)  = "stp"
  | pp_opcode (Store _)   = "str"
  | pp_opcode (StoreB _)  = "strb"
  | pp_opcode (StoreH _)  = "strh"
  | pp_opcode (StoreT _)  = "sttr"
  | pp_opcode (StoreTB _) = "sttrb"
  | pp_opcode (StoreTH _) = "sttrh"
  | pp_opcode (StoreU _)  = "stur"
  | pp_opcode (StoreUB _) = "sturb"
  | pp_opcode (StoreUH _) = "sturh"

fun pp_instr instr =
    case instr of
        LoadP   (target1, target2, source) =>
        pp_opcode instr ^ " " ^ pp_operand target1 ^ ", " ^ pp_operand target2 ^ ", " ^ pp_operand source
      | LoadPSW (target1, target2, source) =>
        pp_opcode instr ^ " " ^ pp_operand target1 ^ ", " ^ pp_operand target2 ^ ", " ^ pp_operand source
      | Load    (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadB   (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadH   (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadSB  (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadSH  (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadSW  (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadT   (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadTB  (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadTH  (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadTSB (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadTSH (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadTSW (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadU   (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadUB  (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadUH  (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadUSB (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadUSH (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | LoadUSW (target, source) =>
        pp_opcode instr ^ " " ^ pp_operand target ^ ", " ^ pp_operand source
      | StoreP  (source1, source2, target) =>
        pp_opcode instr ^ " " ^ pp_operand source1 ^ ", " ^ pp_operand source2 ^ ", " ^ pp_operand target
      | Store   (source, target) =>
        pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target
      | StoreB  (source, target) =>
        pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target
      | StoreH  (source, target) =>
        pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target
      | StoreT  (source, target) =>
        pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target
      | StoreTB (source, target) =>
        pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target
      | StoreTH (source, target) =>
        pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target
      | StoreU  (source, target) =>
	pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target
      | StoreUB (source, target) =>
	pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target
      | StoreUH (source, target) =>
        pp_opcode instr ^ " " ^ pp_operand source ^ ", " ^ pp_operand target

in
fun pp_program is = List.map pp_instr is;
end



val arb_armv8_regname32 =
  let
    fun regs n = List.tabulate (n, fn x => "w" ^ (Int.toString x))
  in
    elements (regs 30)
  end;

val arb_armv8_regname64 =
  let
    fun regs n = List.tabulate (n, fn x => "x" ^ (Int.toString x))
  in
    elements (regs 30)
  end;

val arb_reg32 = Reg <$> arb_armv8_regname32;
val arb_reg64 = Reg <$> arb_armv8_regname64;
val arb_reg   = oneof [arb_reg32, arb_reg64];

val arb_index  = elements [PreIndex, PostIndex];
val arb_simm   = OffImm <$> two (choose       (~256, 255)) (arb_option arb_index);
val arb_pimm_b = OffImm <$> two (choose       (0, 4095)) (arb_option arb_index);
val arb_pimm_h = OffImm <$> two (chooseMult 2 (0, 8190)) (arb_option arb_index);
val arb_pimm32 = OffImm <$> two (chooseMult 4 (0, 16380)) (arb_option arb_index);
val arb_pimm64 = OffImm <$> two (chooseMult 8 (0, 32760)) (arb_option arb_index);
val arb_offimm = oneof [arb_pimm64, arb_pimm32, arb_pimm_h, arb_pimm_b];

val arb_extend = elements ["uxtw", "lsl", "sxtw", "sxtx"];
val arb_amount = elements [0,1,2,3];

val arb_offreg32 = OffReg <$> two arb_armv8_regname32 (SOME <$> (two arb_extend arb_amount));
val arb_offreg64 = OffReg <$> two arb_armv8_regname64 (arb_option (two arb_extend arb_amount));
val arb_offreg   = oneof [arb_offreg32, arb_offreg64];

val arb_offset = oneof [arb_offimm, arb_offreg];

val arb_offreg64_no_extend = OffReg <$> two arb_armv8_regname64 (return NONE);
val arb_offreg_no_extend  = arb_offreg64_no_extend;
val arb_offset_no_extend = oneof [arb_offimm, arb_offreg_no_extend];

val arb_memaddr = MemAddr <$> two arb_armv8_regname64 (arb_option arb_offset_no_extend);

val arb_imm_noindex = OffImm <$> two (choose (0, 255)) (return NONE);
val arb_memaddr_offsimm_noindex = MemAddr <$> two arb_armv8_regname64 (arb_option arb_imm_noindex);

val arb_reg_pair = oneof [(two arb_reg32 arb_reg32), (two arb_reg64 arb_reg64)] >>=
		     (fn (r1, r2) => arb_memaddr >>= (fn mem => return (r1, r2, mem)));

val arb_loadp   = LoadP   <$> (arb_reg_pair);
val arb_loadpsw = LoadPSW <$> (three arb_reg64 arb_reg64 arb_memaddr);
val arb_load    = Load    <$> (two   arb_reg             arb_memaddr);
val arb_loadb   = LoadB   <$> (two   arb_reg32           arb_memaddr);
val arb_loadh   = LoadH   <$> (two   arb_reg32           arb_memaddr);
val arb_loadsb  = LoadSB  <$> (two   arb_reg             arb_memaddr);
val arb_loadsh  = LoadSH  <$> (two   arb_reg             arb_memaddr);
val arb_loadsw  = LoadSW  <$> (two   arb_reg64           arb_memaddr);
val arb_loadt   = LoadT   <$> (two   arb_reg             arb_memaddr_offsimm_noindex);
val arb_loadtb  = LoadTB  <$> (two   arb_reg32           arb_memaddr_offsimm_noindex);
val arb_loadth  = LoadTH  <$> (two   arb_reg32           arb_memaddr_offsimm_noindex);
val arb_loadtsb = LoadTSB <$> (two   arb_reg             arb_memaddr_offsimm_noindex);
val arb_loadtsh = LoadTSH <$> (two   arb_reg             arb_memaddr_offsimm_noindex);
val arb_loadtsw = LoadTSW <$> (two   arb_reg64           arb_memaddr_offsimm_noindex);
val arb_loadu   = LoadU   <$> (two   arb_reg             arb_memaddr_offsimm_noindex);
val arb_loadub  = LoadUB  <$> (two   arb_reg32           arb_memaddr_offsimm_noindex);
val arb_loaduh  = LoadUH  <$> (two   arb_reg32           arb_memaddr_offsimm_noindex);
val arb_loadusb = LoadUSB <$> (two   arb_reg             arb_memaddr_offsimm_noindex);
val arb_loadush = LoadUSH <$> (two   arb_reg             arb_memaddr_offsimm_noindex);
val arb_loadusw = LoadUSW <$> (two   arb_reg64           arb_memaddr_offsimm_noindex);
val arb_storep  = StoreP  <$> (arb_reg_pair);
val arb_store   = Store   <$> (two   arb_reg             arb_memaddr);
val arb_storeb  = StoreB  <$> (two   arb_reg32           arb_memaddr);
val arb_storeh  = StoreH  <$> (two   arb_reg32           arb_memaddr);
val arb_storet  = StoreT  <$> (two   arb_reg             arb_memaddr_offsimm_noindex);
val arb_storetb = StoreTB <$> (two   arb_reg32           arb_memaddr_offsimm_noindex);
val arb_storeth = StoreTH <$> (two   arb_reg32           arb_memaddr_offsimm_noindex);
val arb_storeu  = StoreU  <$> (two   arb_reg             arb_memaddr_offsimm_noindex);
val arb_storeub = StoreUB <$> (two   arb_reg32           arb_memaddr_offsimm_noindex);
val arb_storeuh = StoreUH <$> (two   arb_reg32           arb_memaddr_offsimm_noindex);


val load_gen = [arb_load
	      , arb_loadb
	      , arb_loadh
	      , arb_loadsb
	      , arb_loadsh
	      , arb_loadsw
	      , arb_loadt
	      , arb_loadtb
	      , arb_loadth
	      , arb_loadtsb
	      , arb_loadtsh
	      , arb_loadtsw
	      , arb_loadu
	      , arb_loadub
	      , arb_loaduh
	      , arb_loadusb
	      , arb_loadush
	      , arb_loadusw
	      , arb_loadp
	      , arb_loadpsw];

val store_gen = [arb_store
	       , arb_storeb
	       , arb_storeh
	       , arb_storet
	       , arb_storetb
	       , arb_storeth
	       , arb_storeu
	       , arb_storeub
	       , arb_storeuh
	       , arb_storep];

val ldst_gen = load_gen@store_gen;
val ldst_gen_ref = ref ([]: ArmLdStInstruction Gen list);

fun get_next_ldst_gen () =
  case !ldst_gen_ref of
      [] => (ldst_gen_ref := ldst_gen; get_next_ldst_gen ())
    | (x::_) => x;

fun update_next_ldst_gen () =
  case !ldst_gen_ref of
      [] => ldst_gen_ref := ldst_gen
    | (_::xs) => ldst_gen_ref := xs;

val arb_program_ldst =
  sized (fn n => choose (1,n)) >>= (fn n =>
    resize n (arb_list_of (get_next_ldst_gen ())));

(* ================================ *)
(* Note: shortcut to avoid fully encoding the complete instruction syntax *)
fun is_valid_arm8_instruction s =
  isSome (snd (arm8.EncodeARM s));

fun check_program p =
  List.all is_valid_arm8_instruction p;

(* ================================ *)
fun prog_gen_a_la_qc_gen do_resize gen n =
  let
    val g = bir_randLib.rand_gen_get ();
    val (p, _) = run_step n g (if do_resize then (resize n gen) else gen);
    val prog = pp_program p;
  in
    if check_program prog then
      (update_next_ldst_gen (); prog)
    else
      prog_gen_a_la_qc_gen do_resize gen n
  end;

val prog_gen_a_la_qc =
  prog_gen_a_la_qc_gen true;

val prog_gen_a_la_qc_noresize =
  prog_gen_a_la_qc_gen false;

end
