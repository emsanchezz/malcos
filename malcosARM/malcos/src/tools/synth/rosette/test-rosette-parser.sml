open HolKernel Parse boolLib bossLib;

open bir_rosetteLib;

val _ = Parse.current_backend := PPBackEnd.vt100_terminal;
val _ = Globals.show_types := false;

val _ = print "Parsing test cases\n";

val default_mem = bir_expSyntax.mk_BExp_MemConst (“Bit64”, “Bit8”,  mk_var ("MEM",Type`:num |-> num`));

val rosette_exp_testcases = [
("(define myexpr (BEXP (BExp_Den (BVar (REG R10)))))",
 ``BExp_Den (BVar "R10" (BType_Imm Bit64))``)

,("(define myexpr (BEXP (BExp_Const (bv #x0000000000000010 8))))",
  ``BExp_Const (Imm8 16w)``)

,("(define myexpr (BEXP (BExp_Const (bv 1 8))))",
  ``BExp_Const (Imm8 1w)``)

,("(define myexpr (BEXP (BExp_BinExp BIExp_Plus (BExp_Const (bv #x0000000000000008 64)) (BExp_Den (BVar (REG R27))))))",
  ``BExp_BinExp BIExp_Plus (BExp_Const (Imm64 8w)) (BExp_Den (BVar "R27" (BType_Imm Bit64)))``)

,("(define myexpr (BEXP (BExp_IfThenElse (BExp_Cast BIExp_UnsignedCast (BExp_Den (BVar (REG R31))) Bit1) (BExp_Const (bv 1 64)) (BExp_Const (bv 0 64)))))",
  ``BExp_IfThenElse (BExp_Cast BIExp_UnsignedCast (BExp_Den (BVar "R31" (BType_Imm Bit64))) Bit1) (BExp_Const (Imm64 1w)) (BExp_Const (Imm64 0w))``)

,("(define myexpr (BEXP (BExp_BinPred BIExp_Equal (BExp_Const (bv #x000000000000000a 32)) (BExp_BinExp BIExp_Plus (BExp_Const (bv #x0000000000000008 32)) (BExp_Const (bv #x00000000000000ff 32))))))",
  ``BExp_BinPred BIExp_Equal (BExp_Const (Imm32 10w))
    (BExp_BinExp BIExp_Plus (BExp_Const (Imm32 8w)) (BExp_Const (Imm32 255w)))``)

,("(define myexpr (BEXP (BExp_BinPred BIExp_SignedLessThan (BExp_BinExp BIExp_Mult (BExp_Const (bv #x0000000000000001 16)) (BExp_Const (bv #x0000000000000013 16))) (BExp_BinExp BIExp_Minus (BExp_Const (bv #x0000000000000016 16)) (BExp_Const (bv #x0000000000000000 16))))))",
  ``BExp_BinPred BIExp_SignedLessThan
    (BExp_BinExp BIExp_Mult (BExp_Const (Imm16 1w)) (BExp_Const (Imm16 19w)))
    (BExp_BinExp BIExp_Minus (BExp_Const (Imm16 22w)) (BExp_Const (Imm16 0w)))``)

,("(define myexpr (BEXP (BExp_Load (BExp_Den (BVar MEM)) (BExp_Const (bv #x3000000000000008 64)) BEnd_LittleEndian Bit64)))",
  ``BExp_Load ^default_mem (BExp_Const (Imm64 3458764513820540936w)) BEnd_LittleEndian Bit64``)

,("(define myexpr (BEXP (BExp_UnaryExp BIExp_Not (BExp_Const (bv #x000000000000000b 8)))))",
  ``BExp_UnaryExp BIExp_Not (BExp_Const (Imm8 11w))``)

,("(define myexpr (BEXP (BExp_Cast BIExp_SignedCast (BExp_Den (BVar (REG R1))) Bit16)))",
  ``BExp_Cast BIExp_SignedCast (BExp_Den (BVar "R1" (BType_Imm Bit64))) Bit16``)

,("(define myexpr (BEXP (BExp_BinPred BIExp_Equal (BExp_BinExp BIExp_LeftShift (BExp_Const (bv #x0000000000000020 32)) (BExp_Load (BExp_Den (BVar MEM)) (BExp_Const (bv #x0000000000000000 32)) BEnd_LittleEndian Bit64)) (BExp_BinExp BIExp_SignedRightShift (BExp_Load (BExp_Den (BVar MEM)) (BExp_Const (bv #x0000000000000050 64)) BEnd_LittleEndian Bit64) (BExp_Const (bv #x0000000000000008 32))))))",
  ``BExp_BinPred BIExp_Equal
    (BExp_BinExp BIExp_LeftShift
		 (BExp_Const (Imm32 32w))
		 (BExp_Load ^default_mem (BExp_Const (Imm32 0w)) BEnd_LittleEndian Bit64))
    (BExp_BinExp BIExp_SignedRightShift
		 (BExp_Load ^default_mem (BExp_Const (Imm64 80w)) BEnd_LittleEndian Bit64)
		 (BExp_Const (Imm32 8w)))``)

,("(define myexpr (BEXP (BExp_IfThenElse (BExp_IfThenElse (BExp_Const (bv #x0000000000000008 64)) (BExp_Const (bv #xffffffffffffffff 64)) (BExp_Const (bv #x0000000000000008 64))) (BExp_BinExp BIExp_Mod (BExp_Const (bv #x0000000000000008 64)) (BExp_Const (bv 256 64))) (BExp_Load (BExp_Den (BVar MEM)) (BExp_BinExp BIExp_And (BExp_Den (BVar (REG R2))) (BExp_Const (bv #x0000000000000000 64))) BEnd_LittleEndian Bit64))))",
  ``BExp_IfThenElse
    (BExp_IfThenElse (BExp_Const (Imm64 8w)) (BExp_Const (Imm64 0xFFFFFFFFFFFFFFFFw))
		     (BExp_Const (Imm64 8w)))
    (BExp_BinExp BIExp_Mod (BExp_Const (Imm64 8w)) (BExp_Const (Imm64 256w)))
    (BExp_Load ^default_mem (BExp_BinExp BIExp_And (BExp_Den (BVar "R2" (BType_Imm Bit64))) (BExp_Const (Imm64 0w))) BEnd_LittleEndian Bit64)``)

,("(define myexpr (BEXP (BExp_Den (BVar (REG ProcState_Z)))))",
 ``BExp_Cast BIExp_UnsignedCast (BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1))) Bit64``)

(*
  ,("<...>",
    ``T``)
*)
];

val _ = print "Running and checking test cases\n";

val bprog = SOME ``BirProgram []``;
val addr = SOME ``Imm64 0x400000w``;
val regs = NONE;
val pos = ref (NONE: int option);

val fail_ref = ref false;
val num_success = ref 0;
val _ = List.map (fn (rosetteexp, expectedterm) =>
  let
    val (res_typ_o, res_bexpr) = bir_rosetteLib.parse_rosette_exp rosetteexp bprog addr pos regs;
    val _ = if identical res_bexpr expectedterm then (num_success := (!num_success + 1)) else (
            fail_ref := true;
            print ("--------------------------------------\n");
            print ("+++ test input: \n");
            PolyML.print rosetteexp;
            print ("+++ have as result: \n");
            print_term res_bexpr;
            print ("+++ expecting: \n");
            print_term expectedterm;
            print ("\n\n"));
  in () end) rosette_exp_testcases;

val _ = print ("\n\n" ^ "number of successful test cases: " ^ (Int.toString (!num_success)) ^ "\n\n");

val _ = if not(!fail_ref) then () else
        raise Fail "some test case(s) failed";
