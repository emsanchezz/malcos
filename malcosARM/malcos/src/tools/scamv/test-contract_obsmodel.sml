open HolKernel Parse boolLib bossLib;

open bir_synthLib;
open bir_scamv_synthLib;
open bir_contract_obsmodelLib;

val _ = Parse.current_backend := PPBackEnd.vt100_terminal;
val _ = Globals.show_types := false;

val default_mem = bir_expSyntax.mk_BExp_MemConst (“Bit64”, “Bit8”,  mk_var ("MEM",Type`:num |-> num`));



val contract_obs_model_str =
    [("load", "(define myexpr (BEXP (BExp_BinExp BIExp_RightShift (OPERAND 1) (BExp_Const (bv #x0000000000000006 64)))))"),
     ("store", "(define myexpr (BEXP (BExp_BinExp BIExp_RightShift (OPERAND 1) (BExp_Const (bv #x0000000000000006 64)))))"),
     ("load", "(define myexpr  (BEXP   (BExp_BinExp    BIExp_RightShift    (OPERAND 1)    (BExp_Const (bv #x0000000000000005 64)))))"),
     ("add", "(define myexpr  (BEXP   (BExp_BinExp    BIExp_RightShift    (OPERAND 1)    (BExp_Const (bv #x0000000000000005 64)))))"),
     ("load", "(define myexpr  (BEXP   (BExp_BinExp    BIExp_RightShift    (OPERAND 1)    (BExp_BinExp     BIExp_RightShift     (BExp_Const (bv #x7100000000005000 64))     (BExp_Const (bv #x000000000000003c 64))))))")];

val contract_obs_model_test =
    [ContractObs
     ("load",
      “BExp_BinExp BIExp_RightShift
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Const (Imm64 6w))”),
     ContractObs
     ("store",
      “BExp_BinExp BIExp_RightShift
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Const (Imm64 6w))”),
     ContractObs
     ("load",
      “BExp_BinExp BIExp_RightShift
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Const (Imm64 5w))”),
     ContractObs
     ("add",
      “BExp_BinExp BIExp_RightShift (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_Const (Imm64 5w))”),
     ContractObs
     ("load",
      “BExp_BinExp BIExp_RightShift
         (BExp_Den (BVar "OPERAND_1" (BType_Imm Bit64)))
         (BExp_BinExp BIExp_RightShift
            (BExp_Const (Imm64 0x7100000000005000w)) (BExp_Const (Imm64 60w)))”)]: contract_obs list;


val _ = print "Parsing test cases\n";

val contract_obs_model_parsed = bir_rosetteLib.parse_contract_obs_model contract_obs_model_str;
val contract_obs_model = List.map mk_contract_obs contract_obs_model_parsed;

val _ = print "Running and checking test cases\n";
val fail_ref = ref false;
val num_success = ref 0;

val testcases = if length contract_obs_model = length contract_obs_model_test then
	    zip contract_obs_model contract_obs_model_test
	else
	    raise Fail "the length of the result is not as expected";

val _ = List.app (fn (cor, cot) =>
  let
    val _ = if (contract_obs_eq_fun (cor, cot)) then
		(num_success := (!num_success + 1)) else (
            fail_ref := true;
            print ("--------------------------------------\n");
            print ("+++ result: \n");
            print ((fstc cor) ^ ",\n");
	    print_term (sndc cor);
            print ("+++ expecting: \n");
            print ((fstc cot) ^ ",\n");
	    print_term (sndc cot);
            print ("\n\n"));
  in () end) testcases;

val _ = print ("\n\n" ^ "number of successful test cases: " ^ (Int.toString (!num_success)) ^ "\n\n");

val _ = if not(!fail_ref) then () else
        raise Fail "some test case(s) failed";


(*
add x3, x1, x2
cmp x7, xzr
b.eq #0xc
ldr x5, [x4]
b #0x8
ldr x5, [x3]
str x25, [x6, x29]
*)
val bprog =
    “BirProgram
      [<|bb_label := BL_Address (Imm64 0x400000w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400000w)] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R3" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R1" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R2" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R2" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R3" (BType_Imm Bit64))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R2" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400004w)))|>;
       <|bb_label := BL_Address (Imm64 0x400004w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400004w)] HD;
            BStmt_Assign (BVar "ProcState_C" (BType_Imm Bit1))
              (BExp_Const (Imm1 1w));
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R7" (BType_Imm Bit64))] HD;
            BStmt_Assign (BVar "ProcState_N" (BType_Imm Bit1))
              (BExp_BinPred BIExp_SignedLessThan
                 (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 0w)));
            BStmt_Assign (BVar "ProcState_V" (BType_Imm Bit1))
              (BExp_Const (Imm1 0w));
            BStmt_Assign (BVar "ProcState_Z" (BType_Imm Bit1))
              (BExp_BinPred BIExp_Equal
                 (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 0w)))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400008w)))|>;
       <|bb_label := BL_Address (Imm64 0x400008w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400008w)] HD];
         bb_last_statement :=
           BStmt_CJmp (BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1)))
             (BLE_Label (BL_Address (Imm64 0x400014w)))
             (BLE_Label (BL_Address (Imm64 0x40000Cw)))|>;
       <|bb_label := BL_Address (Imm64 0x40000Cw);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x40000Cw)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_Den (BVar "R4" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0x80200000w))
                    (BExp_Den (BVar "R4" (BType_Imm Bit64))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_Den (BVar "R4" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 0x8022FFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R4" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R5" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R4" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R4" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit64] HD;
            BStmt_Assign (BVar "R5" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R4" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit64)];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400010w)))|>;
       <|bb_label := BL_Address (Imm64 0x400010w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400010w)] HD];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400018w)))|>;
       <|bb_label := BL_Address (Imm64 0x400014w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400014w)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0x80200000w))
                    (BExp_Den (BVar "R3" (BType_Imm Bit64))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 0x8022FFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R3" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R5" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R3" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R3" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit64] HD;
            BStmt_Assign (BVar "R5" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R3" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit64)];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400018w)))|>;
       <|bb_label := BL_Address (Imm64 0x400018w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400018w)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R6" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R6" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0xFFFFFFFFFFFFFFF7w)))
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Or
                       (BExp_BinPred BIExp_LessThan
                          (BExp_Const (Imm64 0x400000w))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                             (BExp_Den (BVar "R6" (BType_Imm Bit64)))))
                       (BExp_BinPred BIExp_LessOrEqual
                          (BExp_BinExp BIExp_Plus (BExp_Const (Imm64 8w))
                             (BExp_BinExp BIExp_Plus
                                (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                                (BExp_Den (BVar "R6" (BType_Imm Bit64)))))
                          (BExp_Const (Imm64 0x400000w))))
                    (BExp_BinExp BIExp_Or
                       (BExp_BinPred BIExp_LessThan
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                             (BExp_Den (BVar "R6" (BType_Imm Bit64))))
                          (BExp_Const (Imm64 0x400000w)))
                       (BExp_BinPred BIExp_LessOrEqual
                          (BExp_Const (Imm64 0x40001Cw))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                             (BExp_Den (BVar "R6" (BType_Imm Bit64))))))));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0x80200000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R6" (BType_Imm Bit64)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R6" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0x8022FFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R6" (BType_Imm Bit64)))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R25" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R6" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
              (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R6" (BType_Imm Bit64))))
                 BEnd_LittleEndian (BExp_Den (BVar "R25" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40001Cw)))|>;
       <|bb_label := BL_Address (Imm64 0x40001Cw);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x40001Cw)] HD];
         bb_last_statement := BStmt_Halt (BExp_Const (Imm32 0x400000w))|>]
:bir_val_t bir_program_t
”;


val _ = print "Parsing test cases\n";

val synth_testcases =
    [bir_synth
     {addr = “Imm64 0x400000w”, pos = 0, expr =
      “BExp_BinExp BIExp_RightShift (BExp_Den (BVar "R1" (BType_Imm Bit64)))
         (BExp_Const (Imm64 5w))”, idx = Arbnum.zero},
    bir_synth
     {addr = “Imm64 0x40000Cw”, pos = 0, expr =
      “BExp_BinExp BIExp_RightShift (BExp_Den (BVar "R4" (BType_Imm Bit64)))
         (BExp_Const (Imm64 6w))”, idx = Arbnum.zero},
    bir_synth
     {addr = “Imm64 0x40000Cw”, pos = 0, expr =
      “BExp_BinExp BIExp_RightShift (BExp_Den (BVar "R4" (BType_Imm Bit64)))
         (BExp_Const (Imm64 5w))”, idx = Arbnum.zero},
    bir_synth
     {addr = “Imm64 0x40000Cw”, pos = 0, expr =
      “BExp_BinExp BIExp_RightShift (BExp_Den (BVar "R4" (BType_Imm Bit64)))
         (BExp_BinExp BIExp_RightShift
            (BExp_Const (Imm64 0x7100000000005000w)) (BExp_Const (Imm64 60w)))”,
      idx = Arbnum.zero},
    bir_synth
     {addr = “Imm64 0x400014w”, pos = 0, expr =
      “BExp_BinExp BIExp_RightShift (BExp_Den (BVar "R3" (BType_Imm Bit64)))
         (BExp_Const (Imm64 6w))”, idx = Arbnum.zero},
    bir_synth
     {addr = “Imm64 0x400014w”, pos = 0, expr =
      “BExp_BinExp BIExp_RightShift (BExp_Den (BVar "R3" (BType_Imm Bit64)))
         (BExp_Const (Imm64 5w))”, idx = Arbnum.zero},
    bir_synth
     {addr = “Imm64 0x400014w”, pos = 0, expr =
      “BExp_BinExp BIExp_RightShift (BExp_Den (BVar "R3" (BType_Imm Bit64)))
         (BExp_BinExp BIExp_RightShift
            (BExp_Const (Imm64 0x7100000000005000w)) (BExp_Const (Imm64 60w)))”,
      idx = Arbnum.zero},
    bir_synth
     {addr = “Imm64 0x400018w”, pos = 0, expr =
      “BExp_BinExp BIExp_RightShift
         (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R29" (BType_Imm Bit64)))
            (BExp_Den (BVar "R6" (BType_Imm Bit64)))) (BExp_Const (Imm64 6w))”,
      idx = Arbnum.zero}]: term bir_synth list;



val _ = print "Running and checking test cases\n";
val fail_ref = ref false;
val num_success = ref 0;

val instr_types_test =
    [(``Imm64 0x400000w``, "add"),
     (``Imm64 0x400004w``, "cmp"),
     (``Imm64 0x400008w``, "null"),
     (``Imm64 0x40000Cw``, "load"),
     (``Imm64 0x400010w``, "null"),
     (``Imm64 0x400014w``, "load"),
     (``Imm64 0x400018w``, "store"),
     (``Imm64 0x40001Cw``, "null")];

val instr_types = bir_instr_typeLib.addr_instr_type_map_of_birprog bprog;

val _ = if length instr_types = length instr_types_test then
	    if List.all (fn ((a1,t1),(a2,t2)) => (identical a1 a2 andalso t1 = t2))
			(zip instr_types instr_types_test)
	    then ()
	    else raise Fail "error with some instruction types"
	else
	    raise Fail "the length of the result is not as expected";


val res = gen_bir_synth_from_contract bprog instr_types contract_obs_model;

val testcases = if length res = length synth_testcases then
		    zip res synth_testcases
		else
		    raise Fail "the length of the result is not as expected";

val _ = List.app (fn (bir_synth {expr = resterm, addr = resaddr, ...},
		      bir_synth {expr = expectedterm, addr = expectedaddr, ...}) =>
  let
    val _ = if (identical resterm expectedterm andalso identical resaddr expectedaddr) then
		(num_success := (!num_success + 1)) else (
            fail_ref := true;
            print ("--------------------------------------\n");
            print ("+++ result: \n");
            print_term resterm;
	    print ("+++ and: \n");
            print_term resaddr;
            print ("+++ expecting: \n");
            print_term expectedterm;
	    print ("+++ and: \n");
            print_term expectedaddr;
            print ("\n\n"));
  in () end) testcases;


val _ = print ("\n\n" ^ "number of successful test cases: " ^ (Int.toString (!num_success)) ^ "\n\n");

val _ = if not(!fail_ref) then () else
        raise Fail "some test case(s) failed";
