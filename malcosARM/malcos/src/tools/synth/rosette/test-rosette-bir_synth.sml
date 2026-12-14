open HolKernel Parse boolLib bossLib;

open bir_synthLib;
open bir_rosetteLib;

val _ = Parse.current_backend := PPBackEnd.vt100_terminal;
val _ = Globals.show_types := false;

val default_mem = bir_expSyntax.mk_BExp_MemConst (“Bit64”, “Bit8”,  mk_var ("MEM",Type`:num |-> num`));

val testcases_dir = "testcases";

val testcases = [
(("Test Case 1", testcases_dir ^ "/test1.rkt", testcases_dir ^ "/test1-out.txt"),
 SynthBIR (bir_synth
	       {addr = “Imm64 0x400014w”, expr =
		“BExp_BinExp BIExp_RightShift
                   (BExp_BinExp BIExp_Plus
                     (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                     (BExp_Den (BVar "R28" (BType_Imm Bit64))))
                   (BExp_Const (Imm64 8w))”, idx = Arbnum.fromInt 5, pos = 0}))

,(("Test Case 2", testcases_dir ^ "/test2.rkt", testcases_dir ^ "/test2-out.txt"),
  SynthException SynthUnsat)

,(("Test Case 3", testcases_dir ^ "/test3.rkt", testcases_dir ^ "/test3-out.txt"),
  SynthException SynthTimeout)

,(("Test Case 4", testcases_dir ^ "/test4.rkt", testcases_dir ^ "/test4-out.txt"),
  SynthException (SynthError (SOME "Exception: test-error: This is a manually raised exception.\n")))

,(("Test Case 5", testcases_dir ^ "/test5.rkt", testcases_dir ^ "/test5-out.txt"),
  SynthException (SynthError (SOME "Exception: [assert] /: undefined for 0\n")))
];

val _ = print "Running and checking test cases\n";


(*
add x29, x2, x25
and x29, x22, x18
add x8, x3, x6
cmp x4, x16
b.ne #0x4
str x0, [x28, x3]
nop
sub x12, x22, x0
and x25, x0, x14
and x17, x19, x22
ldr x10, [x11, x18]
*)

val bprog = “BirProgram
  [<|bb_label :=
       BL_Address_HC (Imm64 0x400000w) "8B19005D (add x29, x2, x25)";
     bb_statements :=
       [BStmt_Assign (BVar "R29" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R25" (BType_Imm Bit64)))
             (BExp_Den (BVar "R2" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400004w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400004w) "8A1202DD (and x29, x22, x18)";
     bb_statements :=
       [BStmt_Assign (BVar "R29" (BType_Imm Bit64))
          (BExp_BinExp BIExp_And (BExp_Den (BVar "R18" (BType_Imm Bit64)))
             (BExp_Den (BVar "R22" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400008w)))|>;
   <|bb_label := BL_Address_HC (Imm64 0x400008w) "8B060068 (add x8, x3, x6)";
     bb_statements :=
       [BStmt_Assign (BVar "R8" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
             (BExp_Den (BVar "R6" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40000Cw)))|>;
   <|bb_label := BL_Address_HC (Imm64 0x40000Cw) "EB10009F (cmp x4, x16)";
     bb_statements :=
       [BStmt_Assign (BVar "ProcState_C" BType_Bool)
          (BExp_nzcv_SUB_C (BExp_Den (BVar "R4" (BType_Imm Bit64)))
             (BExp_Den (BVar "R16" (BType_Imm Bit64))));
        BStmt_Assign (BVar "ProcState_N" BType_Bool)
          (BExp_nzcv_SUB_N Bit64 (BExp_Den (BVar "R4" (BType_Imm Bit64)))
             (BExp_Den (BVar "R16" (BType_Imm Bit64))));
        BStmt_Assign (BVar "ProcState_V" BType_Bool)
          (BExp_nzcv_SUB_V Bit64 (BExp_Den (BVar "R4" (BType_Imm Bit64)))
             (BExp_Den (BVar "R16" (BType_Imm Bit64))));
        BStmt_Assign (BVar "ProcState_Z" BType_Bool)
          (BExp_nzcv_SUB_Z (BExp_Den (BVar "R4" (BType_Imm Bit64)))
             (BExp_Den (BVar "R16" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400010w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400010w)
         "54000021 (b.ne 400014 <_stack+0x380014>  // b.any)";
     bb_statements := [];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400014w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400014w) "F8236B80 (str x0, [x28, x3])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 3
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                (BExp_Den (BVar "R28" (BType_Imm Bit64)))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194348
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                (BExp_Den (BVar "R28" (BType_Imm Bit64)))) 8);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                (BExp_Den (BVar "R28" (BType_Imm Bit64)))) BEnd_LittleEndian
             (BExp_Den (BVar "R0" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400018w)))|>;
   <|bb_label := BL_Address_HC (Imm64 0x400018w) "D503201F (nop)";
     bb_statements := [];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40001Cw)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x40001Cw) "CB0002CC (sub x12, x22, x0)";
     bb_statements :=
       [BStmt_Assign (BVar "R12" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Minus (BExp_Den (BVar "R22" (BType_Imm Bit64)))
             (BExp_Den (BVar "R0" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400020w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400020w) "8A0E0019 (and x25, x0, x14)";
     bb_statements :=
       [BStmt_Assign (BVar "R25" (BType_Imm Bit64))
          (BExp_BinExp BIExp_And (BExp_Den (BVar "R0" (BType_Imm Bit64)))
             (BExp_Den (BVar "R14" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400024w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400024w) "8A160271 (and x17, x19, x22)";
     bb_statements :=
       [BStmt_Assign (BVar "R17" (BType_Imm Bit64))
          (BExp_BinExp BIExp_And (BExp_Den (BVar "R19" (BType_Imm Bit64)))
             (BExp_Den (BVar "R22" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400028w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400028w) "F872696A (ldr x10, [x11, x18])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 3
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                (BExp_Den (BVar "R18" (BType_Imm Bit64)))));
        BStmt_Assign (BVar "R10" (BType_Imm Bit64))
          (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                (BExp_Den (BVar "R18" (BType_Imm Bit64)))) BEnd_LittleEndian
             Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40002Cw)))|>;
   <|bb_label := BL_Address (Imm64 0x40002Cw); bb_statements := [];
     bb_last_statement := BStmt_Halt (BExp_Const (Imm32 0x400000w))|>]”;


val bprog_w_obs = “BirProgram
      [<|bb_label := BL_Address (Imm64 0x400000w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400000w)] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R29" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R25" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R2" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R2" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R29" (BType_Imm Bit64))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R2" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400004w)))|>;
       <|bb_label := BL_Address (Imm64 0x400004w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400004w)] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R29" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R18" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R22" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R18" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R22" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R29" (BType_Imm Bit64))
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R18" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R22" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400008w)))|>;
       <|bb_label := BL_Address (Imm64 0x400008w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400008w)] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R8" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R3" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R6" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R6" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R8" (BType_Imm Bit64))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R6" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40000Cw)))|>;
       <|bb_label := BL_Address (Imm64 0x40000Cw);
         bb_statements :=
           [BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_C" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_N" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_V" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R4" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R16" (BType_Imm Bit64))] HD;
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x40000Cw)] HD;
            BStmt_Assign (BVar "ProcState_C" (BType_Imm Bit1))
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Den (BVar "R16" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R4" (BType_Imm Bit64))));
            BStmt_Assign (BVar "ProcState_N" (BType_Imm Bit1))
              (BExp_BinPred BIExp_SignedLessThan
                 (BExp_BinExp BIExp_Minus
                    (BExp_Den (BVar "R4" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R16" (BType_Imm Bit64))))
                 (BExp_Const (Imm64 0w)));
            BStmt_Assign (BVar "ProcState_V" (BType_Imm Bit1))
              (BExp_BinPred BIExp_Equal
                 (BExp_BinPred BIExp_SignedLessThan
                    (BExp_BinExp BIExp_Minus
                       (BExp_Den (BVar "R4" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R16" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0w)))
                 (BExp_BinPred BIExp_SignedLessOrEqual
                    (BExp_Den (BVar "R16" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R4" (BType_Imm Bit64)))));
            BStmt_Assign (BVar "ProcState_Z" (BType_Imm Bit1))
              (BExp_BinPred BIExp_Equal
                 (BExp_Den (BVar "R4" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R16" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400010w)))|>;
       <|bb_label := BL_Address (Imm64 0x400010w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400010w)] HD];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400014w)))|>;
       <|bb_label := BL_Address (Imm64 0x400014w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400014w)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R28" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R28" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0xFFFFFFFFFFFFFFF7w)))
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Or
                       (BExp_BinPred BIExp_LessThan
                          (BExp_Const (Imm64 0x400000w))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                             (BExp_Den (BVar "R28" (BType_Imm Bit64)))))
                       (BExp_BinPred BIExp_LessOrEqual
                          (BExp_BinExp BIExp_Plus (BExp_Const (Imm64 8w))
                             (BExp_BinExp BIExp_Plus
                                (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                                (BExp_Den (BVar "R28" (BType_Imm Bit64)))))
                          (BExp_Const (Imm64 0x400000w))))
                    (BExp_BinExp BIExp_Or
                       (BExp_BinPred BIExp_LessThan
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                             (BExp_Den (BVar "R28" (BType_Imm Bit64))))
                          (BExp_Const (Imm64 0x400000w)))
                       (BExp_BinPred BIExp_LessOrEqual
                          (BExp_Const (Imm64 0x40002Cw))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                             (BExp_Den (BVar "R28" (BType_Imm Bit64))))))));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0x80200000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R28" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0x8022FFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_RightShift
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R28" (BType_Imm Bit64))))
                 (BExp_Const (Imm64 6w))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R0" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R28" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
              (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R28" (BType_Imm Bit64))))
                 BEnd_LittleEndian (BExp_Den (BVar "R0" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400018w)))|>;
       <|bb_label := BL_Address (Imm64 0x400018w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400018w)] HD];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40001Cw)))|>;
       <|bb_label := BL_Address (Imm64 0x40001Cw);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x40001Cw)] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R12" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R22" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R0" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Minus
                 (BExp_Den (BVar "R22" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R0" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R12" (BType_Imm Bit64))
              (BExp_BinExp BIExp_Minus
                 (BExp_Den (BVar "R22" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R0" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400020w)))|>;
       <|bb_label := BL_Address (Imm64 0x400020w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400020w)] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R25" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R0" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R14" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_And (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R14" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R25" (BType_Imm Bit64))
              (BExp_BinExp BIExp_And (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R14" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400024w)))|>;
       <|bb_label := BL_Address (Imm64 0x400024w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400024w)] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R17" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R19" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R22" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R19" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R22" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R17" (BType_Imm Bit64))
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R19" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R22" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400028w)))|>;
       <|bb_label := BL_Address (Imm64 0x400028w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400028w)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R18" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0x80200000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R18" (BType_Imm Bit64)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R18" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0x8022FFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_RightShift
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R18" (BType_Imm Bit64))))
                 (BExp_Const (Imm64 6w))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R10" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R18" (BType_Imm Bit64)))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R18" (BType_Imm Bit64))))
                 BEnd_LittleEndian Bit64] HD;
            BStmt_Assign (BVar "R10" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R11" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R18" (BType_Imm Bit64))))
                 BEnd_LittleEndian Bit64)];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40002Cw)))|>;
       <|bb_label := BL_Address (Imm64 0x40002Cw);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x40002Cw)] HD];
         bb_last_statement := BStmt_Halt (BExp_Const (Imm32 0x400000w))|>]”;
(* val addr = SOME ``Imm64 0x400000w``; *)
val regs = NONE;
val disasm_instrs = NONE;
(* val pos = ref (NONE: int option); *)
val debug = false;

fun get_rosette_output enable_exec (name, filename, output) =
  if enable_exec
  then
    (print ("Execution of Rosette " ^ name ^ "\n");
     exec_rosette filename debug)
  else
    (print ("Recovery of Rosette " ^ name ^ "\n");
     bir_fileLib.read_from_file output);



val fail_ref = ref false;
val num_success = ref 0;
val enable_exec = OS.Process.isSuccess (OS.Process.system (racket_dir_fun () ^ " --version")) handle _ => false;
val do_test = enable_exec;

val _ = if do_test then
let
val _ = List.app (fn (testcase, expected_res) =>
  let
    val rosette_out_str = get_rosette_output enable_exec testcase;
    val ((res,_),_,_) = parse_rosette_result rosette_out_str bprog bprog_w_obs regs disasm_instrs debug;

    val _ = if synth_result_compare (res, expected_res) then (num_success := (!num_success + 1)) else (
            fail_ref := true;
            print ("--------------------------------------\n");
            print ("+++ test input: \n");
            PolyML.print testcase;
            print ("+++ have as result: \n");
            PolyML.print res;
            print ("+++ expecting: \n");
            PolyML.print expected_res;
            print ("\n\n"));
  in () end) testcases;

val _ = print ("\n\n" ^ "number of successful test cases: " ^ (Int.toString (!num_success)) ^ "\n\n");

val _ = if not(!fail_ref) then () else
        raise Fail "some test case(s) failed";
in () end
else ();
