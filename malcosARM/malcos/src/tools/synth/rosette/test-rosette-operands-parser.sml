open HolKernel Parse boolLib bossLib;

open bir_rosetteLib;

val _ = Parse.current_backend := PPBackEnd.vt100_terminal;
val _ = Globals.show_types := false;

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
           [BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_C" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_N" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_V" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R7" (BType_Imm Bit64))] HD;
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400004w)] HD;
            BStmt_Assign (BVar "ProcState_C" (BType_Imm Bit1))
              (BExp_Const (Imm1 1w));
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

(*
(* ldp x29, x30, [sp], #128 *)
val bprog =
    “BirProgram
      [<|bb_label := BL_Address (Imm64 0x400000w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x40001Cw)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0x80230000w))
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 0x8023FFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))] HD;
            BStmt_Assign (BVar "R29" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 BEnd_LittleEndian Bit64);
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0x80230000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 8w))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 8w)))
                    (BExp_Const (Imm64 0x8023FFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 8w))] HD;
            BStmt_Assign (BVar "R30" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 8w))) BEnd_LittleEndian Bit64);
            BStmt_Assign (BVar "SP_EL0" (BType_Imm Bit64))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 128w)))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400004w)))|>]
:bir_val_t bir_program_t
”;

val rosette_exp_testcases = [
  ("(define myexpr (BEXP (OPERAND 0)))",
   ``BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 1)))",
   ``BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 BEnd_LittleEndian Bit64``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 2)))",
   ``BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 8w))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 3)))",
   ``BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 8w))) BEnd_LittleEndian Bit64``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 4)))",
   ``BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 6)))",
   ``BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 128w))``, ``Imm64 0x400000w``)
];

*)

val _ = print "Parsing test cases\n";

val default_mem = bir_expSyntax.mk_BExp_MemConst (“Bit64”, “Bit8”,  mk_var ("MEM",Type`:num |-> num`));

val rosette_exp_testcases = [
  ("(define myexpr (BEXP (OPERAND 0)))",
   ``BExp_Den (BVar "R3" (BType_Imm Bit64))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 1)))",
   ``BExp_Den (BVar "R1" (BType_Imm Bit64))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 2)))",
   ``BExp_Den (BVar "R2" (BType_Imm Bit64))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (BExp_BinExp BIExp_And (OPERAND 0) (BExp_Den (BVar (REG R2))))))",
   ``BExp_BinExp BIExp_And (BExp_Den (BVar "R3" (BType_Imm Bit64)))
      (BExp_Den (BVar "R2" (BType_Imm Bit64)))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (BExp_BinExp BIExp_LeftShift (BExp_Den (BVar (REG R2))) (OPERAND 2))))",
   ``BExp_BinExp BIExp_LeftShift (BExp_Den (BVar "R2" (BType_Imm Bit64)))
      (BExp_Den (BVar "R2" (BType_Imm Bit64)))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 0)))",
   ``BExp_Den (BVar "R5" (BType_Imm Bit64))``, ``Imm64 0x400014w``)

,("(define myexpr (BEXP (OPERAND 1)))",
   ``BExp_Den (BVar "R3" (BType_Imm Bit64))``, ``Imm64 0x400014w``)

,("(define myexpr (BEXP (OPERAND 1)))",
   ``BExp_Den (BVar "R4" (BType_Imm Bit64))``, ``Imm64 0x40000Cw``)

,("(define myexpr (BEXP (OPERAND 0)))",
   ``BExp_Den (BVar "ProcState_C" (BType_Imm Bit1))``, ``Imm64 0x400004w``)

,("(define myexpr (BEXP (OPERAND 1)))",
   ``BExp_Den (BVar "ProcState_N" (BType_Imm Bit1))``, ``Imm64 0x400004w``)

,("(define myexpr (BEXP (OPERAND 2)))",
   ``BExp_Den (BVar "ProcState_V" (BType_Imm Bit1))``, ``Imm64 0x400004w``)

,("(define myexpr (BEXP (OPERAND 3)))",
   ``BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1))``, ``Imm64 0x400004w``)

,("(define myexpr (BEXP (OPERAND 4)))",
   ``BExp_Den (BVar "R7" (BType_Imm Bit64))``, ``Imm64 0x400004w``)

,("(define myexpr (BEXP (OPERAND 1)))",
   ``BExp_BinExp BIExp_Plus
     (BExp_Den (BVar "R29" (BType_Imm Bit64)))
     (BExp_Den (BVar "R6" (BType_Imm Bit64)))``, ``Imm64 0x400018w``)

,("(define myexpr (BEXP (OPERAND 0)))",
   ``BExp_Den (BVar "R25" (BType_Imm Bit64))``, ``Imm64 0x400018w``)

,("(define myexpr (BEXP (BExp_BinExp BIExp_And (OPERAND 1) (BExp_Const (bv #x0000000000000001 64)))))",
   ``BExp_BinExp BIExp_And
     (BExp_BinExp BIExp_Plus
	(BExp_Den (BVar "R29" (BType_Imm Bit64)))
	(BExp_Den (BVar "R6" (BType_Imm Bit64))))
     (BExp_Const (Imm64 1w))``, ``Imm64 0x400018w``)

,("(define myexpr (BEXP (BExp_IfThenElse (BExp_BinPred BIExp_Equal (OPERAND 0) (BExp_Const (bv #x0000000000000000 64))) (BExp_Const (bv 1 64)) (BExp_Const (bv 0 64)))))",
   ``BExp_IfThenElse
     (BExp_BinPred BIExp_Equal
	(BExp_Den (BVar "R3" (BType_Imm Bit64)))
	(BExp_Const (Imm64 0w)))
     (BExp_Const (Imm64 1w)) (BExp_Const (Imm64 0w))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 3)))",
   ``BExp_BinExp BIExp_Plus
     (BExp_Den (BVar "R1" (BType_Imm Bit64)))
     (BExp_Den (BVar "R2" (BType_Imm Bit64)))``, ``Imm64 0x400000w``)

,("(define myexpr (BEXP (OPERAND 2)))",
   ``BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
     (BExp_Den (BVar "R4" (BType_Imm Bit64))) BEnd_LittleEndian Bit64``, ``Imm64 0x40000Cw``)

,("(define myexpr (BEXP (OPERAND 2)))",
   ``BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
     (BExp_Den (BVar "R3" (BType_Imm Bit64))) BEnd_LittleEndian Bit64``, ``Imm64 0x400014w``)

(*
  ,("<...>",
    ``T``)
*)
];

(*
cmp x1, #3
cmp x29, x19
*)
val bprog2 =
    “BirProgram
      [<|bb_label := BL_Address (Imm64 0x400008w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "TEST" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_C" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_N" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_V" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R1" (BType_Imm Bit64))] HD;
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400014w)] HD;
            BStmt_Assign (BVar "ProcState_C" (BType_Imm Bit1))
              (BExp_BinPred BIExp_LessOrEqual (BExp_Const (Imm64 3w))
                 (BExp_Den (BVar "R1" (BType_Imm Bit64))));
            BStmt_Assign (BVar "ProcState_N" (BType_Imm Bit1))
              (BExp_BinPred BIExp_SignedLessThan
                 (BExp_BinExp BIExp_Minus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 3w))) (BExp_Const (Imm64 0w)));
            BStmt_Assign (BVar "ProcState_V" (BType_Imm Bit1))
              (BExp_BinPred BIExp_Equal
                 (BExp_BinPred BIExp_SignedLessThan
                    (BExp_BinExp BIExp_Minus
                       (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 3w))) (BExp_Const (Imm64 0w)))
                 (BExp_BinPred BIExp_SignedLessOrEqual
                    (BExp_Const (Imm64 3w))
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))));
            BStmt_Assign (BVar "ProcState_Z" (BType_Imm Bit1))
              (BExp_BinPred BIExp_Equal
                 (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 3w)))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40000Cw)))|>;
       <|bb_label := BL_Address (Imm64 0x400014w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "TEST" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_C" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_N" (BType_Imm Bit1))] HD;
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "TEST" (BType_Imm Bit64))] HD;
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "TEST" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_V" (BType_Imm Bit1))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1))] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal (BExp_Const (Imm64 0w))
                 (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_Den (BVar "TEST" (BType_Imm Bit64)))
                 (BExp_Den (BVar "TEST" (BType_Imm Bit64))));
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R29" (BType_Imm Bit64))] HD;
            BStmt_Observe 2 (BExp_Const (Imm1 1w))
              [BExp_Den (BVar "R19" (BType_Imm Bit64))] HD;
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400014w)] HD;
            BStmt_Assign (BVar "ProcState_C" (BType_Imm Bit1))
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Den (BVar "R19" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R29" (BType_Imm Bit64))));
            BStmt_Assign (BVar "ProcState_N" (BType_Imm Bit1))
              (BExp_BinPred BIExp_SignedLessThan
                 (BExp_BinExp BIExp_Minus
                    (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R19" (BType_Imm Bit64))))
                 (BExp_Const (Imm64 0w)));
            BStmt_Assign (BVar "ProcState_V" (BType_Imm Bit1))
              (BExp_BinPred BIExp_Equal
                 (BExp_BinPred BIExp_SignedLessThan
                    (BExp_BinExp BIExp_Minus
                       (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R19" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0w)))
                 (BExp_BinPred BIExp_SignedLessOrEqual
                    (BExp_Den (BVar "R19" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R29" (BType_Imm Bit64)))));
            BStmt_Assign (BVar "ProcState_Z" (BType_Imm Bit1))
              (BExp_BinPred BIExp_Equal
                 (BExp_Den (BVar "R29" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R19" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400018w)))|>]
:bir_val_t bir_program_t
”;

val rosette_exp_testcases2 = [
  ("(define myexpr (BEXP (OPERAND 0)))",
   ``BExp_Den (BVar "ProcState_C" (BType_Imm Bit1))``, ``Imm64 0x400014w``)

,("(define myexpr (BEXP (OPERAND 1)))",
   ``BExp_Den (BVar "ProcState_N" (BType_Imm Bit1))``, ``Imm64 0x400014w``)

,("(define myexpr (BEXP (OPERAND 2)))",
   ``BExp_Den (BVar "ProcState_V" (BType_Imm Bit1))``, ``Imm64 0x400014w``)

,("(define myexpr (BEXP (OPERAND 3)))",
   ``BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1))``, ``Imm64 0x400014w``)

,("(define myexpr (BEXP (OPERAND 4)))",
   ``BExp_Den (BVar "R29" (BType_Imm Bit64))``, ``Imm64 0x400014w``)

,("(define myexpr (BEXP (OPERAND 5)))",
   ``BExp_Den (BVar "R19" (BType_Imm Bit64))``, ``Imm64 0x400014w``)

,("(define myexpr (BEXP (OPERAND 0)))",
   ``BExp_Den (BVar "ProcState_C" (BType_Imm Bit1))``, ``Imm64 0x400008w``)

,("(define myexpr (BEXP (OPERAND 1)))",
   ``BExp_Den (BVar "ProcState_N" (BType_Imm Bit1))``, ``Imm64 0x400008w``)

,("(define myexpr (BEXP (OPERAND 2)))",
   ``BExp_Den (BVar "ProcState_V" (BType_Imm Bit1))``, ``Imm64 0x400008w``)

,("(define myexpr (BEXP (OPERAND 3)))",
   ``BExp_Den (BVar "ProcState_Z" (BType_Imm Bit1))``, ``Imm64 0x400008w``)

,("(define myexpr (BEXP (OPERAND 4)))",
   ``BExp_Den (BVar "R1" (BType_Imm Bit64))``, ``Imm64 0x400008w``)

];


val _ = print "Running and checking test cases\n";


(* TODO: add tests with POST-OPERAND and positions *)
val fail_ref = ref false;
val num_success = ref 0;
val _ = List.map (fn (rosetteexp, expectedterm, addr) =>
  let
    val (res_typ_o, res_bexpr) = bir_rosetteLib.parse_rosette_exp rosetteexp (SOME bprog) (SOME addr) (ref NONE) NONE;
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

val _ = List.app (fn (rosetteexp, expectedterm, addr) =>
  let
    val (res_typ_o, res_bexpr) = bir_rosetteLib.parse_rosette_exp rosetteexp (SOME bprog2) (SOME addr) (ref NONE) NONE;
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
  in () end) rosette_exp_testcases2;

val _ = print ("\n\n" ^ "number of successful test cases: " ^ (Int.toString (!num_success)) ^ "\n\n");

val _ = if not(!fail_ref) then () else
        raise Fail "some test case(s) failed";
