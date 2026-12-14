(* ========================= prog_19 - custom model for synth =========================== *)

(*
=================================
	ldp x29, x30, [sp], #128
	ldp x29, x30, [sp, #128]!
	ldpsw x3, x4, [x13], #128
	ldr w5, [x8, #0xB7]!
	ldrb w5, [x1]
	ldrh w17, [x27, wzr, uxtw #1]
	ldrsb w12, [x27, w15, uxtw #0]
	ldrsh w15, [x23], #0x6A
	ldrsw x18, [x9, w15, sxtw #2]
	ldtr w0, [x15, #62]
	ldtrb w4, [x15]
	ldtrh w10, [x25]
	ldtrsb w4, [x25]
	ldtrsh w29, [x3, #1]
	ldtrsw x21, [x7, #194]
	ldur w8, [x8, #255]
	ldurb w15, [x4]
	ldurh w28, [x26]
	ldursb w2, [x12, #44]
	ldursh w16, [x22]
	ldursw x13, [x7]
	stp w22, w7, [x1, #96]!
	stp x15, x30, [x3], #8
	str x21, [x3, x28, lsl #3]
	strb w10, [x9, #93]!
	strh w9, [x28, w8, sxtw #1]
	sttr w26, [x23, #0xB8]
	sttrb w8, [x25, #221]
	sttrh w27, [x9, #31]
	stur w19, [x14, #0x74]
	sturb w22, [x0, #0]
	sturh w4, [x0]
=================================
*)

val prog_19 = ``
BirProgram
  [<|bb_label :=
       BL_Address_HC (Imm64 0x400000w) "A8C87BFD (ldp x29, x30, [sp], #128)";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 3 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R29" (BType_Imm Bit64))
          (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))) BEnd_LittleEndian
             Bit64);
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
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400004w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400004w) "A9C87BFD (ldp x29, x30, [sp, #128]!)";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 3 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R29" (BType_Imm Bit64))
          (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                (BExp_Const (Imm64 128w))) BEnd_LittleEndian Bit64);
        BStmt_Assign (BVar "R30" (BType_Imm Bit64))
          (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                (BExp_Const (Imm64 136w))) BEnd_LittleEndian Bit64);
        BStmt_Assign (BVar "SP_EL0" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus
             (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
             (BExp_Const (Imm64 128w)))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400008w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400008w) "68D011A3 (ldpsw x3, x4, [x13], #128)";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2 (BExp_Den (BVar "R13" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R3" (BType_Imm Bit64))
          (BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R13" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit32) Bit64);
        BStmt_Assign (BVar "R4" (BType_Imm Bit64))
          (BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R13" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 4w))) BEnd_LittleEndian Bit32) Bit64);
        BStmt_Assign (BVar "R13" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R13" (BType_Imm Bit64)))
             (BExp_Const (Imm64 128w)))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40000Cw)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x40000Cw) "B84B7D05 (ldr w5, [x8, #183]!)";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                (BExp_Const (Imm64 3w))));
        BStmt_Assign (BVar "R5" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 183w))) BEnd_LittleEndian Bit32) Bit64);
        BStmt_Assign (BVar "R8" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R8" (BType_Imm Bit64)))
             (BExp_Const (Imm64 183w)))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400010w)))|>;
   <|bb_label := BL_Address_HC (Imm64 0x400010w) "39400025 (ldrb w5, [x1])";
     bb_statements :=
       [BStmt_Assign (BVar "R5" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R1" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit8) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400014w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400014w)
         "787F5B71 (ldrh w17, [x27, wzr, uxtw #1])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                (BExp_BinExp BIExp_LeftShift
                   (BExp_Cast BIExp_UnsignedCast
                      (BExp_Cast BIExp_LowCast (BExp_Const (Imm64 0w)) Bit32)
                      Bit64) (BExp_Const (Imm64 1w)))));
        BStmt_Assign (BVar "R17" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                   (BExp_BinExp BIExp_LeftShift
                      (BExp_Cast BIExp_UnsignedCast
                         (BExp_Cast BIExp_LowCast (BExp_Const (Imm64 0w))
                            Bit32) Bit64) (BExp_Const (Imm64 1w))))
                BEnd_LittleEndian Bit16) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400018w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400018w)
         "38EF5B6C (ldrsb w12, [x27, w15, uxtw #0])";
     bb_statements :=
       [BStmt_Assign (BVar "R12" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_BinExp BIExp_Plus
                      (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                      (BExp_BinExp BIExp_LeftShift
                         (BExp_Cast BIExp_UnsignedCast
                            (BExp_Cast BIExp_LowCast
                               (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                               Bit32) Bit64) (BExp_Const (Imm64 0w))))
                   BEnd_LittleEndian Bit8) Bit32) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40001Cw)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x40001Cw) "78C6A6EF (ldrsh w15, [x23], #106)";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1 (BExp_Den (BVar "R23" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R15" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                   BEnd_LittleEndian Bit16) Bit32) Bit64);
        BStmt_Assign (BVar "R23" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R23" (BType_Imm Bit64)))
             (BExp_Const (Imm64 106w)))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400020w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400020w)
         "B8AFD932 (ldrsw x18, [x9, w15, sxtw #2])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                (BExp_BinExp BIExp_LeftShift
                   (BExp_Cast BIExp_SignedCast
                      (BExp_Cast BIExp_LowCast
                         (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                      Bit64) (BExp_Const (Imm64 2w)))));
        BStmt_Assign (BVar "R18" (BType_Imm Bit64))
          (BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                   (BExp_BinExp BIExp_LeftShift
                      (BExp_Cast BIExp_SignedCast
                         (BExp_Cast BIExp_LowCast
                            (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                         Bit64) (BExp_Const (Imm64 2w)))) BEnd_LittleEndian
                Bit32) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400024w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400024w) "B843E9E0 (ldtr w0, [x15, #62])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                (BExp_Const (Imm64 2w))));
        BStmt_Assign (BVar "R0" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 62w))) BEnd_LittleEndian Bit32) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400028w)))|>;
   <|bb_label := BL_Address_HC (Imm64 0x400028w) "384009E4 (ldtrb w4, [x15])";
     bb_statements :=
       [BStmt_Assign (BVar "R4" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R15" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit8) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40002Cw)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x40002Cw) "78400B2A (ldtrh w10, [x25])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1 (BExp_Den (BVar "R25" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R10" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R25" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit16) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400030w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400030w) "38C00B24 (ldtrsb w4, [x25])";
     bb_statements :=
       [BStmt_Assign (BVar "R4" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                   BEnd_LittleEndian Bit8) Bit32) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400034w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400034w) "78C0187D (ldtrsh w29, [x3, #1])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                (BExp_Const (Imm64 1w))));
        BStmt_Assign (BVar "R29" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_BinExp BIExp_Plus
                      (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                      (BExp_Const (Imm64 1w))) BEnd_LittleEndian Bit16) Bit32)
             Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400038w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400038w) "B88C28F5 (ldtrsw x21, [x7, #194])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                (BExp_Const (Imm64 2w))));
        BStmt_Assign (BVar "R21" (BType_Imm Bit64))
          (BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 194w))) BEnd_LittleEndian Bit32) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40003Cw)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x40003Cw) "B84FF108 (ldur w8, [x8, #255])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                (BExp_Const (Imm64 3w))));
        BStmt_Assign (BVar "R8" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 255w))) BEnd_LittleEndian Bit32) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400040w)))|>;
   <|bb_label := BL_Address_HC (Imm64 0x400040w) "3840008F (ldurb w15, [x4])";
     bb_statements :=
       [BStmt_Assign (BVar "R15" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R4" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit8) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400044w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400044w) "7840035C (ldurh w28, [x26])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1 (BExp_Den (BVar "R26" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R28" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R26" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit16) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400048w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400048w) "38C2C182 (ldursb w2, [x12, #44])";
     bb_statements :=
       [BStmt_Assign (BVar "R2" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_BinExp BIExp_Plus
                      (BExp_Den (BVar "R12" (BType_Imm Bit64)))
                      (BExp_Const (Imm64 44w))) BEnd_LittleEndian Bit8) Bit32)
             Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40004Cw)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x40004Cw) "78C002D0 (ldursh w16, [x22])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1 (BExp_Den (BVar "R22" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R16" (BType_Imm Bit64))
          (BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_Den (BVar "R22" (BType_Imm Bit64)))
                   BEnd_LittleEndian Bit16) Bit32) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400050w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400050w) "B88000ED (ldursw x13, [x7])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2 (BExp_Den (BVar "R7" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R13" (BType_Imm Bit64))
          (BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R7" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit32) Bit64)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400054w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400054w) "298C1C36 (stp w22, w7, [x1, #96]!)";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2 (BExp_Den (BVar "R1" (BType_Imm Bit64))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                (BExp_Const (Imm64 96w))) 8);
        BStmt_Assign (BVar "tmp_R1" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R1" (BType_Imm Bit64)))
             (BExp_Const (Imm64 96w)));
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store
             (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 96w))) BEnd_LittleEndian
                (BExp_Cast BIExp_LowCast
                   (BExp_Den (BVar "R22" (BType_Imm Bit64))) Bit32))
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                (BExp_Const (Imm64 100w))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R7" (BType_Imm Bit64))) Bit32));
        BStmt_Assign (BVar "R1" (BType_Imm Bit64))
          (BExp_Den (BVar "tmp_R1" (BType_Imm Bit64)))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400058w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400058w) "A880F86F (stp x15, x30, [x3], #8)";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 3 (BExp_Den (BVar "R3" (BType_Imm Bit64))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_Den (BVar "R3" (BType_Imm Bit64))) 16);
        BStmt_Assign (BVar "tmp_R3" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
             (BExp_Const (Imm64 8w)));
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store
             (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R3" (BType_Imm Bit64))) BEnd_LittleEndian
                (BExp_Den (BVar "R15" (BType_Imm Bit64))))
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                (BExp_Const (Imm64 8w))) BEnd_LittleEndian
             (BExp_Den (BVar "R30" (BType_Imm Bit64))));
        BStmt_Assign (BVar "R3" (BType_Imm Bit64))
          (BExp_Den (BVar "tmp_R3" (BType_Imm Bit64)))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40005Cw)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x40005Cw)
         "F83C7875 (str x21, [x3, x28, lsl #3])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 3
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                (BExp_BinExp BIExp_LeftShift
                   (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 3w)))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                (BExp_BinExp BIExp_LeftShift
                   (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 3w)))) 8);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                (BExp_BinExp BIExp_LeftShift
                   (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 3w)))) BEnd_LittleEndian
             (BExp_Den (BVar "R21" (BType_Imm Bit64))))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400060w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400060w) "3805DD2A (strb w10, [x9, #93]!)";
     bb_statements :=
       [BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                (BExp_Const (Imm64 93w))) 1);
        BStmt_Assign (BVar "tmp_R9" (BType_Imm Bit64))
          (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
             (BExp_Const (Imm64 93w)));
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                (BExp_Const (Imm64 93w))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R10" (BType_Imm Bit64))) Bit8));
        BStmt_Assign (BVar "R9" (BType_Imm Bit64))
          (BExp_Den (BVar "tmp_R9" (BType_Imm Bit64)))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400064w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400064w)
         "7828DB89 (strh w9, [x28, w8, sxtw #1])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                (BExp_BinExp BIExp_LeftShift
                   (BExp_Cast BIExp_SignedCast
                      (BExp_Cast BIExp_LowCast
                         (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32)
                      Bit64) (BExp_Const (Imm64 1w)))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                (BExp_BinExp BIExp_LeftShift
                   (BExp_Cast BIExp_SignedCast
                      (BExp_Cast BIExp_LowCast
                         (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32)
                      Bit64) (BExp_Const (Imm64 1w)))) 2);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                (BExp_BinExp BIExp_LeftShift
                   (BExp_Cast BIExp_SignedCast
                      (BExp_Cast BIExp_LowCast
                         (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32)
                      Bit64) (BExp_Const (Imm64 1w)))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R9" (BType_Imm Bit64))) Bit16))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400068w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400068w) "B80B8AFA (sttr w26, [x23, #184])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2 (BExp_Den (BVar "R23" (BType_Imm Bit64))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                (BExp_Const (Imm64 184w))) 4);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                (BExp_Const (Imm64 184w))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R26" (BType_Imm Bit64))) Bit32))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40006Cw)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x40006Cw) "380DDB28 (sttrb w8, [x25, #221])";
     bb_statements :=
       [BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                (BExp_Const (Imm64 221w))) 1);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                (BExp_Const (Imm64 221w))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit8))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400070w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400070w) "7801F93B (sttrh w27, [x9, #31])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                (BExp_Const (Imm64 1w))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                (BExp_Const (Imm64 31w))) 2);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                (BExp_Const (Imm64 31w))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R27" (BType_Imm Bit64))) Bit16))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400074w)))|>;
   <|bb_label :=
       BL_Address_HC (Imm64 0x400074w) "B80741D3 (stur w19, [x14, #116])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 2 (BExp_Den (BVar "R14" (BType_Imm Bit64))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                (BExp_Const (Imm64 116w))) 4);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                (BExp_Const (Imm64 116w))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R19" (BType_Imm Bit64))) Bit32))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400078w)))|>;
   <|bb_label := BL_Address_HC (Imm64 0x400078w) "38000016 (sturb w22, [x0])";
     bb_statements :=
       [BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_Den (BVar "R0" (BType_Imm Bit64))) 1);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_Den (BVar "R0" (BType_Imm Bit64))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R22" (BType_Imm Bit64))) Bit8))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40007Cw)))|>;
   <|bb_label := BL_Address_HC (Imm64 0x40007Cw) "78000004 (sturh w4, [x0])";
     bb_statements :=
       [BStmt_Assert
          (BExp_Aligned Bit64 1 (BExp_Den (BVar "R0" (BType_Imm Bit64))));
        BStmt_Assert
          (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194432
             (BExp_Den (BVar "R0" (BType_Imm Bit64))) 2);
        BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
          (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_Den (BVar "R0" (BType_Imm Bit64))) BEnd_LittleEndian
             (BExp_Cast BIExp_LowCast
                (BExp_Den (BVar "R4" (BType_Imm Bit64))) Bit16))];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400080w)))|>;
   <|bb_label := BL_Address (Imm64 0x400080w); bb_statements := [];
     bb_last_statement := BStmt_Halt (BExp_Const (Imm32 0x400000w))|>]
:bir_val_t bir_program_t
``;

val prog_19_mem_address_pc = ``
F
``;

val prog_19_mem_address_pc_lspc = ``
F
``;

val prog_19_cache_tag_index = ``
F
``;

val prog_19_cache_tag_only = ``
F
``;

val prog_19_cache_index_only = ``
F
``;

val prog_19_cache_tag_index_part = ``
F
``;

val prog_19_cache_tag_index_part_page = ``
F
``;

val prog_19_cache_speculation = ``
F
``;

val prog_19_cache_speculation_first = ``
F
``;

val prog_19_pc_only = ``
F
``;

val prog_19_synth = ``
BirProgram
  [<|bb_label := BL_Address (Imm64 (0x400000w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400000w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (7w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCCB000w :word64)))
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCFFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R29" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))) BEnd_LittleEndian
             Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R29" (BType_Imm Bit64))
           (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))) BEnd_LittleEndian
              Bit64) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCCB000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (8w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (8w :word64))))
                 (BExp_Const (Imm64 (0xFFCCFFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R30" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus
             (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (8w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                (BExp_Const (Imm64 (8w :word64)))) BEnd_LittleEndian Bit64]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R30" (BType_Imm Bit64))
           (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (8w :word64)))) BEnd_LittleEndian Bit64) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (128w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus
             (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (128w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "SP_EL0" (BType_Imm Bit64))
           (BExp_BinExp BIExp_Plus
              (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
              (BExp_Const (Imm64 (128w :word64)))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400004w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400004w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400004w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (7w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCCB000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (128w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (128w :word64))))
                 (BExp_Const (Imm64 (0xFFCCFFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R29" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus
             (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (128w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                (BExp_Const (Imm64 (128w :word64)))) BEnd_LittleEndian Bit64]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R29" (BType_Imm Bit64))
           (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (128w :word64)))) BEnd_LittleEndian Bit64) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCCB000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (136w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (136w :word64))))
                 (BExp_Const (Imm64 (0xFFCCFFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R30" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus
             (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (136w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
             (BExp_BinExp BIExp_Plus
                (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                (BExp_Const (Imm64 (136w :word64)))) BEnd_LittleEndian Bit64]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R30" (BType_Imm Bit64))
           (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (136w :word64)))) BEnd_LittleEndian Bit64) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "SP_EL0" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (128w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "SP_EL0" (BType_Imm Bit64))
           (BExp_BinExp BIExp_Plus
              (BExp_Den (BVar "SP_EL0" (BType_Imm Bit64)))
              (BExp_Const (Imm64 (128w :word64)))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400008w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400008w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400008w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R13" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R13" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R13" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R3" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R13" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R13" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit32) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R3" (BType_Imm Bit64))
           (BExp_Cast BIExp_SignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R13" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit32) Bit64) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R13" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (4w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R13" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (4w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R4" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R13" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (4w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R13" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 (4w :word64)))) BEnd_LittleEndian Bit32)
             Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R4" (BType_Imm Bit64))
           (BExp_Cast BIExp_SignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R13" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (4w :word64)))) BEnd_LittleEndian
                 Bit32) Bit64) :bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (128w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R13" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (128w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R13" (BType_Imm Bit64))
           (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R13" (BType_Imm Bit64)))
              (BExp_Const (Imm64 (128w :word64)))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x40000Cw :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x40000Cw :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x40000Cw :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (3w :word64))))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (183w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (183w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R5" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R8" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (183w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 (183w :word64)))) BEnd_LittleEndian
                Bit32) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R5" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (183w :word64)))) BEnd_LittleEndian
                 Bit32) Bit64) :bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R8" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R8" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (183w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R8" (BType_Imm Bit64))
           (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R8" (BType_Imm Bit64)))
              (BExp_Const (Imm64 (183w :word64)))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400010w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400010w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400010w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R1" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R5" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R1" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R1" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit8) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R5" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R1" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit8) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400014w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400014w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400014w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_UnsignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Const (Imm64 (0w :word64))) Bit32) Bit64)
                       (BExp_Const (Imm64 (1w :word64)))))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_UnsignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Const (Imm64 (0w :word64))) Bit32) Bit64)
                       (BExp_Const (Imm64 (1w :word64))))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_UnsignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Const (Imm64 (0w :word64))) Bit32) Bit64)
                       (BExp_Const (Imm64 (1w :word64)))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R17" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R27" (BType_Imm Bit64)))
             (BExp_BinExp BIExp_LeftShift
                (BExp_Cast BIExp_UnsignedCast
                   (BExp_Cast BIExp_LowCast (BExp_Const (Imm64 (0w :word64)))
                      Bit32) Bit64) (BExp_Const (Imm64 (1w :word64))))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                   (BExp_BinExp BIExp_LeftShift
                      (BExp_Cast BIExp_UnsignedCast
                         (BExp_Cast BIExp_LowCast
                            (BExp_Const (Imm64 (0w :word64))) Bit32) Bit64)
                      (BExp_Const (Imm64 (1w :word64))))) BEnd_LittleEndian
                Bit16) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R17" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_UnsignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Const (Imm64 (0w :word64))) Bit32) Bit64)
                       (BExp_Const (Imm64 (1w :word64))))) BEnd_LittleEndian
                 Bit16) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400018w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400018w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400018w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_UnsignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (0w :word64))))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_UnsignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (0w :word64)))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R12" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R27" (BType_Imm Bit64)))
             (BExp_BinExp BIExp_LeftShift
                (BExp_Cast BIExp_UnsignedCast
                   (BExp_Cast BIExp_LowCast
                      (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32) Bit64)
                (BExp_Const (Imm64 (0w :word64))))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_BinExp BIExp_Plus
                      (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                      (BExp_BinExp BIExp_LeftShift
                         (BExp_Cast BIExp_UnsignedCast
                            (BExp_Cast BIExp_LowCast
                               (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                               Bit32) Bit64)
                         (BExp_Const (Imm64 (0w :word64)))))
                   BEnd_LittleEndian Bit8) Bit32) Bit64]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R12" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Cast BIExp_SignedCast
                 (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R27" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Cast BIExp_UnsignedCast
                             (BExp_Cast BIExp_LowCast
                                (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                                Bit32) Bit64)
                          (BExp_Const (Imm64 (0w :word64)))))
                    BEnd_LittleEndian Bit8) Bit32) Bit64) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x40001Cw :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x40001Cw :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x40001Cw :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R23" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R15" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R23" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                   BEnd_LittleEndian Bit16) Bit32) Bit64]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R15" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Cast BIExp_SignedCast
                 (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                    (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                    BEnd_LittleEndian Bit16) Bit32) Bit64) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (106w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R23" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (106w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R23" (BType_Imm Bit64))
           (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R23" (BType_Imm Bit64)))
              (BExp_Const (Imm64 (106w :word64)))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400020w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400020w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400020w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_SignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (2w :word64)))))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_SignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (2w :word64))))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_SignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (2w :word64)))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R18" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
             (BExp_BinExp BIExp_LeftShift
                (BExp_Cast BIExp_SignedCast
                   (BExp_Cast BIExp_LowCast
                      (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32) Bit64)
                (BExp_Const (Imm64 (2w :word64))))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                   (BExp_BinExp BIExp_LeftShift
                      (BExp_Cast BIExp_SignedCast
                         (BExp_Cast BIExp_LowCast
                            (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                         Bit64) (BExp_Const (Imm64 (2w :word64)))))
                BEnd_LittleEndian Bit32) Bit64]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R18" (BType_Imm Bit64))
           (BExp_Cast BIExp_SignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_SignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R15" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (2w :word64)))))
                 BEnd_LittleEndian Bit32) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400024w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400024w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400024w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (2w :word64))))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (62w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (62w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R0" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R15" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (62w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 (62w :word64)))) BEnd_LittleEndian
                Bit32) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R0" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (62w :word64)))) BEnd_LittleEndian
                 Bit32) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400028w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400028w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400028w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R15" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R15" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R4" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R15" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R15" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit8) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R4" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R15" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit8) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x40002Cw :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x40002Cw :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x40002Cw :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R25" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R10" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R25" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R25" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit16) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R10" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R25" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit16) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400030w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400030w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400030w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R25" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R4" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R25" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                   BEnd_LittleEndian Bit8) Bit32) Bit64]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R4" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Cast BIExp_SignedCast
                 (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                    (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                    BEnd_LittleEndian Bit8) Bit32) Bit64) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400034w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400034w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400034w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (1w :word64))))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (1w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (1w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R29" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (1w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_BinExp BIExp_Plus
                      (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                      (BExp_Const (Imm64 (1w :word64)))) BEnd_LittleEndian
                   Bit16) Bit32) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R29" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Cast BIExp_SignedCast
                 (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (1w :word64)))) BEnd_LittleEndian
                    Bit16) Bit32) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400038w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400038w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400038w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (2w :word64))))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (194w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (194w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R21" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R7" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (194w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 (194w :word64)))) BEnd_LittleEndian
                Bit32) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R21" (BType_Imm Bit64))
           (BExp_Cast BIExp_SignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (194w :word64)))) BEnd_LittleEndian
                 Bit32) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x40003Cw :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x40003Cw :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x40003Cw :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (3w :word64))))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (255w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (255w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R8" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R8" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (255w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_BinExp BIExp_Plus
                   (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                   (BExp_Const (Imm64 (255w :word64)))) BEnd_LittleEndian
                Bit32) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R8" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (255w :word64)))) BEnd_LittleEndian
                 Bit32) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400040w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400040w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400040w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R4" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R4" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R15" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R4" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R4" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit8) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R15" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R4" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit8) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400044w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400044w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400044w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R26" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R26" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R26" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R28" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R26" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R26" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit16) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R28" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R26" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit16) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400048w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400048w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400048w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R12" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (44w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R12" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (44w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R2" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R12" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (44w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_BinExp BIExp_Plus
                      (BExp_Den (BVar "R12" (BType_Imm Bit64)))
                      (BExp_Const (Imm64 (44w :word64)))) BEnd_LittleEndian
                   Bit8) Bit32) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R2" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Cast BIExp_SignedCast
                 (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R12" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (44w :word64)))) BEnd_LittleEndian
                    Bit8) Bit32) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x40004Cw :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x40004Cw :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x40004Cw :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R22" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R22" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R22" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R16" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R22" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_UnsignedCast
             (BExp_Cast BIExp_SignedCast
                (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                   (BExp_Den (BVar "R22" (BType_Imm Bit64)))
                   BEnd_LittleEndian Bit16) Bit32) Bit64]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R16" (BType_Imm Bit64))
           (BExp_Cast BIExp_UnsignedCast
              (BExp_Cast BIExp_SignedCast
                 (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                    (BExp_Den (BVar "R22" (BType_Imm Bit64)))
                    BEnd_LittleEndian Bit16) Bit32) Bit64) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400050w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400050w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400050w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R7" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R7" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R13" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R7" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Cast BIExp_SignedCast
             (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                (BExp_Den (BVar "R7" (BType_Imm Bit64))) BEnd_LittleEndian
                Bit32) Bit64] (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "R13" (BType_Imm Bit64))
           (BExp_Cast BIExp_SignedCast
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R7" (BType_Imm Bit64))) BEnd_LittleEndian
                 Bit32) Bit64) :bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400054w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400054w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400054w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (96w :word64))))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFF7w :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (96w :word64)))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (8w :word64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (96w :word64)))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (96w :word64))))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (96w :word64)))))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R1" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (96w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R1" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (96w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "tmp_R1" (BType_Imm Bit64))
           (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R1" (BType_Imm Bit64)))
              (BExp_Const (Imm64 (96w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (100w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (100w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (96w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (96w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R22" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R7" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R1" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (100w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store
              (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (96w :word64)))) BEnd_LittleEndian
                 (BExp_Cast BIExp_LowCast
                    (BExp_Den (BVar "R22" (BType_Imm Bit64))) Bit32))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (100w :word64)))) BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R7" (BType_Imm Bit64))) Bit32)) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assign (BVar "R1" (BType_Imm Bit64))
           (BExp_Den (BVar "tmp_R1" (BType_Imm Bit64))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400058w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400058w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400058w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (7w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFEFw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_Den (BVar "R3" (BType_Imm Bit64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (16w :word64)))
                          (BExp_Den (BVar "R3" (BType_Imm Bit64))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_Den (BVar "R3" (BType_Imm Bit64))))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R3" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (8w :word64))] (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (8w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "tmp_R3" (BType_Imm Bit64))
           (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
              (BExp_Const (Imm64 (8w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (8w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (8w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R3" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R15" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R30" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store
              (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_Den (BVar "R3" (BType_Imm Bit64))) BEnd_LittleEndian
                 (BExp_Den (BVar "R15" (BType_Imm Bit64))))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (8w :word64)))) BEnd_LittleEndian
              (BExp_Den (BVar "R30" (BType_Imm Bit64)))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assign (BVar "R3" (BType_Imm Bit64))
           (BExp_Den (BVar "tmp_R3" (BType_Imm Bit64))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x40005Cw :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x40005Cw :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x40005Cw :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (3w :word64)))))
                 (BExp_Const (Imm64 (7w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (3w :word64)))))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFF7w :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                          (BExp_BinExp BIExp_LeftShift
                             (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (3w :word64))))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (8w :word64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_LeftShift
                                (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                                (BExp_Const (Imm64 (3w :word64))))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                          (BExp_BinExp BIExp_LeftShift
                             (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (3w :word64)))))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                          (BExp_BinExp BIExp_LeftShift
                             (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (3w :word64))))))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (3w :word64))))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (3w :word64)))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R21" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R3" (BType_Imm Bit64)))
             (BExp_BinExp BIExp_LeftShift
                (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                (BExp_Const (Imm64 (3w :word64))))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R3" (BType_Imm Bit64)))
                 (BExp_BinExp BIExp_LeftShift
                    (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (3w :word64))))) BEnd_LittleEndian
              (BExp_Den (BVar "R21" (BType_Imm Bit64)))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400060w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400060w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400060w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (93w :word64))))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFFEw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (93w :word64)))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (1w :word64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (93w :word64)))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (93w :word64))))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (93w :word64)))))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R9" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (93w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (93w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "tmp_R9" (BType_Imm Bit64))
           (BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
              (BExp_Const (Imm64 (93w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (93w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (93w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R10" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (93w :word64)))) BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R10" (BType_Imm Bit64))) Bit8)) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assign (BVar "R9" (BType_Imm Bit64))
           (BExp_Den (BVar "tmp_R9" (BType_Imm Bit64))) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400064w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400064w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400064w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_SignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (1w :word64)))))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_SignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (1w :word64)))))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFFDw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                          (BExp_BinExp BIExp_LeftShift
                             (BExp_Cast BIExp_SignedCast
                                (BExp_Cast BIExp_LowCast
                                   (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                                   Bit32) Bit64)
                             (BExp_Const (Imm64 (1w :word64))))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (2w :word64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_LeftShift
                                (BExp_Cast BIExp_SignedCast
                                   (BExp_Cast BIExp_LowCast
                                      (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                                      Bit32) Bit64)
                                (BExp_Const (Imm64 (1w :word64))))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                          (BExp_BinExp BIExp_LeftShift
                             (BExp_Cast BIExp_SignedCast
                                (BExp_Cast BIExp_LowCast
                                   (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                                   Bit32) Bit64)
                             (BExp_Const (Imm64 (1w :word64)))))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                          (BExp_BinExp BIExp_LeftShift
                             (BExp_Cast BIExp_SignedCast
                                (BExp_Cast BIExp_LowCast
                                   (BExp_Den (BVar "R8" (BType_Imm Bit64)))
                                   Bit32) Bit64)
                             (BExp_Const (Imm64 (1w :word64))))))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_SignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (1w :word64))))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Cast BIExp_SignedCast
                          (BExp_Cast BIExp_LowCast
                             (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32)
                          Bit64) (BExp_Const (Imm64 (1w :word64)))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R9" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R28" (BType_Imm Bit64)))
             (BExp_BinExp BIExp_LeftShift
                (BExp_Cast BIExp_SignedCast
                   (BExp_Cast BIExp_LowCast
                      (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32) Bit64)
                (BExp_Const (Imm64 (1w :word64))))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                 (BExp_BinExp BIExp_LeftShift
                    (BExp_Cast BIExp_SignedCast
                       (BExp_Cast BIExp_LowCast
                          (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit32)
                       Bit64) (BExp_Const (Imm64 (1w :word64)))))
              BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R9" (BType_Imm Bit64))) Bit16)) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400068w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400068w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400068w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (184w :word64))))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFFBw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (184w :word64)))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (4w :word64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (184w :word64)))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (184w :word64))))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (184w :word64)))))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (184w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (184w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R26" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R23" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (184w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R23" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (184w :word64)))) BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R26" (BType_Imm Bit64))) Bit32)) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x40006Cw :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x40006Cw :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x40006Cw :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (221w :word64))))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFFEw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (221w :word64)))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (1w :word64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (221w :word64)))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (221w :word64))))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (221w :word64)))))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (221w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (221w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R8" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R25" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (221w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R25" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (221w :word64)))) BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R8" (BType_Imm Bit64))) Bit8)) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400070w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400070w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400070w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (1w :word64))))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (31w :word64))))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFFDw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (31w :word64)))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (2w :word64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (31w :word64)))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (31w :word64))))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (31w :word64)))))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (31w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (31w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R27" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R9" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (31w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R9" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (31w :word64)))) BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R27" (BType_Imm Bit64))) Bit16)) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400074w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400074w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400074w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And
                 (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (3w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (116w :word64))))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFFBw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (116w :word64)))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (4w :word64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                             (BExp_Const (Imm64 (116w :word64)))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (116w :word64))))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 (116w :word64)))))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (116w :word64)))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 (116w :word64))))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R19" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_BinExp BIExp_Plus (BExp_Den (BVar "R14" (BType_Imm Bit64)))
             (BExp_Const (Imm64 (116w :word64)))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R14" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (116w :word64)))) BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R19" (BType_Imm Bit64))) Bit32)) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400078w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400078w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400078w :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFFEw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_Den (BVar "R0" (BType_Imm Bit64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (1w :word64)))
                          (BExp_Den (BVar "R0" (BType_Imm Bit64))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_Den (BVar "R0" (BType_Imm Bit64))))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R0" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R22" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R0" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_Den (BVar "R0" (BType_Imm Bit64))) BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R22" (BType_Imm Bit64))) Bit8)) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x40007Cw :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x40007Cw :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x40007Cw :word64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assert
           (BExp_BinPred BIExp_Equal
              (BExp_BinExp BIExp_And (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (1w :word64))))
              (BExp_Const (Imm64 (0w :word64)))) :bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFFFFFFFFFFFFFFDw :word64))))
              (BExp_BinExp BIExp_And
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Const (Imm64 (0x400000w :word64)))
                       (BExp_Den (BVar "R0" (BType_Imm Bit64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_BinExp BIExp_Plus
                          (BExp_Const (Imm64 (2w :word64)))
                          (BExp_Den (BVar "R0" (BType_Imm Bit64))))
                       (BExp_Const (Imm64 (0x400000w :word64)))))
                 (BExp_BinExp BIExp_Or
                    (BExp_BinPred BIExp_LessThan
                       (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 (0x400000w :word64))))
                    (BExp_BinPred BIExp_LessOrEqual
                       (BExp_Const (Imm64 (0x400080w :word64)))
                       (BExp_Den (BVar "R0" (BType_Imm Bit64))))))) :
         bir_val_t bir_stmt_basic_t);
        (BStmt_Assert
           (BExp_BinExp BIExp_And
              (BExp_BinPred BIExp_LessOrEqual
                 (BExp_Const (Imm64 (0xFFCC0000w :word64)))
                 (BExp_Den (BVar "R0" (BType_Imm Bit64))))
              (BExp_BinPred BIExp_LessThan
                 (BExp_Den (BVar "R0" (BType_Imm Bit64)))
                 (BExp_Const (Imm64 (0xFFCCAFF0w :word64))))) :
         bir_val_t bir_stmt_basic_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R4" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        BStmt_Observe (2 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Den (BVar "R0" (BType_Imm Bit64))]
          (HD :bir_val_t list -> bir_val_t);
        (BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
           (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
              (BExp_Den (BVar "R0" (BType_Imm Bit64))) BEnd_LittleEndian
              (BExp_Cast BIExp_LowCast
                 (BExp_Den (BVar "R4" (BType_Imm Bit64))) Bit16)) :
         bir_val_t bir_stmt_basic_t)];
     bb_last_statement :=
       BStmt_Jmp (BLE_Label (BL_Address (Imm64 (0x400080w :word64))))|>;
   <|bb_label := BL_Address (Imm64 (0x400080w :word64));
     bb_statements :=
       [BStmt_Observe (0 :num) (BExp_Const (Imm1 (1w :word1)))
          [BExp_Const (Imm64 (0x400080w :word64))]
          (HD :bir_val_t list -> bir_val_t)];
     bb_last_statement := BStmt_Halt (BExp_Const (Imm32 (0x400000w :word32)))|>]
:bir_val_t bir_program_t
``;

val prog_19_cache_st2ld_bypass = ``
F
``;

val prog_19_test =
  ("prog_19 - custom model for synth", prog_19,
     (prog_19_mem_address_pc,
      prog_19_mem_address_pc_lspc,
      prog_19_cache_tag_index,
      prog_19_cache_tag_only,
      prog_19_cache_index_only,
      prog_19_cache_tag_index_part,
      prog_19_cache_tag_index_part_page,
      prog_19_cache_speculation,
      prog_19_cache_speculation_first,
      prog_19_cache_st2ld_bypass,
      prog_19_pc_only,
      prog_19_synth)
  );
