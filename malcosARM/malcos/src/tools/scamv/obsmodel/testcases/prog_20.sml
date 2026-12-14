(* ========================= prog_20 - store-to-load forwarding bypass =========================== *)

(*
=================================
	str x1, [x2, x28, lsl #3]
	ldr x4, [x3, x1]
	ldr x6, [x5, x4]
=================================
*)

val prog_20 = ``
BirProgram
      [<|bb_label :=
           BL_Address_HC (Imm64 0x400000w)
             "F83C7841 (str x1, [x2, x28, lsl #3])";
         bb_statements :=
           [BStmt_Assert
              (BExp_Aligned Bit64 3
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 3w)))));
            BStmt_Assert
              (BExp_unchanged_mem_interval_distinct Bit64 4194304 4194316
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 3w)))) 8);
            BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
              (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 3w)))) BEnd_LittleEndian
                 (BExp_Den (BVar "R1" (BType_Imm Bit64))))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400004w)))|>;
       <|bb_label :=
           BL_Address_HC (Imm64 0x400004w) "F8616864 (ldr x4, [x3, x1])";
         bb_statements :=
           [BStmt_Assert
              (BExp_Aligned Bit64 3
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R3" (BType_Imm Bit64)))));
            BStmt_Assign (BVar "R4" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R3" (BType_Imm Bit64))))
                 BEnd_LittleEndian Bit64)];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400008w)))|>;
       <|bb_label :=
           BL_Address_HC (Imm64 0x400008w) "F86468A6 (ldr x6, [x5, x4])";
         bb_statements :=
           [BStmt_Assert
              (BExp_Aligned Bit64 3
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R5" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R4" (BType_Imm Bit64)))));
            BStmt_Assign (BVar "R6" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R5" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R4" (BType_Imm Bit64))))
                 BEnd_LittleEndian Bit64)];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40000Cw)))|>;
       <|bb_label := BL_Address (Imm64 0x40000Cw); bb_statements := [];
         bb_last_statement := BStmt_Halt (BExp_Const (Imm32 0x400000w))|>]
:bir_val_t bir_program_t
``;

val prog_20_mem_address_pc = ``
F
``;

val prog_20_cache_tag_index = ``
F
``;

val prog_20_cache_tag_only = ``
F
``;

val prog_20_cache_index_only = ``
F
``;

val prog_20_cache_tag_index_part = ``
F
``;

val prog_20_cache_tag_index_part_page = ``
F
``;

val prog_20_cache_speculation = ``
F
``;

val prog_20_cache_speculation_first =``
F
``;

val prog_20_cache_st2ld_bypass =``
BirProgram
      [<|bb_label := BL_Address (Imm64 0x400000w);
         bb_statements :=
           [BStmt_Assign (BVar "MEM*" (BType_Mem Bit64 Bit8))
              (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)));
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400000w)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 3w)))) (BExp_Const (Imm64 7w)))
                 (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 3w))))
                    (BExp_Const (Imm64 0xFFFFFFFFFFFFFFF7w)))
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Or
                       (BExp_BinPred BIExp_LessThan
                          (BExp_Const (Imm64 0x400000w))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_LeftShift
                                (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                                (BExp_Const (Imm64 3w)))))
                       (BExp_BinPred BIExp_LessOrEqual
                          (BExp_BinExp BIExp_Plus (BExp_Const (Imm64 8w))
                             (BExp_BinExp BIExp_Plus
                                (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                                (BExp_BinExp BIExp_LeftShift
                                   (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                                   (BExp_Const (Imm64 3w)))))
                          (BExp_Const (Imm64 0x400000w))))
                    (BExp_BinExp BIExp_Or
                       (BExp_BinPred BIExp_LessThan
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_LeftShift
                                (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                                (BExp_Const (Imm64 3w))))
                          (BExp_Const (Imm64 0x400000w)))
                       (BExp_BinPred BIExp_LessOrEqual
                          (BExp_Const (Imm64 0x40000Cw))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_LeftShift
                                (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                                (BExp_Const (Imm64 3w))))))));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0xFFCC0000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 3w)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 3w))))
                    (BExp_Const (Imm64 0xFFCCAFF0w))));
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                 (BExp_BinExp BIExp_LeftShift
                    (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 3w)))] HD;
            BStmt_Assign (BVar "MEM" (BType_Mem Bit64 Bit8))
              (BExp_Store (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R2" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 3w)))) BEnd_LittleEndian
                 (BExp_Den (BVar "R1" (BType_Imm Bit64))))];
         bb_last_statement := BStmt_Jmp (BLE_Label (BL_Label "0x400000*"))|>;
       <|bb_label := BL_Address (Imm64 0x400004w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400004w)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R3" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0xFFCC0000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R3" (BType_Imm Bit64)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R3" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0xFFCCAFF0w))));
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R3" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R4" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R1" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R3" (BType_Imm Bit64))))
                 BEnd_LittleEndian Bit64)];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400008w)))|>;
       <|bb_label := BL_Address (Imm64 0x400008w);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x400008w)] HD;
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R5" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R4" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0xFFCC0000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R5" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R4" (BType_Imm Bit64)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R5" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R4" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0xFFCCAFF0w))));
            BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R5" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R4" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R6" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R5" (BType_Imm Bit64)))
                    (BExp_Den (BVar "R4" (BType_Imm Bit64))))
                 BEnd_LittleEndian Bit64)];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x40000Cw)))|>;
       <|bb_label := BL_Address (Imm64 0x40000Cw);
         bb_statements :=
           [BStmt_Observe 0 (BExp_Const (Imm1 1w))
              [BExp_Const (Imm64 0x40000Cw)] HD];
         bb_last_statement := BStmt_Halt (BExp_Const (Imm32 0x400000w))|>;
       <|bb_label := BL_Label "0x400000*";
         bb_statements :=
           [BStmt_Assert
              (BExp_BinPred BIExp_Equal (BExp_Const (Imm64 41w))
                 (BExp_Const (Imm64 41w)));
            BStmt_Assign (BVar "R2*" (BType_Imm Bit64))
              (BExp_Den (BVar "R2" (BType_Imm Bit64)));
            BStmt_Assign (BVar "R28*" (BType_Imm Bit64))
              (BExp_Den (BVar "R28" (BType_Imm Bit64)));
            BStmt_Assign (BVar "R1*" (BType_Imm Bit64))
              (BExp_Den (BVar "R1" (BType_Imm Bit64)));
            BStmt_Assign (BVar "R3*" (BType_Imm Bit64))
              (BExp_Den (BVar "R3" (BType_Imm Bit64)));
            BStmt_Assign (BVar "R5*" (BType_Imm Bit64))
              (BExp_Den (BVar "R5" (BType_Imm Bit64)));
            BStmt_Assign (BVar "R4*" (BType_Imm Bit64))
              (BExp_Den (BVar "R4" (BType_Imm Bit64)));
            BStmt_Assign (BVar "BS_addr_0" (BType_Imm Bit64))
              (BExp_Const (Imm64 0w));
            BStmt_Assign (BVar "BS_old_val_0" (BType_Imm Bit64))
              (BExp_Const (Imm64 0w));
            BStmt_Assign (BVar "BS_addr_1" (BType_Imm Bit64))
              (BExp_Const (Imm64 0w));
            BStmt_Assign (BVar "BS_old_val_1" (BType_Imm Bit64))
              (BExp_Const (Imm64 0w));
            BStmt_Assign (BVar "BS_addr_2" (BType_Imm Bit64))
              (BExp_Const (Imm64 0w));
            BStmt_Assign (BVar "BS_old_val_2" (BType_Imm Bit64))
              (BExp_Const (Imm64 0w));
            BStmt_Assign (BVar "BS_addr_3" (BType_Imm Bit64))
              (BExp_Const (Imm64 0w));
            BStmt_Assign (BVar "BS_old_val_3" (BType_Imm Bit64))
              (BExp_Const (Imm64 0w));
            BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 3w)))) (BExp_Const (Imm64 7w)))
                 (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 3w))))
                    (BExp_Const (Imm64 0xFFFFFFFFFFFFFFF7w)))
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Or
                       (BExp_BinPred BIExp_LessThan
                          (BExp_Const (Imm64 0x400000w))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_LeftShift
                                (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                                (BExp_Const (Imm64 3w)))))
                       (BExp_BinPred BIExp_LessOrEqual
                          (BExp_BinExp BIExp_Plus (BExp_Const (Imm64 8w))
                             (BExp_BinExp BIExp_Plus
                                (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                                (BExp_BinExp BIExp_LeftShift
                                   (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                                   (BExp_Const (Imm64 3w)))))
                          (BExp_Const (Imm64 0x400000w))))
                    (BExp_BinExp BIExp_Or
                       (BExp_BinPred BIExp_LessThan
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_LeftShift
                                (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                                (BExp_Const (Imm64 3w))))
                          (BExp_Const (Imm64 0x400000w)))
                       (BExp_BinPred BIExp_LessOrEqual
                          (BExp_Const (Imm64 0x40000Cw))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_LeftShift
                                (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                                (BExp_Const (Imm64 3w))))))));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0xFFCC0000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 3w)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_LeftShift
                          (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                          (BExp_Const (Imm64 3w))))
                    (BExp_Const (Imm64 0xFFCCAFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                 (BExp_BinExp BIExp_LeftShift
                    (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 3w)))] HD;
            BStmt_Assign (BVar "BS_addr_3" (BType_Imm Bit64))
              (BExp_Den (BVar "BS_addr_2" (BType_Imm Bit64)));
            BStmt_Assign (BVar "BS_old_val_3" (BType_Imm Bit64))
              (BExp_Den (BVar "BS_old_val_2" (BType_Imm Bit64)));
            BStmt_Assign (BVar "BS_addr_2" (BType_Imm Bit64))
              (BExp_Den (BVar "BS_addr_1" (BType_Imm Bit64)));
            BStmt_Assign (BVar "BS_old_val_2" (BType_Imm Bit64))
              (BExp_Den (BVar "BS_old_val_1" (BType_Imm Bit64)));
            BStmt_Assign (BVar "BS_addr_1" (BType_Imm Bit64))
              (BExp_Den (BVar "BS_addr_0" (BType_Imm Bit64)));
            BStmt_Assign (BVar "BS_old_val_1" (BType_Imm Bit64))
              (BExp_Den (BVar "BS_old_val_0" (BType_Imm Bit64)));
            BStmt_Assign (BVar "BS_addr_0" (BType_Imm Bit64))
              (BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                 (BExp_BinExp BIExp_LeftShift
                    (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                    (BExp_Const (Imm64 3w))));
            BStmt_Assign (BVar "BS_old_val_0" (BType_Imm Bit64))
              (BExp_Load (BExp_Den (BVar "MEM*" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 3w)))) BEnd_LittleEndian Bit64);
            BStmt_Assign (BVar "MEM*" (BType_Mem Bit64 Bit8))
              (BExp_Store (BExp_Den (BVar "MEM*" (BType_Mem Bit64 Bit8)))
                 (BExp_BinExp BIExp_Plus
                    (BExp_Den (BVar "R2*" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_LeftShift
                       (BExp_Den (BVar "R28*" (BType_Imm Bit64)))
                       (BExp_Const (Imm64 3w)))) BEnd_LittleEndian
                 (BExp_Den (BVar "R1*" (BType_Imm Bit64))))];
         bb_last_statement := BStmt_Jmp (BLE_Label (BL_Label "0x400004*"))|>;
       <|bb_label := BL_Label "0x400004*";
         bb_statements :=
           [BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R3*" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0xFFCC0000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R3*" (BType_Imm Bit64)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R3*" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0xFFCCAFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R3*" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R4*" (BType_Imm Bit64))
              (BExp_IfThenElse
                 (BExp_BinPred BIExp_Equal
                    (BExp_Den (BVar "BS_addr_0" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R3*" (BType_Imm Bit64)))))
                 (BExp_Den (BVar "BS_old_val_0" (BType_Imm Bit64)))
                 (BExp_IfThenElse
                    (BExp_BinPred BIExp_Equal
                       (BExp_Den (BVar "BS_addr_1" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                          (BExp_Den (BVar "R3*" (BType_Imm Bit64)))))
                    (BExp_Den (BVar "BS_old_val_1" (BType_Imm Bit64)))
                    (BExp_IfThenElse
                       (BExp_BinPred BIExp_Equal
                          (BExp_Den (BVar "BS_addr_2" (BType_Imm Bit64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                             (BExp_Den (BVar "R3*" (BType_Imm Bit64)))))
                       (BExp_Den (BVar "BS_old_val_2" (BType_Imm Bit64)))
                       (BExp_IfThenElse
                          (BExp_BinPred BIExp_Equal
                             (BExp_Den (BVar "BS_addr_3" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_Plus
                                (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                                (BExp_Den (BVar "R3*" (BType_Imm Bit64)))))
                          (BExp_Den (BVar "BS_old_val_3" (BType_Imm Bit64)))
                          (BExp_Load
                             (BExp_Den (BVar "MEM*" (BType_Mem Bit64 Bit8)))
                             (BExp_BinExp BIExp_Plus
                                (BExp_Den (BVar "R1*" (BType_Imm Bit64)))
                                (BExp_Den (BVar "R3*" (BType_Imm Bit64))))
                             BEnd_LittleEndian Bit64)))))];
         bb_last_statement := BStmt_Jmp (BLE_Label (BL_Label "0x400008*"))|>;
       <|bb_label := BL_Label "0x400008*";
         bb_statements :=
           [BStmt_Assert
              (BExp_BinPred BIExp_Equal
                 (BExp_BinExp BIExp_And
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R4*" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 7w))) (BExp_Const (Imm64 0w)));
            BStmt_Assert
              (BExp_BinExp BIExp_And
                 (BExp_BinPred BIExp_LessOrEqual
                    (BExp_Const (Imm64 0xFFCC0000w))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R4*" (BType_Imm Bit64)))))
                 (BExp_BinPred BIExp_LessThan
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R4*" (BType_Imm Bit64))))
                    (BExp_Const (Imm64 0xFFCCAFF0w))));
            BStmt_Observe 1 (BExp_Const (Imm1 1w))
              [BExp_BinExp BIExp_Plus
                 (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                 (BExp_Den (BVar "R4*" (BType_Imm Bit64)))] HD;
            BStmt_Assign (BVar "R6*" (BType_Imm Bit64))
              (BExp_IfThenElse
                 (BExp_BinPred BIExp_Equal
                    (BExp_Den (BVar "BS_addr_0" (BType_Imm Bit64)))
                    (BExp_BinExp BIExp_Plus
                       (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                       (BExp_Den (BVar "R4*" (BType_Imm Bit64)))))
                 (BExp_Den (BVar "BS_old_val_0" (BType_Imm Bit64)))
                 (BExp_IfThenElse
                    (BExp_BinPred BIExp_Equal
                       (BExp_Den (BVar "BS_addr_1" (BType_Imm Bit64)))
                       (BExp_BinExp BIExp_Plus
                          (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                          (BExp_Den (BVar "R4*" (BType_Imm Bit64)))))
                    (BExp_Den (BVar "BS_old_val_1" (BType_Imm Bit64)))
                    (BExp_IfThenElse
                       (BExp_BinPred BIExp_Equal
                          (BExp_Den (BVar "BS_addr_2" (BType_Imm Bit64)))
                          (BExp_BinExp BIExp_Plus
                             (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                             (BExp_Den (BVar "R4*" (BType_Imm Bit64)))))
                       (BExp_Den (BVar "BS_old_val_2" (BType_Imm Bit64)))
                       (BExp_IfThenElse
                          (BExp_BinPred BIExp_Equal
                             (BExp_Den (BVar "BS_addr_3" (BType_Imm Bit64)))
                             (BExp_BinExp BIExp_Plus
                                (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                                (BExp_Den (BVar "R4*" (BType_Imm Bit64)))))
                          (BExp_Den (BVar "BS_old_val_3" (BType_Imm Bit64)))
                          (BExp_Load
                             (BExp_Den (BVar "MEM*" (BType_Mem Bit64 Bit8)))
                             (BExp_BinExp BIExp_Plus
                                (BExp_Den (BVar "R5*" (BType_Imm Bit64)))
                                (BExp_Den (BVar "R4*" (BType_Imm Bit64))))
                             BEnd_LittleEndian Bit64)))))];
         bb_last_statement := BStmt_Jmp (BLE_Label (BL_Label "0x40000C*"))|>;
       <|bb_label := BL_Label "0x40000C*";
         bb_statements :=
           [BStmt_Assert
              (BExp_BinPred BIExp_Equal (BExp_Const (Imm64 42w))
                 (BExp_Const (Imm64 42w)))];
         bb_last_statement :=
           BStmt_Jmp (BLE_Label (BL_Address (Imm64 0x400004w)))|>]
:bir_val_t bir_program_t
``;

val prog_20_test =
  ("prog_20 - store-to-load forwarding bypass", prog_20,
     (prog_20_mem_address_pc,
      ``F``,
      prog_20_cache_tag_index,
      prog_20_cache_tag_only,
      prog_20_cache_index_only,
      prog_20_cache_tag_index_part,
      prog_20_cache_tag_index_part_page,
      prog_20_cache_speculation,
      prog_20_cache_speculation_first,
      prog_20_cache_st2ld_bypass,
      ``F``,
      ``F``)
  );
