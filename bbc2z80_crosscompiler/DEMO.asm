; ==============================================================================
; Generado automaticamente por bbc2z80.py desde DEMO.BAS
; Ensamblar con: z88dk-z80asm -b -m -oPROGRAM.COM salida.asm
; ==============================================================================

    ORG     0100h

REQ_GRX     EQU 0
REQ_SOUND   EQU 0
REQ_PPI     EQU 0
REQ_AGX     EQU 1

    CALL    RT_INIT
    LD      HL, DATA_START
    LD      (RT_DATA_PTR), HL
    JP      PROG_START

    INCLUDE "runtime.asm"

; ==============================================================================
; CODIGO COMPILADO
; ==============================================================================
PROG_START:
    ; [10] REM === DEMO MVP bbc2z80.py ===
    ; REM === DEMO MVP bbc2z80.py ===
    ; [20] REM INSTALL "LIBTEST.BAS" (incluida estaticamente)
    ; REM INSTALL "LIBTEST.BAS" (incluida estaticamente)
    ; [30] DIM buf% 15
    LD      HL, BUF_buf_i
    LD      (V_buf_i), HL
    ; [40] G% = 153
    LD      HL, 00099h
    LD      (V_G_i), HL
    ; [50] s% = 0
    LD      HL, 0
    LD      (V_s_i), HL
    ; [60] FOR i% = 1 TO 10
    LD      HL, 1
    LD      (V_i_i), HL
    LD      HL, 0000Ah
    LD      (V___fe_FOR_1), HL
_FOR_1:
    ; [70] s% = s% + i%
    LD      HL, (V_s_i)
    PUSH    HL
    LD      HL, (V_i_i)
    POP     DE
    ADD     HL, DE
    LD      (V_s_i), HL
    ; [80] NEXT i%
    LD      HL, (V_i_i)
    INC     HL
    LD      (V_i_i), HL
    LD      DE, (V___fe_FOR_1)
    CALL    RT_CMP_LE
    LD      A, H
    OR      L
    JP      NZ, _FOR_1
_ENDF_2:
    ; [90] REM Prueba LOCAL y PROC desde INSTALL
    ; REM Prueba LOCAL y PROC desde INSTALL
    ; [100] k% = 99
    LD      HL, 00063h
    LD      (V_k_i), HL
    ; [110] PROCtest_local(7)
    LD      HL, (V_v_i)
    PUSH    HL
    LD      HL, 7
    PUSH    HL
    POP     HL
    LD      (V_v_i), HL
    CALL    PROC_test_local
    POP     HL
    LD      (V_v_i), HL
    ; [120] PROCdouble(21)
    LD      HL, (V_n_i)
    PUSH    HL
    LD      HL, 00015h
    PUSH    HL
    POP     HL
    LD      (V_n_i), HL
    CALL    PROC_double
    POP     HL
    LD      (V_n_i), HL
    ; [130] f% = FNadd3(10, 20, 30)
    LD      HL, (V_a_i)
    PUSH    HL
    LD      HL, (V_b_i)
    PUSH    HL
    LD      HL, (V_c_i)
    PUSH    HL
    LD      HL, 0000Ah
    PUSH    HL
    LD      HL, 00014h
    PUSH    HL
    LD      HL, 0001Eh
    PUSH    HL
    POP     HL
    LD      (V_c_i), HL
    POP     HL
    LD      (V_b_i), HL
    POP     HL
    LD      (V_a_i), HL
    CALL    FN_add3
    EX      DE, HL
    POP     HL
    LD      (V_c_i), HL
    POP     HL
    LD      (V_b_i), HL
    POP     HL
    LD      (V_a_i), HL
    EX      DE, HL
    LD      (V_f_i), HL
    ; [140] REM Prueba DATA / READ / RESTORE + ? / !
    ; REM Prueba DATA / READ / RESTORE + ? / !
    ; [150] RESTORE 400
    LD      HL, DATA_L400
    LD      (RT_DATA_PTR), HL
    ; [160] READ a%, b%, c%
    LD      HL, (RT_DATA_PTR)
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (RT_DATA_PTR), HL
    EX      DE, HL
    LD      (V_a_i), HL
    LD      HL, (RT_DATA_PTR)
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (RT_DATA_PTR), HL
    EX      DE, HL
    LD      (V_b_i), HL
    LD      HL, (RT_DATA_PTR)
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    INC     HL
    LD      (RT_DATA_PTR), HL
    EX      DE, HL
    LD      (V_c_i), HL
    ; [170] buf%?0 = a% : buf%?1 = 77 : buf%!2 = -1234
    LD      HL, (V_buf_i)
    PUSH    HL
    LD      HL, (V_a_i)
    POP     DE
    LD      A, L
    LD      (DE), A
    LD      HL, (V_buf_i)
    LD      DE, 1
    ADD     HL, DE
    PUSH    HL
    LD      HL, 0004Dh
    POP     DE
    LD      A, L
    LD      (DE), A
    LD      HL, (V_buf_i)
    LD      DE, 2
    ADD     HL, DE
    PUSH    HL
    LD      HL, 0FB2Eh
    POP     DE
    EX      DE, HL
    LD      (HL), E
    INC     HL
    LD      (HL), D
    ; [180] r0% = buf%?0 + buf%?1
    LD      HL, (V_buf_i)
    LD      L, (HL)
    LD      H, 0
    PUSH    HL
    LD      HL, (V_buf_i)
    LD      DE, 1
    ADD     HL, DE
    LD      L, (HL)
    LD      H, 0
    POP     DE
    ADD     HL, DE
    LD      (V_r0_i), HL
    ; [190] r1% = buf%!2
    LD      HL, (V_buf_i)
    LD      DE, 2
    ADD     HL, DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    EX      DE, HL
    LD      (V_r1_i), HL
    ; [200] REM Prueba DIV, MOD, <<, >>, ABS, SGN, INKEY, SYS
    ; REM Prueba DIV, MOD, <<, >>, ABS, SGN, INKEY, SYS
    ; [210] q% = (-17) DIV 5 : m% = (-17) MOD 5
    LD      HL, 0FFFDh
    LD      (V_q_i), HL
    LD      HL, 0FFFEh
    LD      (V_m_i), HL
    ; [220] sh% = (5 << 2) + (64 >> 3)
    LD      HL, 0001Ch
    LD      (V_sh_i), HL
    ; [230] ab% = ABS(-42) + SGN(-9)
    LD      HL, 00029h
    LD      (V_ab_i), HL
    ; [240] IF k% = 99 AND res% = 42 THEN ok% = 1 ELSE ok% = 0
    LD      HL, (V_k_i)
    PUSH    HL
    LD      HL, 00063h
    POP     DE
    EX      DE, HL
    CALL    RT_CMP_EQ
    PUSH    HL
    LD      HL, (V_res_i)
    PUSH    HL
    LD      HL, 0002Ah
    POP     DE
    EX      DE, HL
    CALL    RT_CMP_EQ
    POP     DE
    LD      A, L
    AND     E
    LD      L, A
    LD      A, H
    AND     D
    LD      H, A
    LD      A, H
    OR      L
    JP      Z, _ELSE_3
    LD      HL, 1
    LD      (V_ok_i), HL
    JP      _ENDIF_4
_ELSE_3:
    LD      HL, 0
    LD      (V_ok_i), HL
_ENDIF_4:
    ; [250] IF INKEY(-99) THEN sp% = 1 ELSE sp% = 0
    LD      A, (0FBEDh)
    AND     1
    LD      HL, 0FFFFh
    JR      Z, _IKF_7
    INC     HL
_IKF_7:
    LD      A, H
    OR      L
    JP      Z, _ELSE_5
    LD      HL, 1
    LD      (V_sp_i), HL
    JP      _ENDIF_6
_ELSE_5:
    LD      HL, 0
    LD      (V_sp_i), HL
_ENDIF_6:
    ; [260] SYS G%, 35, 0 TO rnd%
    LD      HL, 0
    LD      (RT_SCRAP + 0), HL
    LD      HL, (V_G_i)
    PUSH    HL
    LD      HL, 00023h
    POP     DE
    LD      D, E
    LD      E, L
    CALL    RT_EXTBIO
    LD      HL, (RT_SCRAP + 0)
    LD      (V_rnd_i), HL
    ; [270] PRINT "SUM="; s%; " K="; k%; " RES="; res%; " FN="; f%
    LD      HL, STR_1
    CALL    RT_PRINT_STR
    LD      HL, (V_s_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_2
    CALL    RT_PRINT_STR
    LD      HL, (V_k_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_3
    CALL    RT_PRINT_STR
    LD      HL, (V_res_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_4
    CALL    RT_PRINT_STR
    LD      HL, (V_f_i)
    CALL    RT_PRINT_INT
    CALL    RT_PRINT_CRLF
    ; [280] PRINT "Q="; q%; " M="; m%; " SH="; sh%; " AB="; ab%
    LD      HL, STR_5
    CALL    RT_PRINT_STR
    LD      HL, (V_q_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_6
    CALL    RT_PRINT_STR
    LD      HL, (V_m_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_7
    CALL    RT_PRINT_STR
    LD      HL, (V_sh_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_8
    CALL    RT_PRINT_STR
    LD      HL, (V_ab_i)
    CALL    RT_PRINT_INT
    CALL    RT_PRINT_CRLF
    ; [290] PRINT "R0="; r0%; " R1="; r1%; " OK="; ok%; " RND="; rnd%
    LD      HL, STR_9
    CALL    RT_PRINT_STR
    LD      HL, (V_r0_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_10
    CALL    RT_PRINT_STR
    LD      HL, (V_r1_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_11
    CALL    RT_PRINT_STR
    LD      HL, (V_ok_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_12
    CALL    RT_PRINT_STR
    LD      HL, (V_rnd_i)
    CALL    RT_PRINT_INT
    CALL    RT_PRINT_CRLF
    ; [300] END
    JP      RT_EXIT
    ; [310] DEF PROCtest_local(v%)

; --- PROCtest_local ---
PROC_test_local:
    ; [320] LOCAL k%
    LD      HL, (V_k_i)
    PUSH    HL
    ; [330] IF v% = 0 THEN ENDPROC
    LD      HL, (V_v_i)
    LD      A, H
    OR      L
    JP      NZ, _ENDIF_9
    POP     HL
    LD      (V_k_i), HL
    RET
_ENDIF_9:
    ; [340] k% = v% * 3
    LD      HL, (V_v_i)
    PUSH    HL
    LD      HL, 3
    POP     DE
    CALL    RT_MUL16
    LD      (V_k_i), HL
    ; [350] tmp% = k%
    LD      HL, (V_k_i)
    LD      (V_tmp_i), HL
    ; [360] ENDPROC
    POP     HL
    LD      (V_k_i), HL
    RET
    ; [1000] DEF PROCdouble(n%)

; --- PROCdouble ---
PROC_double:
    ; [1010] res% = n% * 2
    LD      HL, (V_n_i)
    ADD     HL, HL
    LD      (V_res_i), HL
    ; [1020] ENDPROC
    RET
; [Eliminado codigo muerto: PROC:unused]
    ; [1060] DEF FNadd3(a%, b%, c%)

; --- FNadd3 ---
FN_add3:
    ; [1070] = a% + b% + c%
    LD      HL, (V_a_i)
    PUSH    HL
    LD      HL, (V_b_i)
    POP     DE
    ADD     HL, DE
    PUSH    HL
    LD      HL, (V_c_i)
    POP     DE
    ADD     HL, DE
    RET
; [Eliminado codigo muerto: FN:dead]
    JP      RT_EXIT

; --- Cadenas literales ---
STR_1:    DEFM "SUM=", 0
STR_2:    DEFM " K=", 0
STR_3:    DEFM " RES=", 0
STR_4:    DEFM " FN=", 0
STR_5:    DEFM "Q=", 0
STR_6:    DEFM " M=", 0
STR_7:    DEFM " SH=", 0
STR_8:    DEFM " AB=", 0
STR_9:    DEFM "R0=", 0
STR_10:    DEFM " R1=", 0
STR_11:    DEFM " OK=", 0
STR_12:    DEFM " RND=", 0

; --- Tabla DATA (16 bits por elemento) ---
DATA_START:
DATA_L400:
    DEFW    0000Ch, 0FFDEh, 00038h

; --- Variables estaticas de 16 bits ---
V_G_i:    DEFW 0
V___fe_FOR_1:    DEFW 0
V_a_i:    DEFW 0
V_ab_i:    DEFW 0
V_b_i:    DEFW 0
V_buf_i:    DEFW 0
V_c_i:    DEFW 0
V_f_i:    DEFW 0
V_i_i:    DEFW 0
V_k_i:    DEFW 0
V_m_i:    DEFW 0
V_n_i:    DEFW 0
V_ok_i:    DEFW 0
V_q_i:    DEFW 0
V_r0_i:    DEFW 0
V_r1_i:    DEFW 0
V_res_i:    DEFW 0
V_rnd_i:    DEFW 0
V_s_i:    DEFW 0
V_sh_i:    DEFW 0
V_sp_i:    DEFW 0
V_tmp_i:    DEFW 0
V_v_i:    DEFW 0

; --- Buffers DIM estaticos ---
BUF_buf_i:    DEFS 16, 0

