; ==============================================================================
; Generado automaticamente por bbc2z80.py v0.2 desde DEMO2.BAS
; Ensamblar con: z88dk-z80asm -b -m -oPROGRAM.COM salida.asm
; ==============================================================================

    ORG     0100h

REQ_GRX     EQU 0
REQ_SOUND   EQU 0
REQ_PPI     EQU 0
REQ_AGX     EQU 0
REQ_STR     EQU 1
REQ_FLOAT   EQU 1
STR_SIZE    EQU 80

    CALL    RT_INIT
    LD      HL, DATA_START
    LD      (RT_DATA_PTR), HL
    JP      PROG_START

    INCLUDE "runtime.asm"
    INCLUDE "runtime_str.asm"
    INCLUDE "runtime_fp.asm"
    INCLUDE "math.asm"

; ==============================================================================
; CODIGO COMPILADO
; ==============================================================================
PROG_START:
    ; [10] REM === DEMO2.BAS - Test integral bbc2z80 v0.2 ===
    ; REM === DEMO2.BAS - Test integral bbc2z80 v0.2 ===
    ; [20] DIM arr%(5), mat%(2, 2), tbl(3), names$(2), buf% 31
    LD      HL, BUF_buf_i
    LD      (V_buf_i), HL
    ; [30] REM --- 1. Arrays 1D y 2D enteros + READ directo a array ---
    ; REM --- 1. Arrays 1D y 2D enteros + READ directo a array ---
    ; [40] RESTORE 900
    LD      HL, DATA_L900
    LD      (RT_DATA_PTR), HL
    ; [50] FOR i% = 0 TO 3 : READ arr%(i%) : NEXT
    LD      HL, 0
    LD      (V_i_i), HL
    LD      HL, 3
    LD      (V___fe_FOR_1_i), HL
_FOR_1:
    LD      HL, (V_i_i)
    ADD     HL, HL
    LD      DE, ARR_arr_i
    ADD     HL, DE
    PUSH    HL
    CALL    RT_READ_INT
    POP     DE
    EX      DE, HL
    LD      (HL), E
    INC     HL
    LD      (HL), D
    LD      HL, (V_i_i)
    INC     HL
    LD      (V_i_i), HL
    LD      DE, (V___fe_FOR_1_i)
    CALL    RT_CMP_LE
    LD      A, H
    OR      L
    JP      NZ, _FOR_1
_ENDF_2:
    ; [60] FOR r% = 0 TO 2
    LD      HL, 0
    LD      (V_r_i), HL
    LD      HL, 2
    LD      (V___fe_FOR_3_i), HL
_FOR_3:
    ; [70] FOR c% = 0 TO 2
    LD      HL, 0
    LD      (V_c_i), HL
    LD      HL, 2
    LD      (V___fe_FOR_5_i), HL
_FOR_5:
    ; [80] mat%(r%, c%) = r% * 10 + c%
    LD      HL, (V_r_i)
    LD      DE, 3
    CALL    RT_MUL16
    PUSH    HL
    LD      HL, (V_c_i)
    POP     DE
    ADD     HL, DE
    ADD     HL, HL
    LD      DE, ARR_mat_i
    ADD     HL, DE
    PUSH    HL
    LD      HL, (V_r_i)
    PUSH    HL
    LD      HL, 000Ah
    POP     DE
    CALL    RT_MUL16
    PUSH    HL
    LD      HL, (V_c_i)
    POP     DE
    ADD     HL, DE
    POP     DE
    EX      DE, HL
    LD      (HL), E
    INC     HL
    LD      (HL), D
    ; [90] NEXT
    LD      HL, (V_c_i)
    INC     HL
    LD      (V_c_i), HL
    LD      DE, (V___fe_FOR_5_i)
    CALL    RT_CMP_LE
    LD      A, H
    OR      L
    JP      NZ, _FOR_5
_ENDF_6:
    ; [100] NEXT
    LD      HL, (V_r_i)
    INC     HL
    LD      (V_r_i), HL
    LD      DE, (V___fe_FOR_3_i)
    CALL    RT_CMP_LE
    LD      A, H
    OR      L
    JP      NZ, _FOR_3
_ENDF_4:
    ; [110] PRINT "ARR="; arr%(0); ","; arr%(3); " MAT="; mat%(2, 1)
    LD      HL, STR_1
    CALL    RT_PRINT_STR
    LD      HL, 0
    ADD     HL, HL
    LD      DE, ARR_arr_i
    ADD     HL, DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    EX      DE, HL
    CALL    RT_PRINT_INT
    LD      HL, STR_2
    CALL    RT_PRINT_STR
    LD      HL, 3
    ADD     HL, HL
    LD      DE, ARR_arr_i
    ADD     HL, DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    EX      DE, HL
    CALL    RT_PRINT_INT
    LD      HL, STR_3
    CALL    RT_PRINT_STR
    LD      HL, 2
    LD      DE, 3
    CALL    RT_MUL16
    PUSH    HL
    LD      HL, 1
    POP     DE
    ADD     HL, DE
    ADD     HL, HL
    LD      DE, ARR_mat_i
    ADD     HL, DE
    LD      E, (HL)
    INC     HL
    LD      D, (HL)
    EX      DE, HL
    CALL    RT_PRINT_INT
    CALL    RT_PRINT_CRLF
    ; [120] REM --- 2. CASE OF (entero multivalor + string) y bloque IF/ENDIF ---
    ; REM --- 2. CASE OF (entero multivalor + string) y bloque IF/ENDIF ---
    ; [130] cs% = 0
    LD      HL, 0
    LD      (V_cs_i), HL
    ; [140] FOR i% = 1 TO 5
    LD      HL, 1
    LD      (V_i_i), HL
    LD      HL, 5
    LD      (V___fe_FOR_7_i), HL
_FOR_7:
    ; [150] CASE i% OF
    LD      HL, (V_i_i)
    LD      (V___cs9_i), HL
    ; [160] WHEN 1, 2
    LD      HL, (V___cs9_i)
    PUSH    HL
    LD      HL, 1
    POP     DE
    OR      A
    SBC     HL, DE
    JP      Z, _WHNB_10
    LD      HL, (V___cs9_i)
    PUSH    HL
    LD      HL, 2
    POP     DE
    OR      A
    SBC     HL, DE
    JP      Z, _WHNB_10
    JP      _WHNN_11
_WHNB_10:
    ; [170] cs% = cs% + 10
    LD      HL, (V_cs_i)
    LD      DE, 000Ah
    ADD     HL, DE
    LD      (V_cs_i), HL
    ; [180] WHEN 3 : cs% = cs% + 100
    JP      _ENDC_9
_WHNN_11:
    LD      HL, (V___cs9_i)
    PUSH    HL
    LD      HL, 3
    POP     DE
    OR      A
    SBC     HL, DE
    JP      Z, _WHNB_12
    JP      _WHNN_13
_WHNB_12:
    LD      HL, (V_cs_i)
    LD      DE, 0064h
    ADD     HL, DE
    LD      (V_cs_i), HL
    ; [190] OTHERWISE
    JP      _ENDC_9
_WHNN_13:
    ; [200] cs% = cs% + 1
    LD      HL, (V_cs_i)
    INC     HL
    LD      (V_cs_i), HL
    ; [210] ENDCASE
_ENDC_9:
    ; [220] NEXT
    LD      HL, (V_i_i)
    INC     HL
    LD      (V_i_i), HL
    LD      DE, (V___fe_FOR_7_i)
    CALL    RT_CMP_LE
    LD      A, H
    OR      L
    JP      NZ, _FOR_7
_ENDF_8:
    ; [230] cmd$ = "RUN"
    LD      HL, STR_4
    LD      DE, S_cmd_s
    CALL    RT_STR_CPY
    ; [240] CASE cmd$ OF
    LD      HL, S_cmd_s
    LD      DE, S___cs14_s
    CALL    RT_STR_CPY
    ; [250] WHEN "STOP", "END" : ok% = 0
    LD      HL, STR_5
    LD      DE, S___cs14_s
    CALL    RT_STR_CMP_RAW
    JP      Z, _WHNB_15
    LD      HL, STR_6
    LD      DE, S___cs14_s
    CALL    RT_STR_CMP_RAW
    JP      Z, _WHNB_15
    JP      _WHNN_16
_WHNB_15:
    LD      HL, 0
    LD      (V_ok_i), HL
    ; [260] WHEN "GO", "RUN"
    JP      _ENDC_14
_WHNN_16:
    LD      HL, STR_7
    LD      DE, S___cs14_s
    CALL    RT_STR_CMP_RAW
    JP      Z, _WHNB_17
    LD      HL, STR_4
    LD      DE, S___cs14_s
    CALL    RT_STR_CMP_RAW
    JP      Z, _WHNB_17
    JP      _WHNN_18
_WHNB_17:
    ; [270] IF cs% = 122 THEN
    LD      HL, (V_cs_i)
    PUSH    HL
    LD      HL, 007Ah
    POP     DE
    EX      DE, HL
    CALL    RT_CMP_EQ
    LD      A, H
    OR      L
    JP      Z, _BELS_19
    ; [280] ok% = 1
    LD      HL, 1
    LD      (V_ok_i), HL
    ; [290] ELSE
    JP      _BEND_20
_BELS_19:
    ; [300] ok% = 0
    LD      HL, 0
    LD      (V_ok_i), HL
    ; [310] ENDIF
_BEND_20:
    ; [320] OTHERWISE : ok% = -1
    JP      _ENDC_14
_WHNN_18:
    LD      HL, 0FFFFh
    LD      (V_ok_i), HL
    ; [330] ENDCASE
_ENDC_14:
    ; [340] PRINT "CASE="; cs%; " OK="; ok%
    LD      HL, STR_8
    CALL    RT_PRINT_STR
    LD      HL, (V_cs_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_9
    CALL    RT_PRINT_STR
    LD      HL, (V_ok_i)
    CALL    RT_PRINT_INT
    CALL    RT_PRINT_CRLF
    ; [350] REM --- 3. Cadenas ($): +, LEN, ASC, VAL, CHR$, STR$, LEFT/RIGHT/MID, INSTR, STRING$, $buf% ---
    ; REM --- 3. Cadenas ($): +, LEN, ASC, VAL, CHR$, STR$, LEFT/RIGHT/MID, INSTR, STRING$, $buf% ---
    ; [360] a$ = "MSX" : b$ = "2+"
    LD      HL, STR_10
    LD      DE, S_a_s
    CALL    RT_STR_CPY
    LD      HL, STR_11
    LD      DE, S_b_s
    CALL    RT_STR_CPY
    ; [370] c$ = a$ + b$ + CHR$(33)
    LD      HL, S_a_s
    PUSH    HL
    LD      HL, S_b_s
    POP     DE
    CALL    RT_STR_CAT
    PUSH    HL
    LD      HL, 0021h
    CALL    RT_STR_CHR
    POP     DE
    CALL    RT_STR_CAT
    LD      DE, S_c_s
    CALL    RT_STR_CPY
    ; [380] names$(1) = LEFT$(c$, 3) + "-" + RIGHT$(c$, 3)
    LD      HL, 1
    LD      DE, 0050h
    CALL    RT_MUL16
    LD      DE, ARR_names_s
    ADD     HL, DE
    PUSH    HL
    LD      HL, S_c_s
    PUSH    HL
    LD      HL, 3
    POP     DE
    CALL    RT_STR_LEFT
    PUSH    HL
    LD      HL, STR_12
    POP     DE
    CALL    RT_STR_CAT
    PUSH    HL
    LD      HL, S_c_s
    PUSH    HL
    LD      HL, 3
    POP     DE
    CALL    RT_STR_RIGHT
    POP     DE
    CALL    RT_STR_CAT
    POP     DE
    CALL    RT_STR_CPY
    ; [390] m$ = MID$(c$, 2, 3)
    LD      HL, S_c_s
    PUSH    HL
    LD      HL, 2
    PUSH    HL
    LD      HL, 3
    POP     BC
    POP     DE
    CALL    RT_STR_MID
    LD      DE, S_m_s
    CALL    RT_STR_CPY
    ; [400] p% = INSTR(c$, "2+")
    LD      HL, S_c_s
    PUSH    HL
    LD      HL, STR_11
    PUSH    HL
    LD      BC, 1
    POP     HL
    POP     DE
    CALL    RT_STR_INSTR
    LD      (V_p_i), HL
    ; [410] rep$ = STRING$(4, "*")
    LD      HL, STR_13
    PUSH    HL
    LD      HL, 4
    POP     DE
    CALL    RT_STR_REP
    LD      DE, S_rep_s
    CALL    RT_STR_CPY
    ; [420] hx$ = STR$~255 : dc$ = STR$(-42)
    LD      HL, 00FFh
    CALL    RT_STR_HEX
    LD      DE, S_hx_s
    CALL    RT_STR_CPY
    LD      HL, 0FFD6h
    CALL    RT_STR_INT
    LD      DE, S_dc_s
    CALL    RT_STR_CPY
    ; [430] vi% = VAL("&1A") + VAL("10")
    LD      HL, STR_14
    CALL    RT_FP_VAL
    CALL    RT_FP_PUSH
    LD      HL, STR_15
    CALL    RT_FP_VAL
    LD      A, 11
    CALL    RT_FP_BIN
    CALL    RT_FP_TO_INT
    LD      (V_vi_i), HL
    ; [440] $buf% = "DOS2" : rd$ = $buf%
    LD      HL, (V_buf_i)
    PUSH    HL
    LD      HL, STR_16
    POP     DE
    CALL    RT_STR_TO_CR
    LD      HL, (V_buf_i)
    CALL    RT_STR_FROM_CR
    LD      DE, S_rd_s
    CALL    RT_STR_CPY
    ; [450] RESTORE 910 : READ s0$, s1$
    LD      HL, DATA_L910
    LD      (RT_DATA_PTR), HL
    LD      DE, S_s0_s
    CALL    RT_READ_STR
    LD      DE, S_s1_s
    CALL    RT_READ_STR
    ; [460] PRINT "STR="; c$; " N1="; names$(1); " MID="; m$; " P="; p%
    LD      HL, STR_17
    CALL    RT_PRINT_STR
    LD      HL, S_c_s
    CALL    RT_PRINT_STR
    LD      HL, STR_18
    CALL    RT_PRINT_STR
    LD      HL, 1
    LD      DE, 0050h
    CALL    RT_MUL16
    LD      DE, ARR_names_s
    ADD     HL, DE
    CALL    RT_PRINT_STR
    LD      HL, STR_19
    CALL    RT_PRINT_STR
    LD      HL, S_m_s
    CALL    RT_PRINT_STR
    LD      HL, STR_20
    CALL    RT_PRINT_STR
    LD      HL, (V_p_i)
    CALL    RT_PRINT_INT
    CALL    RT_PRINT_CRLF
    ; [470] PRINT "REP="; rep$; " HX="; hx$; " DC="; dc$; " VI="; vi%; " CR="; rd$; " D="; s0$; s1$
    LD      HL, STR_21
    CALL    RT_PRINT_STR
    LD      HL, S_rep_s
    CALL    RT_PRINT_STR
    LD      HL, STR_22
    CALL    RT_PRINT_STR
    LD      HL, S_hx_s
    CALL    RT_PRINT_STR
    LD      HL, STR_23
    CALL    RT_PRINT_STR
    LD      HL, S_dc_s
    CALL    RT_PRINT_STR
    LD      HL, STR_24
    CALL    RT_PRINT_STR
    LD      HL, (V_vi_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_25
    CALL    RT_PRINT_STR
    LD      HL, S_rd_s
    CALL    RT_PRINT_STR
    LD      HL, STR_26
    CALL    RT_PRINT_STR
    LD      HL, S_s0_s
    CALL    RT_PRINT_STR
    LD      HL, S_s1_s
    CALL    RT_PRINT_STR
    CALL    RT_PRINT_CRLF
    ; [480] REM --- 4. Coma flotante 40-bit (math.asm FPP): PI, SIN, SQR, /, INT, tabla NDRIVER ---
    ; REM --- 4. Coma flotante 40-bit (math.asm FPP): PI, SIN, SQR, /, INT, tabla NDRIVER ---
    ; [490] x = SIN(PI / 6)
    LD      A, 35
    CALL    FPP
    CALL    RT_FP_PUSH
    LD      HL, 6
    CALL    RT_INT_TO_FP
    LD      A, 15
    CALL    RT_FP_BIN
    LD      A, 29
    CALL    FPP
    LD      IX, F_x
    CALL    RT_FP_STORE
    ; [500] y = SQR(2)
    LD      HL, 2
    CALL    RT_INT_TO_FP
    LD      A, 30
    CALL    FPP
    LD      IX, F_y
    CALL    RT_FP_STORE
    ; [510] tbl(0) = 1.5 : tbl(1) = tbl(0) * 2.0 + 0.25
    LD      HL, 0
    LD      D, H
    LD      E, L
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, DE
    LD      DE, ARR_tbl
    ADD     HL, DE
    PUSH    HL
    LD      IX, FLT_1
    CALL    RT_FP_LOAD
    POP     IX
    CALL    RT_FP_STORE
    LD      HL, 1
    LD      D, H
    LD      E, L
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, DE
    LD      DE, ARR_tbl
    ADD     HL, DE
    PUSH    HL
    LD      HL, 0
    LD      D, H
    LD      E, L
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, DE
    LD      DE, ARR_tbl
    ADD     HL, DE
    PUSH    HL
    POP     IX
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, FLT_2
    CALL    RT_FP_LOAD
    LD      A, 10
    CALL    RT_FP_BIN
    CALL    RT_FP_PUSH
    LD      IX, FLT_3
    CALL    RT_FP_LOAD
    LD      A, 11
    CALL    RT_FP_BIN
    POP     IX
    CALL    RT_FP_STORE
    ; [520] z% = 30
    LD      HL, 001Eh
    LD      (V_z_i), HL
    ; [530] d = 5.4 - 4.35 * z% / 63
    LD      IX, FLT_4
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, FLT_5
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      HL, (V_z_i)
    CALL    RT_INT_TO_FP
    LD      A, 10
    CALL    RT_FP_BIN
    CALL    RT_FP_PUSH
    LD      HL, 003Fh
    CALL    RT_INT_TO_FP
    LD      A, 15
    CALL    RT_FP_BIN
    LD      A, 13
    CALL    RT_FP_BIN
    LD      IX, F_d
    CALL    RT_FP_STORE
    ; [540] t = (1 / d - 1 / 5.4) / (1 / 1.05 - 1 / 5.4)
    LD      HL, 1
    CALL    RT_INT_TO_FP
    CALL    RT_FP_PUSH
    LD      IX, F_d
    CALL    RT_FP_LOAD
    LD      A, 15
    CALL    RT_FP_BIN
    CALL    RT_FP_PUSH
    LD      IX, FLT_6
    CALL    RT_FP_LOAD
    LD      A, 13
    CALL    RT_FP_BIN
    CALL    RT_FP_PUSH
    LD      IX, FLT_7
    CALL    RT_FP_LOAD
    LD      A, 15
    CALL    RT_FP_BIN
    LD      IX, F_t
    CALL    RT_FP_STORE
    ; [550] u = (63 - z%) / 63
    LD      HL, 003Fh
    PUSH    HL
    LD      HL, (V_z_i)
    POP     DE
    EX      DE, HL
    OR      A
    SBC     HL, DE
    CALL    RT_INT_TO_FP
    CALL    RT_FP_PUSH
    LD      HL, 003Fh
    CALL    RT_INT_TO_FP
    LD      A, 15
    CALL    RT_FP_BIN
    LD      IX, F_u
    CALL    RT_FP_STORE
    ; [560] yt% = INT(17 + t * 138 + .5)
    LD      HL, 0011h
    CALL    RT_INT_TO_FP
    CALL    RT_FP_PUSH
    LD      IX, F_t
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      HL, 008Ah
    CALL    RT_INT_TO_FP
    LD      A, 10
    CALL    RT_FP_BIN
    LD      A, 11
    CALL    RT_FP_BIN
    CALL    RT_FP_PUSH
    LD      IX, FLT_8
    CALL    RT_FP_LOAD
    LD      A, 11
    CALL    RT_FP_BIN
    CALL    RT_FP_FLOOR
    LD      (V_yt_i), HL
    ; [570] cf% = INT(76 * u * SQR(u) + .5)
    LD      HL, 004Ch
    CALL    RT_INT_TO_FP
    CALL    RT_FP_PUSH
    LD      IX, F_u
    CALL    RT_FP_LOAD
    LD      A, 10
    CALL    RT_FP_BIN
    CALL    RT_FP_PUSH
    LD      IX, F_u
    CALL    RT_FP_LOAD
    LD      A, 30
    CALL    FPP
    LD      A, 10
    CALL    RT_FP_BIN
    CALL    RT_FP_PUSH
    LD      IX, FLT_8
    CALL    RT_FP_LOAD
    LD      A, 11
    CALL    RT_FP_BIN
    CALL    RT_FP_FLOOR
    LD      (V_cf_i), HL
    ; [580] vf = VAL("3.5") * 2.0
    LD      HL, STR_27
    CALL    RT_FP_VAL
    CALL    RT_FP_PUSH
    LD      IX, FLT_2
    CALL    RT_FP_LOAD
    LD      A, 10
    CALL    RT_FP_BIN
    LD      IX, F_vf
    CALL    RT_FP_STORE
    ; [590] IF vf > 6.9 AND x > 0.49 THEN fok% = 1 ELSE fok% = 0
    LD      IX, F_vf
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, FLT_9
    CALL    RT_FP_LOAD
    LD      A, 12
    CALL    RT_FP_CMP
    PUSH    HL
    LD      IX, F_x
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, FLT_10
    CALL    RT_FP_LOAD
    LD      A, 12
    CALL    RT_FP_CMP
    POP     DE
    LD      A, L
    AND     E
    LD      L, A
    LD      A, H
    AND     D
    LD      H, A
    LD      A, H
    OR      L
    JP      Z, _ELSE_21
    LD      HL, 1
    LD      (V_fok_i), HL
    JP      _ENDIF_22
_ELSE_21:
    LD      HL, 0
    LD      (V_fok_i), HL
_ENDIF_22:
    ; [600] REM Prueba FOR flotante + FN flotante + FN string + LOCAL string
    ; REM Prueba FOR flotante + FN flotante + FN string + LOCAL string
    ; [610] fsum = 0.0
    LD      IX, FLT_11
    CALL    RT_FP_LOAD
    LD      IX, F_fsum
    CALL    RT_FP_STORE
    ; [620] FOR k = 0.0 TO 1.0 STEP 0.5
    LD      IX, FLT_11
    CALL    RT_FP_LOAD
    LD      IX, F_k
    CALL    RT_FP_STORE
    LD      IX, FLT_12
    CALL    RT_FP_LOAD
    LD      IX, F___fe_FOR_23
    CALL    RT_FP_STORE
    LD      IX, FLT_8
    CALL    RT_FP_LOAD
    LD      IX, F___fs_FOR_23
    CALL    RT_FP_STORE
_FOR_23:
    ; [630] fsum = fsum + k
    LD      IX, F_fsum
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, F_k
    CALL    RT_FP_LOAD
    LD      A, 11
    CALL    RT_FP_BIN
    LD      IX, F_fsum
    CALL    RT_FP_STORE
    ; [640] NEXT
    LD      IX, F_k
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, F___fs_FOR_23
    CALL    RT_FP_LOAD
    LD      A, 11
    CALL    RT_FP_BIN
    LD      IX, F_k
    CALL    RT_FP_STORE
    CALL    RT_FP_PUSH
    LD      IX, F___fe_FOR_23
    CALL    RT_FP_LOAD
    LD      A, 5
    CALL    RT_FP_CMP
    LD      A, H
    OR      L
    JP      NZ, _FOR_23
_ENDF_24:
    ; [650] f2 = FNhip(3.0, 4.0)
    LD      IX, F_a
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, F_b
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, FLT_13
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, FLT_14
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    CALL    RT_FP_POP_HL
    LD      IX, F_b
    CALL    RT_FP_STORE
    CALL    RT_FP_POP_HL
    LD      IX, F_a
    CALL    RT_FP_STORE
    CALL    FN_hip
    LD      IX, F___fn_rf
    CALL    RT_FP_STORE
    CALL    RT_FP_POP_HL
    LD      IX, F_b
    CALL    RT_FP_STORE
    CALL    RT_FP_POP_HL
    LD      IX, F_a
    CALL    RT_FP_STORE
    LD      IX, F___fn_rf
    CALL    RT_FP_LOAD
    LD      IX, F_f2
    CALL    RT_FP_STORE
    ; [660] tag$ = "ORIG"
    LD      HL, STR_28
    LD      DE, S_tag_s
    CALL    RT_STR_CPY
    ; [670] gs$ = FNwrap$("OK")
    LD      HL, S_w_s
    CALL    RT_STR_PUSH
    LD      HL, STR_29
    PUSH    HL
    POP     HL
    LD      DE, S_w_s
    CALL    RT_STR_CPY
    CALL    FN_wrap_s
    CALL    RT_STR_DUP
    LD      (V___fn_rs_i), HL
    LD      DE, S_w_s
    CALL    RT_STR_POP
    LD      HL, (V___fn_rs_i)
    LD      DE, S_gs_s
    CALL    RT_STR_CPY
    ; [680] PRINT "SIN="; x; " T1="; tbl(1); " YT="; yt%; " CF="; cf%
    LD      HL, STR_30
    CALL    RT_PRINT_STR
    LD      IX, F_x
    CALL    RT_FP_LOAD
    CALL    RT_FP_PRINT
    LD      HL, STR_31
    CALL    RT_PRINT_STR
    LD      HL, 1
    LD      D, H
    LD      E, L
    ADD     HL, HL
    ADD     HL, HL
    ADD     HL, DE
    LD      DE, ARR_tbl
    ADD     HL, DE
    PUSH    HL
    POP     IX
    CALL    RT_FP_LOAD
    CALL    RT_FP_PRINT
    LD      HL, STR_32
    CALL    RT_PRINT_STR
    LD      HL, (V_yt_i)
    CALL    RT_PRINT_INT
    LD      HL, STR_33
    CALL    RT_PRINT_STR
    LD      HL, (V_cf_i)
    CALL    RT_PRINT_INT
    CALL    RT_PRINT_CRLF
    ; [690] PRINT "VF="; vf; " FSUM="; fsum; " HIP="; f2; " FOK="; fok%
    LD      HL, STR_34
    CALL    RT_PRINT_STR
    LD      IX, F_vf
    CALL    RT_FP_LOAD
    CALL    RT_FP_PRINT
    LD      HL, STR_35
    CALL    RT_PRINT_STR
    LD      IX, F_fsum
    CALL    RT_FP_LOAD
    CALL    RT_FP_PRINT
    LD      HL, STR_36
    CALL    RT_PRINT_STR
    LD      IX, F_f2
    CALL    RT_FP_LOAD
    CALL    RT_FP_PRINT
    LD      HL, STR_37
    CALL    RT_PRINT_STR
    LD      HL, (V_fok_i)
    CALL    RT_PRINT_INT
    CALL    RT_PRINT_CRLF
    ; [700] PRINT "WRAP="; gs$; " TAG="; tag$; " HEX="; ~&1A2B
    LD      HL, STR_38
    CALL    RT_PRINT_STR
    LD      HL, S_gs_s
    CALL    RT_PRINT_STR
    LD      HL, STR_39
    CALL    RT_PRINT_STR
    LD      HL, S_tag_s
    CALL    RT_PRINT_STR
    LD      HL, STR_40
    CALL    RT_PRINT_STR
    LD      HL, 1A2Bh
    CALL    RT_PRINT_HEX
    CALL    RT_PRINT_CRLF
    ; [710] END
    JP      RT_EXIT
    ; [720] DEF FNhip(a, b) = SQR(a * a + b * b)

; --- FNhip ---
FN_hip:
    LD      IX, F_a
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, F_a
    CALL    RT_FP_LOAD
    LD      A, 10
    CALL    RT_FP_BIN
    CALL    RT_FP_PUSH
    LD      IX, F_b
    CALL    RT_FP_LOAD
    CALL    RT_FP_PUSH
    LD      IX, F_b
    CALL    RT_FP_LOAD
    LD      A, 10
    CALL    RT_FP_BIN
    LD      A, 11
    CALL    RT_FP_BIN
    LD      A, 30
    CALL    FPP
    RET
    ; [730] DEF FNwrap$(w$)

; --- FNwrap$ ---
FN_wrap_s:
    ; [740] LOCAL tag$
    LD      HL, S_tag_s
    CALL    RT_STR_PUSH
    ; [750] tag$ = "[" + w$ + "]"
    LD      HL, STR_41
    PUSH    HL
    LD      HL, S_w_s
    POP     DE
    CALL    RT_STR_CAT
    PUSH    HL
    LD      HL, STR_42
    POP     DE
    CALL    RT_STR_CAT
    LD      DE, S_tag_s
    CALL    RT_STR_CPY
    ; [760] = tag$
    LD      HL, S_tag_s
    CALL    RT_STR_DUP
    LD      (V___loc_rs_i), HL
    LD      DE, S_tag_s
    CALL    RT_STR_POP
    LD      HL, (V___loc_rs_i)
    RET
    JP      RT_EXIT

; --- Cadenas literales ---
STR_1:    DEFM "ARR=", 0
STR_2:    DEFM ",", 0
STR_3:    DEFM " MAT=", 0
STR_4:    DEFM "RUN", 0
STR_5:    DEFM "STOP", 0
STR_6:    DEFM "END", 0
STR_7:    DEFM "GO", 0
STR_8:    DEFM "CASE=", 0
STR_9:    DEFM " OK=", 0
STR_10:    DEFM "MSX", 0
STR_11:    DEFM "2+", 0
STR_12:    DEFM "-", 0
STR_13:    DEFM "*", 0
STR_14:    DEFM "&1A", 0
STR_15:    DEFM "10", 0
STR_16:    DEFM "DOS2", 0
STR_17:    DEFM "STR=", 0
STR_18:    DEFM " N1=", 0
STR_19:    DEFM " MID=", 0
STR_20:    DEFM " P=", 0
STR_21:    DEFM "REP=", 0
STR_22:    DEFM " HX=", 0
STR_23:    DEFM " DC=", 0
STR_24:    DEFM " VI=", 0
STR_25:    DEFM " CR=", 0
STR_26:    DEFM " D=", 0
STR_27:    DEFM "3.5", 0
STR_28:    DEFM "ORIG", 0
STR_29:    DEFM "OK", 0
STR_30:    DEFM "SIN=", 0
STR_31:    DEFM " T1=", 0
STR_32:    DEFM " YT=", 0
STR_33:    DEFM " CF=", 0
STR_34:    DEFM "VF=", 0
STR_35:    DEFM " FSUM=", 0
STR_36:    DEFM " HIP=", 0
STR_37:    DEFM " FOK=", 0
STR_38:    DEFM "WRAP=", 0
STR_39:    DEFM " TAG=", 0
STR_40:    DEFM " HEX=", 0
STR_41:    DEFM "[", 0
STR_42:    DEFM "]", 0
STR_43:    DEFM "BBC", 0
STR_44:    DEFM "Z80", 0

; --- Constantes flotantes 40-bit (formato FPP R.T. Russell) ---
FLT_1:    DEFB 0, 0, 0, 40h, 80h
FLT_2:    DEFB 0, 0, 0, 0, 81h
FLT_3:    DEFB 0, 0, 0, 0, 7Eh
FLT_4:    DEFB 0CDh, 0CCh, 0CCh, 2Ch, 82h
FLT_5:    DEFB 33h, 33h, 33h, 0Bh, 82h
FLT_6:    DEFB 68h, 2Fh, 0A1h, 3Dh, 7Dh
FLT_7:    DEFB 1Ah, 0F1h, 66h, 44h, 7Fh
FLT_8:    DEFB 0, 0, 0, 0, 7Fh
FLT_9:    DEFB 0CDh, 0CCh, 0CCh, 5Ch, 82h
FLT_10:    DEFB 0AEh, 47h, 0E1h, 7Ah, 7Eh
FLT_11:    DEFB 0, 0, 0, 0, 0
FLT_12:    DEFB 0, 0, 0, 0, 80h
FLT_13:    DEFB 0, 0, 0, 40h, 81h
FLT_14:    DEFB 0, 0, 0, 0, 82h

; --- Tabla DATA (3 bytes/item: tag 0=INT 1=STR 2=FLT + DEFW) ---
DATA_START:
DATA_L900:
    DEFB    0
    DEFW    000Ah
    DEFB    0
    DEFW    0014h
    DEFB    0
    DEFW    001Eh
    DEFB    0
    DEFW    0028h
DATA_L910:
    DEFB    1
    DEFW    STR_43
    DEFB    1
    DEFW    STR_44

; --- Variables enteras 16-bit ---
V___cs9_i:    DEFW 0
V___fe_FOR_1_i:    DEFW 0
V___fe_FOR_3_i:    DEFW 0
V___fe_FOR_5_i:    DEFW 0
V___fe_FOR_7_i:    DEFW 0
V___fn_rs_i:    DEFW 0
V___loc_rs_i:    DEFW 0
V_buf_i:    DEFW 0
V_c_i:    DEFW 0
V_cf_i:    DEFW 0
V_cs_i:    DEFW 0
V_fok_i:    DEFW 0
V_i_i:    DEFW 0
V_ok_i:    DEFW 0
V_p_i:    DEFW 0
V_r_i:    DEFW 0
V_vi_i:    DEFW 0
V_yt_i:    DEFW 0
V_z_i:    DEFW 0

; --- Variables flotantes 40-bit ---
F___fe_FOR_23:    DEFS 5, 0
F___fn_rf:    DEFS 5, 0
F___fs_FOR_23:    DEFS 5, 0
F_a:    DEFS 5, 0
F_b:    DEFS 5, 0
F_d:    DEFS 5, 0
F_f2:    DEFS 5, 0
F_fsum:    DEFS 5, 0
F_k:    DEFS 5, 0
F_t:    DEFS 5, 0
F_u:    DEFS 5, 0
F_vf:    DEFS 5, 0
F_x:    DEFS 5, 0
F_y:    DEFS 5, 0

; --- Variables string (80 bytes cada una) ---
S___cs14_s:    DEFS 80, 0
S_a_s:    DEFS 80, 0
S_b_s:    DEFS 80, 0
S_c_s:    DEFS 80, 0
S_cmd_s:    DEFS 80, 0
S_dc_s:    DEFS 80, 0
S_gs_s:    DEFS 80, 0
S_hx_s:    DEFS 80, 0
S_m_s:    DEFS 80, 0
S_rd_s:    DEFS 80, 0
S_rep_s:    DEFS 80, 0
S_s0_s:    DEFS 80, 0
S_s1_s:    DEFS 80, 0
S_tag_s:    DEFS 80, 0
S_w_s:    DEFS 80, 0

; --- Arrays estaticos 1D / 2D ---
ARR_arr_i:    DEFS 12, 0    ; arr%(5)
ARR_mat_i:    DEFS 18, 0    ; mat%(2,2)
ARR_names_s:    DEFS 240, 0    ; names$(2)
ARR_tbl:    DEFS 20, 0    ; tbl(3)

; --- Buffers DIM estaticos ---
BUF_buf_i:    DEFS 32, 0

