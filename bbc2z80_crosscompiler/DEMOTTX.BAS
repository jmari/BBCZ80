10 REM ===================================================================
   20 REM  DEMO_TTX.BAS - Test Teletexto MODE &87/&88 (bbc2z80 v0.6 + TTX.LIB)
   30 REM  Requisitos: LD TTX.LIB (no necesita GRX.LIB!)
   40 REM ===================================================================
   50 MODE &87
   60 OFF
   70 REM Activar charset espanol ETS 300 706 (bit 1) + auto-flush (bit 0)
   80 SYS 154, 16, 3
   90 m1% = MODE
  100 REM Cabecera Double Height (141) sobre fondo azul (132 + 157)
  110 PRINT TAB(0, 0); CHR$(132); CHR$(157); CHR$(131); CHR$(141); "   BBC2Z80 v0.6 TELETEXTO"
  120 PRINT TAB(0, 1); CHR$(132); CHR$(157); CHR$(131); CHR$(141); "   BBC2Z80 v0.6 TELETEXTO"
  130 REM Texto normal, colores y texto parpadeante (136=FLASH, 137=STEADY)
  140 PRINT TAB(2, 4); CHR$(134); "Modo activo: &"; ~m1%; " (Progresivo)"
  150 PRINT TAB(2, 6); CHR$(130); "Flash hardware R2:"; CHR$(136); CHR$(129); "FLASH ON"; CHR$(137); CHR$(135); "OK"
  160 REM Probar TAB(22, 8) -> byte 22 como X NO debe disparar VDU 22!
  170 PRINT TAB(22, 8); CHR$(133); "COL 22 OK"
  180 REM Barra mosaico separada (154 = Separated, 146 = Graphics Green)
  190 PRINT TAB(2, 10); CHR$(146); CHR$(154); STRING$(20, CHR$(255))
  200 PRINT TAB(2, 22); CHR$(131); "(ESP)=MODE &88  (ESC)=Salir  Espa|ol";
  210 REPEAT : WAIT 1 : UNTIL INKEY(-99) OR INKEY(-113)
  220 IF INKEY(-113) THEN GOTO 310
  230 REPEAT : WAIT 1 : UNTIL NOT INKEY(-99)
  240 REM --- Cambiar en caliente a MODE &88 (512x424i redondeo SAA5050) ---
  250 MODE &88
  260 OFF
  270 m2% = MODE
  280 PRINT TAB(2, 2); CHR$(131); CHR$(141); "MODE &88 ENTRELAZADO (&"; ~m2%; ")"
  290 PRINT TAB(2, 3); CHR$(131); CHR$(141); "MODE &88 ENTRELAZADO (&"; ~m2%; ")"
  300 PRINT TAB(2, 22); CHR$(134); "Pulsa [ESP] o [ESC] para volver a DOS";
  310 REPEAT : WAIT 1 : UNTIL INKEY(-99) OR INKEY(-113)
  320 MODE 0 : ON : END