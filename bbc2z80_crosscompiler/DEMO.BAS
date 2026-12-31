10 REM === DEMO MVP bbc2z80.py ===
20 INSTALL "LIBTEST.BAS"
30 DIM buf% 15
40 G% = 153
50 s% = 0
60 FOR i% = 1 TO 10
70   s% = s% + i%
80 NEXT i%
90 REM Prueba LOCAL y PROC desde INSTALL
100 k% = 99
110 PROCtest_local(7)
120 PROCdouble(21)
130 f% = FNadd3(10, 20, 30)
140 REM Prueba DATA / READ / RESTORE + ? / !
150 RESTORE 400
160 READ a%, b%, c%
170 buf%?0 = a% : buf%?1 = 77 : buf%!2 = -1234
180 r0% = buf%?0 + buf%?1
190 r1% = buf%!2
200 REM Prueba DIV, MOD, <<, >>, ABS, SGN, INKEY, SYS
210 q% = (-17) DIV 5 : m% = (-17) MOD 5
220 sh% = (5 << 2) + (64 >> 3)
230 ab% = ABS(-42) + SGN(-9)
240 IF k% = 99 AND res% = 42 THEN ok% = 1 ELSE ok% = 0
250 IF INKEY(-99) THEN sp% = 1 ELSE sp% = 0
260 SYS G%, 35, 0 TO rnd%
270 PRINT "SUM="; s%; " K="; k%; " RES="; res%; " FN="; f%
280 PRINT "Q="; q%; " M="; m%; " SH="; sh%; " AB="; ab%
290 PRINT "R0="; r0%; " R1="; r1%; " OK="; ok%; " RND="; rnd%
300 END
310 DEF PROCtest_local(v%)
320   LOCAL k%
330   IF v% = 0 THEN ENDPROC
340   k% = v% * 3
350   tmp% = k%
360 ENDPROC
400 DATA 12, -34, 56
