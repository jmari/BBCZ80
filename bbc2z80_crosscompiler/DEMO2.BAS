10 REM === DEMO2.BAS - Test integral bbc2z80 v0.2 ===
20 DIM arr%(5), mat%(2, 2), tbl(3), names$(2), buf% 31
30 REM --- 1. Arrays 1D y 2D enteros + READ directo a array ---
40 RESTORE 900
50 FOR i% = 0 TO 3 : READ arr%(i%) : NEXT
60 FOR r% = 0 TO 2
70   FOR c% = 0 TO 2
80     mat%(r%, c%) = r% * 10 + c%
90   NEXT
100 NEXT
110 PRINT "ARR="; arr%(0); ","; arr%(3); " MAT="; mat%(2, 1)
120 REM --- 2. CASE OF (entero multivalor + string) y bloque IF/ENDIF ---
130 cs% = 0
140 FOR i% = 1 TO 5
150   CASE i% OF
160     WHEN 1, 2
170       cs% = cs% + 10
180     WHEN 3 : cs% = cs% + 100
190     OTHERWISE
200       cs% = cs% + 1
210   ENDCASE
220 NEXT
230 cmd$ = "RUN"
240 CASE cmd$ OF
250   WHEN "STOP", "END" : ok% = 0
260   WHEN "GO", "RUN"
270     IF cs% = 122 THEN
280       ok% = 1
290     ELSE
300       ok% = 0
310     ENDIF
320   OTHERWISE : ok% = -1
330 ENDCASE
340 PRINT "CASE="; cs%; " OK="; ok%
350 REM --- 3. Cadenas ($): +, LEN, ASC, VAL, CHR$, STR$, LEFT/RIGHT/MID, INSTR, STRING$, $buf% ---
360 a$ = "MSX" : b$ = "2+"
370 c$ = a$ + b$ + CHR$(33)
380 names$(1) = LEFT$(c$, 3) + "-" + RIGHT$(c$, 3)
390 m$ = MID$(c$, 2, 3)
400 p% = INSTR(c$, "2+")
410 rep$ = STRING$(4, "*")
420 hx$ = STR$~255 : dc$ = STR$(-42)
430 vi% = VAL("&1A") + VAL("10")
440 $buf% = "DOS2" : rd$ = $buf%
450 RESTORE 910 : READ s0$, s1$
460 PRINT "STR="; c$; " N1="; names$(1); " MID="; m$; " P="; p%
470 PRINT "REP="; rep$; " HX="; hx$; " DC="; dc$; " VI="; vi%; " CR="; rd$; " D="; s0$; s1$
480 REM --- 4. Coma flotante 40-bit (math.asm FPP): PI, SIN, SQR, /, INT, tabla NDRIVER ---
490 x = SIN(PI / 6)
500 y = SQR(2)
510 tbl(0) = 1.5 : tbl(1) = tbl(0) * 2.0 + 0.25
520 z% = 30
530 d = 5.4 - 4.35 * z% / 63
540 t = (1 / d - 1 / 5.4) / (1 / 1.05 - 1 / 5.4)
550 u = (63 - z%) / 63
560 yt% = INT(17 + t * 138 + .5)
570 cf% = INT(76 * u * SQR(u) + .5)
580 vf = VAL("3.5") * 2.0
590 IF vf > 6.9 AND x > 0.49 THEN fok% = 1 ELSE fok% = 0
600 REM Prueba FOR flotante + FN flotante + FN string + LOCAL string
610 fsum = 0.0
620 FOR k = 0.0 TO 1.0 STEP 0.5
630   fsum = fsum + k
640 NEXT
650 f2 = FNhip(3.0, 4.0)
660 tag$ = "ORIG"
670 gs$ = FNwrap$("OK")
680 PRINT "SIN="; x; " T1="; tbl(1); " YT="; yt%; " CF="; cf%
690 PRINT "VF="; vf; " FSUM="; fsum; " HIP="; f2; " FOK="; fok%
700 PRINT "WRAP="; gs$; " TAG="; tag$; " HEX="; ~&1A2B
710 END
720 DEF FNhip(a, b) = SQR(a * a + b * b)
730 DEF FNwrap$(w$)
740   LOCAL tag$
750   tag$ = "[" + w$ + "]"
760 = tag$
900 DATA 10, 20, 30, 40
910 DATA "BBC", "Z80"