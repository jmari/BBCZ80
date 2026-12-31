   10 REM ===================================================================
   20 REM  NDRIVER.BAS - Night Driver (Atari 2600) para MSX2 (50/60 FPS)
   30 REM  100% BBC BASIC compilado a NDRIVER.COM con bbc2z80.py v0.2
   40 REM  Drivers requeridos: LD GRX.LIB, SOUND.LIB, PPI.LIB, AGX.LIB
   50 REM ===================================================================
   60 MODE 0
   70 PRINT "=== NIGHT DRIVER MSX2 (Compilado .COM 50/60 FPS) ==="
   80 PRINT
   90 PRINT "Control:  [K] Teclado   [V] Vaus P1   [J] Joystick 1"
  100 PRINT "Circuito: [1] Novice    [2] Pro       [3] Expert    [4] Random"
  110 PRINT
  120 PRINT "Elige K/V/J y pulsa 1..4 (ESP = Empezar)..."
  130 cm% = 0 : tr% = 1 : ok% = 0
  140 REPEAT : UNTIL NOT INKEY(-74) AND NOT INKEY(-99)
  150 REPEAT
  160   IF INKEY(-71)  AND cm% <> 0 THEN cm% = 0 : PRINT "-> TECLADO (Cursores + ESP/ARR)"
  170   IF INKEY(-100) AND cm% <> 1 THEN cm% = 1 : PRINT "-> ARKANOID VAUS P1 (C=Centrar)"
  180   IF INKEY(-70)  AND cm% <> 2 THEN cm% = 2 : PRINT "-> JOYSTICK 1 (Izq/Der + Disp A)"
  190   IF INKEY(-49) THEN tr% = 1 : ok% = 1
  200   IF INKEY(-50) THEN tr% = 2 : ok% = 1
  210   IF INKEY(-18) THEN tr% = 3 : ok% = 1
  220   IF (?&FBE5 AND 16) = 0 THEN tr% = 4 : ok% = 1
  230   IF INKEY(-99) OR INKEY(-74) THEN ok% = 1
  240 UNTIL ok% = 1
  250 PRINT : PRINT "Calculando tablas 3D (math.asm) y cargando VRAM..."
  260 :
  270 REM --- Tablas 3D (arrays 16-bit) y buffers de transferencia VRAM ---
  280 DIM yt%(63), rw%(63), cf%(63), pf%(63), sc%(63)
  290 DIM nc%(15), oc%(15), bm%(7)
  300 DIM buf% 159, sb% 65, cb% 15
  310 b% = 128 : FOR i% = 0 TO 7 : bm%(i%) = b% : b% = b% >> 1 : NEXT
  320 :
  330 REM --- Configurar audio SOUND.LIB (canal ruido choque) ---
  340 SOUND 15, 1, 0, 0
  350 ENVELOPE 1, 1, 0, 0, 0, 0, 0, 0, 127, -2, 0, -2, 126, 0
  360 :
  370 REM --- Precalcular tablas 3D en coma flotante y subir graficos ---
  380 PROCtablas
  390 PROCgraficos
  400 :
  410 REM --- Terminador SAT (&D8=216) y calibracion centro Vaus P1 ---
  420 sb%?64 = 216
  430 vc% = 190
  440 IF cm% = 1 THEN
  450   a% = ADVAL(5)
  460   IF a% > 40 AND a% < 460 THEN vc% = a%
  470 ENDIF
  480 :
  490 REM ===================================================================
  500 REM  INICIO / REINICIO DE CARRERA (90 segundos)
  510 REM ===================================================================
  520 FOR i% = 0 TO 15 : oc%(i%) = 255 : nc%(i%) = 15 : NEXT
  530 vel% = 0 : spd% = 0 : old_spd% = -1 : dz% = 0 : fa% = 0
  540 cv% = 0 : tc% = 0 : pos% = 0
  550 car% = 0 : cz% = 0 : cx% = 0 : hrn% = 0
  560 prp% = 0 : pz% = 0 : pt% = 0 : pl% = 1 : pfa% = 0
  570 tick% = 0 : pts% = 0 : tm% = 90 : fin% = 0
  580 SYS 153, 35, 44257 TO rn%
  590 PROCrest_tr : PROCcurva
  600 SYS 153, 23, 1, 0, 0, 0, 1
  610 SYS 153, 33, 0,  3, 1, 4, 1
  620 SYS 153, 33, 0, 14, 1, 3, 11
  630 SYS 153, 33, 90, 26, 1, 2, 11
  640 SOUND &12, -12, 110, 4 : SOUND 2, 0, 0, 3 : SOUND 2, -12, 165, 8
  650 ?&F3DB = 0
  660 :
  670 REM ===================================================================
  680 REM  BUCLE PRINCIPAL A 50/60 FPS (100% BBC BASIC compilado a Z80)
  690 REM ===================================================================
  700 quit% = 0 : restart% = 0
  710 REPEAT
  720   REM 1. Esperar 1 VBlank (sin auto-flush, gestionamos SAT/SCT nosotros)
  730   SYS 153, 2, 1, 0
  740   REM 2. Teclas de sistema ESC y R
  750   IF INKEY(-113) THEN quit% = 1
  760   IF INKEY(-52)  THEN restart% = 1
  770   REM 3. Leer control activo (0=Teclado, 1=Vaus P1, 2=Joy 1)
  780   PROCinput
  790   REM 4. Fisica, avance carretera, rival, decorado y reloj 50Hz
  800   PROCfisica
  810   PROCobjetos
  820   REM 5. Proyeccion 3D de 16 sprites y volcado SAT + SCT diferencial
  830   PROCrender
  840   PROCflush
  850 UNTIL quit% <> 0 OR restart% <> 0
  860 IF restart% <> 0 THEN GOTO 520
  870 :
  880 REM --- Salida limpia a MSX-DOS 2 ---
  890 SOUND &10, 0, 0, 0 : SOUND &11, 0, 0, 0 : SOUND &12, 0, 0, 0
  900 SYS 153, 24, 2, 0, 0, 1
  910 ?&F3DB = 1 : ?&F3FA = ?&F3F8
  920 MODE 0 : ON : END
  930 :
  940 REM ===================================================================
  950 REM  LECTURA DE CONTROLES (Teclado / Arkanoid Vaus P1 / Joystick 1)
  960 REM ===================================================================
  970 DEF PROCinput
  980   LOCAL k%, raw%, dial%, jb%
  990   st% = 0 : gas% = 0
 1000   CASE cm% OF
 1010     WHEN 0
 1020       k% = ?&FBED
 1030       IF (k% AND 16)  = 0 THEN st% = -5
 1040       IF (k% AND 128) = 0 THEN st% = 5
 1050       IF (k% AND 33) <> 33 THEN gas% = 1
 1060     WHEN 1
 1070       raw% = ADVAL(15)
 1080       IF raw% < 0 THEN gas% = 1
 1090       dial% = raw% AND 511
 1100       IF INKEY(-83) THEN vc% = dial%
 1110       st% = (dial% - vc%) >> 4
 1120       IF st% > 9  THEN st% = 9
 1130       IF st% < -9 THEN st% = -9
 1140     WHEN 2
 1150       jb% = ADVAL(3)
 1160       IF (jb% AND 4)  <> 0 THEN st% = -5
 1170       IF (jb% AND 8)  <> 0 THEN st% = 5
 1180       IF (jb% AND 17) <> 0 THEN gas% = 1
 1190   ENDCASE
 1200 ENDPROC
 1210 :
 1220 REM ===================================================================
 1230 REM  FISICA: VELOCIDAD, DERIVA CENTRIFUGA, PISTA, CURVAS Y BORDES
 1240 REM ===================================================================
 1250 DEF PROCfisica
 1260   LOCAL drv%
 1270   IF fin% <> 0 THEN
 1280     vel% = 0 : spd% = 0
 1290   ELSE
 1310   IF gas% <> 0 THEN
 1320     vel% = vel% + 2 : IF vel% > 120 THEN vel% = 120
 1330   ELSE
 1340     vel% = vel% - 2 : IF vel% < 0 THEN vel% = 0
 1350   ENDIF
 1360   spd% = vel% >> 2
 1370   IF spd% <> old_spd% THEN
 1380     old_spd% = spd%
 1390     SYS 153, 33, spd% * 6, 14, 1, 3, 11
 1400     IF spd% = 0 THEN SOUND &11, -4, 14, -1 ELSE SOUND &11, -10, 14 + spd% * 2, -1
 1410   ENDIF
 1420   IF spd% > 0 THEN
 1430     drv% = (cv% * spd%) >> 6
 1440     pos% = pos% + st% - drv%
 1450     IF pos% > 84  THEN pos% = 84
 1460     IF pos% < -84 THEN pos% = -84
 1470     fa% = fa% + (spd% << 1)
 1480     IF fa% >= 320 THEN
 1490       fa% = fa% - 320
 1500       PROCpunto
 1510     ENDIF
 1520     dz% = fa% >> 5
 1530   ENDIF
 1540   IF (tick% AND 3) = 0 THEN
 1550     IF cv% < tc% THEN cv% = cv% + 1
 1560     IF cv% > tc% THEN cv% = cv% - 1
 1570   ENDIF
 1580   IF spd% >= 3 AND ABS(pos%) >= 78 THEN PROCcrash
 1585   ENDIF
 1590 ENDPROC
 1600 :
 1610 REM ===================================================================
 1620 REM  COCHE RIVAL, DECORADO LATERAL Y TEMPORIZADOR 50 Hz
 1630 REM ===================================================================
 1640 DEF PROCobjetos
 1650   LOCAL step%, acc%
 1660   IF car% <> 0 THEN
 1670     step% = (spd% >> 4) + (tick% AND 1)
 1680     IF step% = 0 THEN step% = 1
 1690     cz% = cz% + step%
 1700     IF cz% >= 10 AND hrn% = 0 THEN
 1710       hrn% = 1
 1720       SOUND &12, -12, 152, 2 : SOUND 2, 0, 0, 2 : SOUND 2, -12, 152, 2
 1730     ENDIF
 1740     IF cz% >= 59 THEN
 1750       IF ABS(pos% - cx%) < 19 THEN
 1760         car% = 0 : PROCcrash
 1770       ELSE
 1780         IF cz% >= 63 THEN car% = 0
 1790       ENDIF
 1800     ENDIF
 1810   ENDIF
 1820   IF prp% <> 0 THEN
 1830     acc% = pfa% + (spd% << 1)
 1840     pfa% = acc% AND 31
 1850     pz% = pz% + (acc% >> 5)
 1860     IF pz% >= 62 THEN prp% = 0
 1870   ENDIF
 1880   tick% = tick% + 1
 1890   IF tick% >= 50 THEN
 1900     tick% = 0
 1910     IF tm% > 0 THEN PROCseg
 1920   ENDIF
 1930 ENDPROC
 1940 :
 1950 REM ===================================================================
 1960 REM  REGLAS DE PUNTUACION, CIRCUITOS, TRAFICO Y CHOQUE
 1970 REM ===================================================================
 1980 DEF PROCpunto
 1990   pts% = pts% + 1 : sl% = sl% - 1
 2000   SYS 153, 33, pts%, 3, 1, 4, 1
 2010   IF sl% <= 0 THEN PROCcurva
 2020   IF car% = 0 AND spd% > 8 THEN PROCrival
 2030   IF prp% = 0 AND spd% > 4 THEN PROCprop
 2040 ENDPROC
 2050 :
 2060 DEF PROCrest_tr
 2070   IF tr% = 1 THEN RESTORE 5200
 2080   IF tr% = 2 THEN RESTORE 5220
 2090   IF tr% = 3 THEN RESTORE 5240
 2100 ENDPROC
 2110 :
 2120 DEF PROCcurva
 2130   IF tr% = 4 THEN
 2140     SYS 153, 35, 0 TO rn%
 2150     sl% = 14 + (rn% AND 23)
 2160     tc% = (((rn% >> 5) AND 255) MOD 15) - 7
 2170   ELSE
 2180     READ sl%, tc%
 2190     IF sl% = 0 THEN PROCrest_tr : READ sl%, tc%
 2200   ENDIF
 2210 ENDPROC
 2220 :
 2230 DEF PROCrival
 2240   LOCAL df%
 2250   df% = tr% : IF df% > 3 THEN df% = 2
 2260   SYS 153, 35, 0 TO rn%
 2270   IF (rn% AND 15) < (df% + 2) THEN
 2280     car% = 1 : cz% = 4 : hrn% = 0
 2290     cx% = ((((rn% >> 4) AND 255) MOD 3) - 1) * 36
 2295   ENDIF
 2300 ENDPROC
 2310 :
 2320 DEF PROCprop
 2330   SYS 153, 35, 0 TO rn%
 2340   IF (rn% AND 7) = 0 THEN
 2350     prp% = 1 : pz% = 2 : pfa% = 0
 2360     pt% = (rn% >> 3) AND 1
 2370     pl% = 1 - 2 * ((rn% >> 4) AND 1)
 2375   ENDIF
 2380 ENDPROC
 2390 :
 2400 DEF PROCseg
 2410   tm% = tm% - 1
 2420   SYS 153, 33, tm%, 26, 1, 2, 11
 2430   IF tm% = 0 THEN
 2440     fin% = 1 : SOUND &11, 0, 0, 0
 2450     SOUND &12, -13, 160, 6 : SOUND 2, -13, 130, 6 : SOUND 2, -13, 100, 12
 2455   ENDIF
 2460 ENDPROC
 2470 :
 2480 DEF PROCcrash
 2490   LOCAL k%
 2500   SOUND &11, 0, 0, 0 : SOUND &10, 1, 26, 16
 2510   SYS 153, 33, 0, 14, 1, 3, 11
 2520   FOR k% = 1 TO 12
 2530     IF (k% AND 1) <> 0 THEN SYS 153, 23, 1, 7, 7, 1, 1 ELSE SYS 153, 23, 1, 0, 0, 0, 1
 2540     SYS 153, 2, 2, 0
 2550   NEXT
 2560   SYS 153, 23, 1, 0, 0, 0, 1
 2570   vel% = 0 : spd% = 0 : old_spd% = -1 : pos% = 0 : car% = 0
 2580 ENDPROC
 2590 :
 2600 REM ===================================================================
 2610 REM  PROYECCION 3D DE 16 SPRITES + VOLCADO SAT Y SCT DIFERENCIAL
 2620 REM ===================================================================
 2630 DEF FNcalc_x%(z%, lat%)
 2640 = 128 + ((cv% * cf%(z%)) >> 4) - ((lat% * pf%(z%)) >> 6)
 2650 :
 2660 DEF PROCput_spr(x%, y%, pat%, col%)
 2670   LOCAL o%
 2680   IF x% < 0 THEN
 2690     x% = x% + 32 : col% = col% OR 128
 2700   ENDIF
 2710   o% = sp_idx% << 2
 2720   IF x% < 0 OR x% > 255 THEN
 2730     sb%?o% = 212 : sb%?(o% + 1) = 0 : sb%?(o% + 2) = 0 : sb%?(o% + 3) = 0
 2740   ELSE
 2750     sb%?o% = y% : sb%?(o% + 1) = x% : sb%?(o% + 2) = pat% : sb%?(o% + 3) = 0
 2760     nc%(sp_idx%) = col%
 2770   ENDIF
 2780   sp_idx% = sp_idx% + 1
 2790 ENDPROC
 2800 :
 2810 DEF PROChide_spr
 2820   LOCAL o%
 2830   o% = sp_idx% << 2
 2840   sb%?o% = 212 : sb%?(o% + 1) = 0 : sb%?(o% + 2) = 0 : sb%?(o% + 3) = 0
 2850   sp_idx% = sp_idx% + 1
 2860 ENDPROC
 2870 :
 2880 DEF PROCrender
 2890   LOCAL i%, z%, cx0%, yy%, pat%, hw%, col%, px%, off%
 2900   sp_idx% = 0
 2910   REM --- 6 pares de postes reflectantes (planos 0..11) ---
 2920   z% = dz%
 2930   FOR i% = 0 TO 5
 2940     cx0% = FNcalc_x%(z%, pos%)
 2950     yy%  = yt%(z%)
 2960     pat% = sc%(z%)
 2970     hw%  = rw%(z%)
 2980     IF z% < 28 THEN col% = 14 ELSE col% = 15
 2990     PROCput_spr(cx0% - hw% - 16, yy%, pat%, col%)
 3000     PROCput_spr(cx0% + hw% - 16, yy%, pat%, col%)
 3010     z% = z% + 10
 3020   NEXT
 3030   REM --- Coche rival de frente (planos 12..13) ---
 3040   IF car% <> 0 THEN
 3050     px%  = FNcalc_x%(cz%, pos% - cx%) - 16
 3060     yy%  = yt%(cz%)
 3070     pat% = 32 + ((cz% >> 2) AND 12)
 3080     PROCput_spr(px%, yy%, pat%, 11)
 3090     PROCput_spr(px%, yy%, pat% + 16, 5)
 3100   ELSE
 3110     PROChide_spr : PROChide_spr
 3120   ENDIF
 3130   REM --- Casa o pino lateral (planos 14..15) ---
 3140   IF prp% <> 0 THEN
 3150     cx0% = FNcalc_x%(pz%, pos%)
 3160     off% = rw%(pz%) + 14 + (pz% >> 2)
 3170     IF pl% < 0 THEN px% = cx0% - off% - 16 ELSE px% = cx0% + off% - 16
 3180     yy%  = yt%(pz%)
 3190     pat% = (pz% >> 2) AND 12
 3200     IF pt% = 0 THEN
 3210       PROCput_spr(px%, yy%, 64 + pat%, 11)
 3220       PROCput_spr(px%, yy%, 80 + pat%, 8)
 3230     ELSE
 3240       PROCput_spr(px%, yy%, 96 + pat%, 3)
 3250       PROCput_spr(px%, yy%, 112 + pat%, 6)
 3260     ENDIF
 3270   ELSE
 3280     PROChide_spr : PROChide_spr
 3290   ENDIF
 3300 ENDPROC
 3310 :
 3320 DEF PROCflush
 3330   LOCAL i%, c%, w%
 3340   REM Volcar los 65 bytes de SAT (16 sprites + terminador &D8) en 1 llamada
 3350   SYS 153, 22, sb%, atr%, 0, 65
 3360   REM Volcar SCT solo para los sprites cuyo color o Early Clock cambio
 3370   FOR i% = 0 TO 15
 3380     IF nc%(i%) <> oc%(i%) THEN
 3390       c% = nc%(i%) : oc%(i%) = c%
 3400       w% = c% OR (c% << 8)
 3410       cb%!0  = w% : cb%!2  = w% : cb%!4  = w% : cb%!6  = w%
 3420       cb%!8  = w% : cb%!10 = w% : cb%!12 = w% : cb%!14 = w%
 3430       SYS 153, 22, cb%, sct% + (i% << 4), 0, 16
 3440     ENDIF
 3450   NEXT
 3460 ENDPROC
 3470 :
 3480 REM ===================================================================
 3490 REM  TABLAS DE PERSPECTIVA 3D (coma flotante math.asm) Y GRAFICOS SC4
 3500 REM ===================================================================
 3510 DEF PROCtablas
 3520   LOCAL z%, d, t, u
 3530   FOR z% = 0 TO 63
 3540     d = 5.4 - 4.35 * z% / 63
 3550     t = (1 / d - 1 / 5.4) / (1 / 1.05 - 1 / 5.4)
 3560     u = (63 - z%) / 63
 3570     yt%(z%) = INT(17 + t * 138 + .5)
 3580     rw%(z%) = INT(14 + t * 102 + .5)
 3590     cf%(z%) = INT(76 * u * SQR(u) + .5)
 3600     pf%(z%) = INT(12 + t * 68 + .5)
 3610     sc%(z%) = INT((t + z% / 63) * 3.99) * 4
 3620   NEXT
 3630 ENDPROC
 3640 :
 3650 DEF PROCvdp_spr32
 3660   REM Activar sprites 16x16 MAG=1 (32x32 px) en R#1 y borde negro en R#7
 3670   [ OPT 0
 3680     DI
 3690     LD A,(&F3E0)
 3700     OR 3
 3710     LD (&F3E0),A
 3720     OUT (&99),A
 3730     LD A,&81
 3740     OUT (&99),A
 3750     LD A,1
 3760     LD (&F3E6),A
 3770     OUT (&99),A
 3780     LD A,&87
 3790     OUT (&99),A
 3800     EI
 3810   ]
 3820 ENDPROC
 3830 :
 3840 DEF PROCgraficos
 3850   LOCAL a%, m%, c%, s%, i%, w%, h%, x0%, y%, x%, o%, ty%
 3860   MODE 4 : OFF
 3870   SYS 153, 1, 32, 0 TO a%, m%, c%
 3880   SYS 153, 24, 2, 0, 0, 1
 3890   PROCvdp_spr32
 3900   sp%  = !&F926
 3910   atr% = !&F928
 3920   sct% = atr% - &200
 3930   REM --- 8 escalas de postes reflectantes (patrones SPT 0..28) ---
 3940   FOR s% = 0 TO 7
 3950     FOR i% = 0 TO 31 : buf%?i% = 0 : NEXT
 3960     w% = 1 + (s% * 6) DIV 7 : h% = 3 + (s% * 12) DIV 7
 3970     x0% = (16 - w%) >> 1
 3980     FOR y% = 16 - h% TO 15
 3990       FOR x% = x0% TO x0% + w% - 1
 4000         o% = ((x% >> 3) << 4) + y%
 4010         buf%?o% = buf%?o% OR bm%(x% AND 7)
 4020       NEXT
 4030     NEXT
 4040     SYS 153, 22, buf%, sp% + (s% << 5), 0, 32
 4050   NEXT
 4060   REM --- 6 sprites maestros (coche, casa, pino) escalados en 4 tamanos ---
 4070   RESTORE 5000
 4080   FOR m% = 0 TO 5
 4090     PROChx(buf% + 128, 32)
 4100     PROCsc(m%)
 4110   NEXT
 4120   REM --- Limpiar Name Table (&1800) y tile 0 negro en Bancos 0..2 ---
 4130   FOR i% = 0 TO 127 : buf%?i% = 0 : NEXT
 4140   FOR i% = 0 TO 5 : SYS 153, 22, buf%, &1800 + (i% << 7), 0, 128 : NEXT
 4150   SYS 153, 22, buf%, 0, 0, 8 : SYS 153, 22, buf%, &800, 0, 8 : SYS 153, 22, buf%, &1000, 0, 8
 4160   FOR i% = 0 TO 7 : buf%?i% = &11 : NEXT
 4170   SYS 153, 22, buf%, &2000, 0, 8 : SYS 153, 22, buf%, &2800, 0, 8 : SYS 153, 22, buf%, &3000, 0, 8
 4180   REM --- Digitos HUD (Banco 0: 1..10 amar, 11..20 blan) + capo (Banco 2) ---
 4190   PROChx(buf%, 80) : SYS 153, 22, buf%, 8, 0, 80 : SYS 153, 22, buf%, &58, 0, 80
 4200   FOR i% = 0 TO 79 : buf%?i% = &B1 : NEXT : SYS 153, 22, buf%, &2008, 0, 80
 4210   FOR i% = 0 TO 79 : buf%?i% = &F1 : NEXT : SYS 153, 22, buf%, &2058, 0, 80
 4220   PROChx(buf%, 136) : SYS 153, 22, buf%, &1008, 0, 136
 4230   PROChx(buf%, 136) : SYS 153, 22, buf%, &3008, 0, 136
 4240   FOR ty% = 0 TO 3
 4250     PROChx(buf%, 14)
 4260     SYS 153, 22, buf%, &1800 + ((20 + ty%) << 5) + 9, 0, 14
 4270   NEXT
 4280 ENDPROC
 4290 :
 4300 DEF PROChx(a%, n%)
 4310   LOCAL i%, j%, c%, h%, s$
 4320   i% = 0
 4330   REPEAT
 4340     READ s$
 4350     FOR j% = 1 TO LEN(s$) STEP 2
 4360       c% = ASC(MID$(s$, j%, 1)) - 48 : IF c% > 9 THEN c% = c% - 7
 4370       h% = ASC(MID$(s$, j% + 1, 1)) - 48 : IF h% > 9 THEN h% = h% - 7
 4380       a%?i% = (c% << 4) + h% : i% = i% + 1
 4390     NEXT
 4400   UNTIL i% >= n%
 4410 ENDPROC
 4420 :
 4430 DEF PROCsc(m%)
 4440   LOCAL s%, sz%, x0%, y0%, dx%, dy%, sx%, sy%, b%, o%, bo%, r0%, r1%, ox%
 4450   FOR s% = 0 TO 95 : buf%?s% = 0 : NEXT
 4460   FOR s% = 0 TO 2
 4470     sz% = 6 + s% * 3 : x0% = (16 - sz%) >> 1 : y0% = 16 - sz% : bo% = s% << 5
 4480     FOR dy% = 0 TO sz% - 1
 4490       sy% = (dy% * 16 + 8) DIV sz% : IF sy% > 15 THEN sy% = 15
 4500       r0% = buf%?(128 + sy%) : r1% = buf%?(144 + sy%)
 4510       IF (r0% OR r1%) <> 0 THEN
 4520         FOR dx% = 0 TO sz% - 1
 4530           sx% = (dx% * 16 + 8) DIV sz% : IF sx% > 15 THEN sx% = 15
 4540           IF sx% < 8 THEN b% = r0% ELSE b% = r1%
 4550           IF (b% AND bm%(sx% AND 7)) <> 0 THEN
 4560             ox% = x0% + dx%
 4570             o% = bo% + ((ox% >> 3) << 4) + y0% + dy%
 4580             buf%?o% = buf%?o% OR bm%(ox% AND 7)
 4590           ENDIF
 4600         NEXT
 4610       ENDIF
 4620     NEXT
 4630   NEXT
 4640   FOR o% = 0 TO 31 : buf%?(96 + o%) = buf%?(128 + o%) : NEXT
 4650   SYS 153, 22, buf%, sp% + 256 + (m% << 7), 0, 128
 4660 ENDPROC
 4670 :
 4990 REM ===================================================================
 4995 REM  DATOS GRAFICOS HEX (sprites, digitos HUD y capo)
 4998 REM ===================================================================
 5000 DATA "0000000000070F0038390000000000000000000000E0F0001C9C000000000000"
 5002 DATA "000000000F1F3F7F7F7F7F3F3838383800000000F0F8FCFEFEFEFEFC1C1C1C1C"
 5004 DATA "00000000000000001C1C1C0003030303000000000000000038383800C0C0C0C0"
 5006 DATA "0103070F1F3F7F3F3F3F3F3F3F3F3F3F80C0E0F0F8FCFEFCFCFCFCFCFCFCFCFC"
 5008 DATA "0103070F070F1F3F1F3F7F3F0000000080C0E0F0E0F0F8FCF8FCFEFC00000000"
 5010 DATA "000000000000000000000003030303070000000000000000000000C0C0C0C0E0"
 5012 DATA "7E66666666667E001838181818187E007E06067E60607E007E06063E06067E00"
 5014 DATA "6666667E060606007E60607E06067E007E60607E66667E007E06060C18181800"
 5016 DATA "7E66667E66667E007E66667E06067E00"
 5018 DATA "00000000071F7FFF00000000E0F8FEFF00000000FFFFFFFF00000000FFFFFFFF"
 5020 DATA "0103070F1F3F7FFF80C0E0F0F8FCFEFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFFF"
 5022 DATA "FFFFFFFFFFFFFFFFFFFFFFFFFFFF0000FFFFFFFFFFFF073FFFFFFFFFFFFFE0FC"
 5024 DATA "FFFFFFFFFFFFFFFF03060C0C0F0F0C0600000007FFFF0703000000E0FFFFE0C0"
 5026 DATA "C0603030F0F03060"
 5028 DATA "1111111191818181111111119181818111111111918181811111111191818161"
 5030 DATA "8181818181818181818181818181818181818181818181816161616161616161"
 5032 DATA "81818161E1F1E1E181818161E1F1111161618161E1F1F1F161618161E1F1F1F1"
 4034 REM (linea reservada)
 5034 DATA "E1E1E1E1E1E1E1E1F1F1F1F1F1F1F1F1F1F1F1E1E1E1E1E1F1F1F1E1E1E1E1E1"
 5036 DATA "F1F1F1F1F1F1F1F1"
 5038 DATA "0000000103030404030302000000"
 5040 DATA "0005070707070808070707070600"
 5042 DATA "090909090A0A0B0C0A0A09090909"
 5044 DATA "0D0D0D0D000E0F1011000D0D0D0D"
 5190 REM ===================================================================
 5195 REM  3 CIRCUITOS FIJOS ATARI 2600: pares (tramo, curva), 0,0 = vuelta
 5198 REM ===================================================================
 5200 DATA 14,0, 22,3, 18,0, 24,-3, 16,0, 20,4, 16,-2, 22,0, 24,-4, 18,3, 16,0, 0,0
 5220 DATA 12,0, 18,5, 16,-5, 12,0, 20,6, 14,2, 18,-6, 12,4, 12,-4, 16,0, 22,-6, 16,5, 12,0, 0,0
 5240 DATA 10,0, 16,7, 14,-7, 18,8, 10,0, 16,-8, 12,6, 12,-6, 14,8, 10,4, 16,-8, 10,-4, 14,7, 14,-7, 10,0, 0,0