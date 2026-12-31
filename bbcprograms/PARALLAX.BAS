10 REM ===================================================================
   20 REM  PARALLAX4.BAS - Shoot'em up Parallax 3 Capas en 100% BBC BASIC
   30 REM  Modo: SCREEN 4 (MODE 4) + GRX.LIB + AGX.LIB v1.62 (sin ASM inline)
   40 REM  Compila limpio con bbc2z80 v0.7 -> 100% enteros Z80 a 50/60 FPS!
   50 REM  Controles: Cursores/Joy = Mover | Espacio/Z = Fuego | ESC = Salir
   60 REM ===================================================================
   70 MODE 4 : OFF : G% = 153
   80 SYS G%, 1, 16, 2 TO ver%, m%, cnt%
   90 REM --- Paleta oscura espacial con degradado azul/cian/fuego ---
  100 SYS G%, 24, 2, 0, 0, 0
  110 SYS G%, 23, 1, 0, 0, 1, 0
  120 SYS G%, 23, 4, 1, 1, 3, 0
  130 SYS G%, 23, 5, 2, 3, 6, 0
  140 SYS G%, 23, 7, 2, 6, 7, 0
  150 SYS G%, 23, 14, 5, 5, 6, 0
  160 SYS G%, 25, 0, 0, 16, 0
  170 :
  180 REM --- Buffers en Pagina 0 (visibles para AGX.LIB en Pagina 1) ---
  190 DIM mapb% 767, tbuf% 255, cbuf% 255, sbuf% 127, scol% 15
  200 DIM rpat%(31), lx%(2), ly%(2), la%(2)
  210 DIM ex%(5), ey%(5), eb%(5), ea%(5), es%(5), ef%(5)
  220 DIM xx%(3), xy%(3), xt%(3)
  230 :
  240 REM --- Configurar mapa 32x24 en mapb% (SCREEN 4 -> Name Table 1800h) ---
  250 SYS G%, 9, mapb%, 32, 24, 0, 1, 0, 128
  260 SYS G%, 16, 0
  270 :
  280 REM --- Construir tiles pre-desplazados en VRAM (Bancos 0, 1 y 2) ---
  290 PROCbuild_hud_colors
  300 PROCbuild_bank0_stars
  310 PROCbuild_bank1_mountains
  320 PROCbuild_bank2_foreground
  330 PROCbuild_sprites
  340 PROCinit_hud_row
  350 :
  360 REM --- Inicializar jugador, lasers, enemigos y explosiones ---
  370 px% = 36 : py% = 104 : cool% = 0 : score% = 0 : oscore% = -1
  380 kills% = 0 : okills% = -1 : inv% = 0 : scroll% = 0
  390 FOR i% = 0 TO 2 : la%(i%) = 0 : NEXT i%
  400 FOR i% = 0 TO 3 : xt%(i%) = 0 : NEXT i%
  410 FOR i% = 0 TO 5
  420   PROCspawn_enemy(i%, 260 + i% * 44)
  430 NEXT i%
  440 :
  450 REM --- Pintado inicial, silenciar clic teclado y fade-in ---
  460 PROCupdate_parallax(0)
  470 SYS G%, 10, 0, 0, 0, 0, 32, 24
  480 ?&F3DB = 0
  490 SYS G%, 25, 7, 0, 16, 2
  500 :
  510 REM ===================================================================
  520 REM  BUCLE PRINCIPAL (50/60 FPS en 100% BBC BASIC compilado)
  530 REM ===================================================================
  540 REPEAT
  550   SYS G%, 31, 0 TO cur%, trig%
  560   REM --- 1. Movimiento de la nave jugador ---
  570   IF (cur% AND 1) AND py% > 14 THEN py% = py% - 2
  580   IF (cur% AND 2) AND py% < 146 THEN py% = py% + 2
  590   IF (cur% AND 4) AND px% > 8 THEN px% = px% - 2
  600   IF (cur% AND 8) AND px% < 216 THEN px% = px% + 2
  610   REM --- 2. Disparo laser (hasta 3 simultaneos) ---
  620   IF cool% > 0 THEN cool% = cool% - 1
  630   IF (cur% AND 16) AND cool% = 0 THEN
  640     PROCfire_laser
  650   ENDIF
  660   REM --- 3. Actualizar lasers, enemigos, colisiones y explosiones ---
  670   PROCstep_lasers
  680   PROCstep_enemies
  690   PROCstep_explosions
  700   IF inv% > 0 THEN inv% = inv% - 1
  710   REM --- 4. Colocar sprite del jugador (parpadeo si invulnerable) ---
  720   IF inv% = 0 OR ((inv% AND 2) <> 0) THEN
  730     SYS G%, 3, 0, px%, py%, 0, 0
  740   ELSE
  750     SYS G%, 4, 0
  760   ENDIF
  770   REM --- 5. Avanzar Parallax de 3 capas (1 px/frame base) ---
  780   scroll% = (scroll% + 1) AND 1023
  790   PROCupdate_parallax(scroll%)
  800   REM --- 6. Sincronizar VBlank + volcar Sprites + volcar Name Table ---
  810   SYS G%, 2, 1, 1 TO dt%, jf%
  820   SYS G%, 10, 0, 1, 0, 1, 32, 23
  830   REM --- 7. Actualizar HUD solo cuando cambian contadores ---
  840   IF score% <> oscore% THEN SYS G%, 33, score%, 7, 0, 5, 48 : oscore% = score%
  850   IF kills% <> okills% THEN SYS G%, 33, kills%, 22, 0, 3, 48 : okills% = kills%
  860 UNTIL (cur% AND 128) <> 0
  870 :
  880 REM --- Salida limpia a MSX-DOS 2 ---
  890 SYS G%, 25, 0, 0, 16, 2
  900 SYS G%, 4, -1 : SYS G%, 7, 0
  910 ?&F3DB = 1 : ?&F3FA = ?&F3F8
  920 MODE 0 : ON : END
  930 :
  940 REM ===================================================================
  950 REM  MOTOR DE PARALLAX 3 CAPAS (actualiza mapb% filas 1..23 en Pag 0)
  960 REM ===================================================================
  970 DEF PROCupdate_parallax(sc%)
  980   LOCAL s1%, t1%, s2%, t2%, s3%, t3%, c%, p%, o%, b0%, b1%, b2%, b3%
  990   REM --- CAPA 1 (Banco 0, filas 1..7): Estrellas lentas (0.25 px/frame) ---
 1000   s1% = (sc% >> 2) AND 7
 1010   t1% = (sc% >> 5) AND 3
 1020   o% = 32
 1030   FOR c% = 0 TO 31
 1040     p% = (c% + t1%) AND 3
 1050     IF p% = 0 THEN mapb%?(o% + c%) = 128 + s1% ELSE mapb%?(o% + c%) = 0
 1060     IF p% = 2 THEN mapb%?(o% + 32 + c%) = 136 + s1% ELSE mapb%?(o% + 32 + c%) = 0
 1070     IF p% = 1 THEN mapb%?(o% + 64 + c%) = 144 + s1% ELSE mapb%?(o% + 64 + c%) = 0
 1080     IF p% = 3 THEN mapb%?(o% + 96 + c%) = 128 + s1% ELSE mapb%?(o% + 96 + c%) = 0
 1090     IF p% = 0 THEN mapb%?(o% + 128 + c%) = 136 + s1% ELSE mapb%?(o% + 128 + c%) = 0
 1100     IF p% = 2 THEN mapb%?(o% + 160 + c%) = 144 + s1% ELSE mapb%?(o% + 160 + c%) = 0
 1110     IF p% = 1 THEN mapb%?(o% + 192 + c%) = 128 + s1% ELSE mapb%?(o% + 192 + c%) = 0
 1120   NEXT c%
 1130   REM --- CAPA 2 (Banco 1, filas 8..15): Estrellas med + Montanas (0.5 px) ---
 1140   s2% = (sc% >> 1) AND 7
 1150   t2% = (sc% >> 4) AND 3
 1160   b0% = 128 + (s2% << 2)
 1170   b1% = 160 + (s2% << 2)
 1180   b2% = 192 + (s2% << 2)
 1190   b3% = 224 + (s2% << 2)
 1200   FOR c% = 0 TO 31
 1210     p% = (c% + t2%) AND 3
 1220     IF p% = 1 THEN mapb%?(256 + c%) = 16 + s2% ELSE mapb%?(256 + c%) = 0
 1230     IF p% = 3 THEN mapb%?(320 + c%) = 16 + s2% ELSE mapb%?(320 + c%) = 0
 1240     mapb%?(384 + c%) = b0% + p%
 1250     mapb%?(416 + c%) = b1% + p%
 1260     mapb%?(448 + c%) = b2% + p%
 1270     mapb%?(480 + c%) = b3% + p%
 1280   NEXT c%
 1290   REM --- CAPA 3 (Banco 2, filas 16..23): Suelo industrial rapido (2 px) ---
 1300   s3% = (sc% << 1) AND 7
 1310   t3% = (sc% >> 2) AND 3
 1320   b0% = 128 + (s3% << 2)
 1330   b1% = 160 + (s3% << 2)
 1340   b2% = 192 + (s3% << 2)
 1350   b3% = 224 + (s3% << 2)
 1360   FOR c% = 0 TO 31
 1370     p% = (c% + t3%) AND 3
 1380     IF p% = 0 THEN mapb%?(544 + c%) = 16 + s3% ELSE mapb%?(544 + c%) = 0
 1390     IF p% = 2 THEN mapb%?(608 + c%) = 16 + s3% ELSE mapb%?(608 + c%) = 0
 1400     mapb%?(640 + c%) = b0% + p%
 1410     mapb%?(672 + c%) = b1% + p%
 1420     mapb%?(704 + c%) = b2% + p%
 1430     mapb%?(736 + c%) = b3% + p%
 1440   NEXT c%
 1450 ENDPROC
 1460 :
 1470 REM ===================================================================
 1480 REM  LOGICA DE JUEGO: LASERS, ENEMIGOS (TRIG_LUT) Y COLISIONES (AABB)
 1490 REM ===================================================================
 1500 DEF PROCfire_laser
 1510   LOCAL i%
 1520   FOR i% = 0 TO 2
 1530     IF la%(i%) = 0 THEN
 1540       la%(i%) = 1 : lx%(i%) = px% + 14 : ly%(i%) = py% + 4
 1550       cool% = 7 : ENDPROC
 1560     ENDIF
 1570   NEXT i%
 1580 ENDPROC
 1590 :
 1600 DEF PROCstep_lasers
 1610   LOCAL i%
 1620   FOR i% = 0 TO 2
 1630     IF la%(i%) <> 0 THEN
 1640       lx%(i%) = lx%(i%) + 6
 1650       IF lx%(i%) > 248 THEN
 1660         la%(i%) = 0 : SYS G%, 4, 1 + i%
 1670       ELSE
 1680         SYS G%, 3, 1 + i%, lx%(i%), ly%(i%), 4, 0
 1690       ENDIF
 1700     ENDIF
 1710   NEXT i%
 1720 ENDPROC
 1730 :
 1740 DEF PROCspawn_enemy(id%, sx%)
 1750   LOCAL r%
 1760   SYS G%, 35, 0 TO r%
 1770   ex%(id%) = sx%
 1780   eb%(id%) = 36 + (r% AND 63) + ((r% >> 7) AND 31)
 1790   ea%(id%) = r% AND 255
 1800   es%(id%) = 2 + (id% AND 1)
 1810   ef%(id%) = 3 + (id% AND 3)
 1820   ey%(id%) = eb%(id%)
 1830 ENDPROC
 1840 :
 1850 DEF PROCstep_enemies
 1860   LOCAL i%, j%, sn%, cs%, hit%, sp%
 1870   FOR i% = 0 TO 5
 1880     ex%(i%) = ex%(i%) - es%(i%)
 1890     ea%(i%) = (ea%(i%) + ef%(i%)) AND 255
 1900     SYS G%, 34, ea%(i%) TO sn%, cs%
 1910     ey%(i%) = eb%(i%) + (sn% >> 2)
 1920     IF ey%(i%) < 14 THEN ey%(i%) = 14
 1930     IF ey%(i%) > 142 THEN ey%(i%) = 142
 1940     IF ex%(i%) < -16 THEN
 1950       PROCspawn_enemy(i%, 260)
 1960     ENDIF
 1970     sp% = 4 + i%
 1980     IF ex%(i%) >= 0 AND ex%(i%) <= 240 THEN
 1990       REM --- Comprobar impacto con los 3 lasers del jugador ---
 2000       FOR j% = 0 TO 2
 2010         IF la%(j%) <> 0 THEN
 2020           SYS G%, 13, lx%(j%), ly%(j%), 12, 6, ex%(i%), ey%(i%), 14, 14 TO hit%
 2030           IF hit% <> 0 THEN
 2040             la%(j%) = 0 : SYS G%, 4, 1 + j%
 2050             PROCspawn_boom(ex%(i%), ey%(i%))
 2060             score% = score% + 100 : kills% = kills% + 1
 2070             PROCspawn_enemy(i%, 264 + (i% * 20))
 2080           ENDIF
 2090         ENDIF
 2100       NEXT j%
 2110       REM --- Comprobar colision enemigo vs nave jugador ---
 2120       IF inv% = 0 AND ex%(i%) <= 240 THEN
 2130         SYS G%, 13, px% + 2, py% + 2, 12, 12, ex%(i%) + 2, ey%(i%) + 2, 12, 12 TO hit%
 2140         IF hit% <> 0 THEN
 2150           PROCspawn_boom(px%, py%)
 2160           inv% = 45
 2170           PROCspawn_enemy(i%, 264)
 2180         ENDIF
 2190       ENDIF
 2200     ENDIF
 2210     IF ex%(i%) >= 0 AND ex%(i%) <= 248 THEN
 2220       SYS G%, 3, sp%, ex%(i%), ey%(i%), 8, 0
 2230     ELSE
 2240       SYS G%, 4, sp%
 2250     ENDIF
 2260   NEXT i%
 2270 ENDPROC
 2280 :
 2290 DEF PROCspawn_boom(bx%, by%)
 2300   LOCAL i%
 2310   FOR i% = 0 TO 3
 2320     IF xt%(i%) = 0 THEN
 2330       xx%(i%) = bx% : xy%(i%) = by% : xt%(i%) = 14
 2340       ENDPROC
 2350     ENDIF
 2360   NEXT i%
 2370 ENDPROC
 2380 :
 2390 DEF PROCstep_explosions
 2400   LOCAL i%
 2410   FOR i% = 0 TO 3
 2420     IF xt%(i%) > 0 THEN
 2430       xt%(i%) = xt%(i%) - 1
 2440       IF xt%(i%) = 0 THEN
 2450         SYS G%, 4, 10 + i%
 2460       ELSE
 2470         SYS G%, 3, 10 + i%, xx%(i%), xy%(i%), 12, 0
 2480       ENDIF
 2490     ENDIF
 2500   NEXT i%
 2510 ENDPROC
 2520 :
 2530 REM ===================================================================
 2540 REM  GENERADORES DE TILES PRE-DESPLAZADOS (0..7 px) Y SPRITES EN VRAM
 2550 REM ===================================================================
 2560 DEF PROCbuild_hud_colors
 2570   LOCAL i%, j%
 2580   REM --- Limpiar tile 0 (espacio vacio) en los 3 bancos (0000/0800/1000) ---
 2590   FOR i% = 0 TO 7 : tbuf%?i% = 0 : cbuf%?i% = &11 : NEXT i%
 2600   SYS G%, 22, tbuf%, &0000, 0, 8 : SYS G%, 22, cbuf%, &2000, 0, 8
 2610   SYS G%, 22, tbuf%, &0800, 0, 8 : SYS G%, 22, cbuf%, &2800, 0, 8
 2620   SYS G%, 22, tbuf%, &1000, 0, 8 : SYS G%, 22, cbuf%, &3000, 0, 8
 2630   REM --- Colorear fuente ASCII 32..95 en Banco 0 (degradado amarillo/blanco) ---
 2640   FOR i% = 0 TO 31
 2650     j% = i% << 3
 2660     cbuf%?(j% + 0) = &F4 : cbuf%?(j% + 1) = &F4 : cbuf%?(j% + 2) = &B4 : cbuf%?(j% + 3) = &B4
 2670     cbuf%?(j% + 4) = &A4 : cbuf%?(j% + 5) = &A4 : cbuf%?(j% + 6) = &74 : cbuf%?(j% + 7) = &74
 2680   NEXT i%
 2690   SYS G%, 22, cbuf%, &2000 + 32 * 8, 0, 256
 2700   SYS G%, 22, cbuf%, &2000 + 64 * 8, 0, 256
 2710 ENDPROC
 2720 :
 2730 DEF PROCinit_hud_row
 2740   LOCAL i%, ch%
 2750   FOR i% = 0 TO 31 : mapb%?i% = 32 : NEXT i%
 2760   RESTORE 5000
 2770   FOR i% = 1 TO 5 : READ ch% : mapb%?i% = ch% : NEXT i%
 2780   FOR i% = 16 TO 20 : READ ch% : mapb%?i% = ch% : NEXT i%
 2790   FOR i% = 27 TO 30 : READ ch% : mapb%?i% = ch% : NEXT i%
 2800 ENDPROC
 2810 :
 2820 DEF PROCbuild_bank0_stars
 2830   LOCAL s%, j%, b%
 2840   REM --- 3 tipos de estrellas en Banco 0 (tiles 128..151, 8 fases 0..7) ---
 2850   FOR s% = 0 TO 7
 2860     j% = s% << 3
 2870     FOR b% = 0 TO 7 : tbuf%?(j% + b%) = 0 : cbuf%?(j% + b%) = &51 : NEXT b%
 2880     tbuf%?(j% + 2) = 1 << s%
 2890   NEXT s%
 2900   SYS G%, 22, tbuf%, &0000 + 128 * 8, 0, 64
 2910   SYS G%, 22, cbuf%, &2000 + 128 * 8, 0, 64
 2920   FOR s% = 0 TO 7
 2930     j% = s% << 3
 2940     FOR b% = 0 TO 7 : tbuf%?(j% + b%) = 0 : cbuf%?(j% + b%) = &71 : NEXT b%
 2950     tbuf%?(j% + 5) = 1 << s%
 2960   NEXT s%
 2970   SYS G%, 22, tbuf%, &0000 + 136 * 8, 0, 64
 2980   SYS G%, 22, cbuf%, &2000 + 136 * 8, 0, 64
 2990   FOR s% = 0 TO 7
 3000     j% = s% << 3
 3010     FOR b% = 0 TO 7 : tbuf%?(j% + b%) = 0 : cbuf%?(j% + b%) = &F1 : NEXT b%
 3020     tbuf%?(j% + 1) = 1 << s%
 3030   NEXT s%
 3040   SYS G%, 22, tbuf%, &0000 + 144 * 8, 0, 64
 3050   SYS G%, 22, cbuf%, &2000 + 144 * 8, 0, 64
 3060 ENDPROC
 3070 :
 3080 REM --- Helper: genera 8 fases pre-desplazadas de una banda 4x1 tiles (32x8 px) ---
 3090 DEF PROCupload_band4(pgt_dst%, col_dst%, c_hi%, c_lo%)
 3100   LOCAL sh%, t%, y%, nx%, b0%, b1%, v%, idx%
 3110   FOR sh% = 0 TO 7
 3120     FOR t% = 0 TO 3
 3130       nx% = (t% + 1) AND 3
 3140       idx% = ((sh% << 2) + t%) << 3
 3150       FOR y% = 0 TO 7
 3160         b0% = rpat%((y% << 2) + t%)
 3170         b1% = rpat%((y% << 2) + nx%)
 3180         IF sh% = 0 THEN
 3190           v% = b0%
 3200         ELSE
 3210           v% = ((b0% << sh%) AND 255) OR (b1% >> (8 - sh%))
 3220         ENDIF
 3230         tbuf%?(idx% + y%) = v%
 3240         IF y% < 4 THEN cbuf%?(idx% + y%) = c_hi% ELSE cbuf%?(idx% + y%) = c_lo%
 3250       NEXT y%
 3260     NEXT t%
 3270   NEXT sh%
 3280   SYS G%, 22, tbuf%, pgt_dst%, 0, 256
 3290   SYS G%, 22, cbuf%, col_dst%, 0, 256
 3300 ENDPROC
 3310 :
 3320 DEF PROCread_band4
 3330   LOCAL i%, v%
 3340   FOR i% = 0 TO 31 : READ v% : rpat%(i%) = v% : NEXT i%
 3350 ENDPROC
 3360 :
 3370 DEF PROCbuild_bank1_mountains
 3380   LOCAL s%, j%, b%
 3390   REM --- Estrellas medias (Banco 1, tiles 16..23) ---
 3400   FOR s% = 0 TO 7
 3410     j% = s% << 3
 3420     FOR b% = 0 TO 7 : tbuf%?(j% + b%) = 0 : cbuf%?(j% + b%) = &E1 : NEXT b%
 3430     tbuf%?(j% + 3) = (1 << s%)
 3440   NEXT s%
 3450   SYS G%, 22, tbuf%, &0800 + 16 * 8, 0, 64
 3460   SYS G%, 22, cbuf%, &2800 + 16 * 8, 0, 64
 3470   REM --- 4 filas de cordillera (tiles 128..255 en Banco 1) ---
 3480   RESTORE 5100
 3490   PROCread_band4 : PROCupload_band4(&0800 + 128 * 8, &2800 + 128 * 8, &71, &51)
 3500   PROCread_band4 : PROCupload_band4(&0800 + 160 * 8, &2800 + 160 * 8, &51, &41)
 3510   PROCread_band4 : PROCupload_band4(&0800 + 192 * 8, &2800 + 192 * 8, &54, &41)
 3520   PROCread_band4 : PROCupload_band4(&0800 + 224 * 8, &2800 + 224 * 8, &74, &41)
 3530 ENDPROC
 3540 :
 3550 DEF PROCbuild_bank2_foreground
 3560   LOCAL s%, j%, b%
 3570   REM --- Estelas rapidas (Banco 2, tiles 16..23) ---
 3580   FOR s% = 0 TO 7
 3590     j% = s% << 3
 3600     FOR b% = 0 TO 7 : tbuf%?(j% + b%) = 0 : cbuf%?(j% + b%) = &F1 : NEXT b%
 3610     tbuf%?(j% + 4) = 1 << s% : tbuf%?(j% + 5) = 1 << s%
 3620   NEXT s%
 3630   SYS G%, 22, tbuf%, &1000 + 16 * 8, 0, 64
 3640   SYS G%, 22, cbuf%, &3000 + 16 * 8, 0, 64
 3650   REM --- 4 filas de pasarela tecnologica (tiles 128..255 en Banco 2) ---
 3660   RESTORE 5200
 3670   PROCread_band4 : PROCupload_band4(&1000 + 128 * 8, &3000 + 128 * 8, &E1, &51)
 3680   PROCread_band4 : PROCupload_band4(&1000 + 160 * 8, &3000 + 160 * 8, &A1, &61)
 3690   PROCread_band4 : PROCupload_band4(&1000 + 192 * 8, &3000 + 192 * 8, &E4, &54)
 3700   PROCread_band4 : PROCupload_band4(&1000 + 224 * 8, &3000 + 224 * 8, &B4, &41)
 3710 ENDPROC
 3720 :
 3730 DEF PROCbuild_sprites
 3740   LOCAL i%, v%
 3750   REM --- Activar sprites 16x16 (VDU 23, 27, 7, 2) ---
 3760   VDU 23, 27, 7, 2, 0, 0, 0, 0, 0, 0
 3770   REM --- Subir 4 patrones 16x16 (128 B) directo a SPT (&3800 en SCREEN 4) ---
 3780   RESTORE 5300
 3790   FOR i% = 0 TO 127 : READ v% : sbuf%?i% = v% : NEXT i%
 3800   SYS G%, 22, sbuf%, &3800, 0, 128
 3810   REM --- Colores multicolor por linea en Shadow SCT (Sprite Mode 2) ---
 3820   RESTORE 5400
 3830   FOR i% = 0 TO 15 : READ v% : scol%?i% = v% : NEXT i%
 3840   SYS G%, 6, 0, scol%
 3850   FOR i% = 0 TO 15 : READ v% : scol%?i% = v% : NEXT i%
 3860   FOR i% = 1 TO 3 : SYS G%, 6, i%, scol% : NEXT i%
 3870   FOR i% = 0 TO 15 : READ v% : scol%?i% = v% : NEXT i%
 3880   FOR i% = 4 TO 9 : SYS G%, 6, i%, scol% : NEXT i%
 3890   FOR i% = 0 TO 15 : READ v% : scol%?i% = v% : NEXT i%
 3900   FOR i% = 10 TO 13 : SYS G%, 6, i%, scol% : NEXT i%
 3910 ENDPROC
 3920 :
 3930 REM ===================================================================
 3940 REM  TABLAS DE DATOS (HUD, MONTANAS, PASARELA Y SPRITES 16x16)
 3950 REM ===================================================================
 3960 REM --- 5000: Etiquetas ASCII HUD ("SCORE", "KILLS", "50HZ") ---
 5000 DATA 83,67,79,82,69, 75,73,76,76,83, 53,48,72,90
 5090 REM --- 5100: Cordillera 32x32 px (4 bandas x 32 bytes) ---
 5100 DATA &00,&00,&00,&00, &00,&18,&00,&00, &00,&3C,&00,&00, &00,&7E,&00,&00
 5105 DATA &00,&FF,&00,&08, &01,&FF,&80,&1C, &03,&FF,&C0,&3E, &07,&FF,&E0,&7F
 5110 DATA &0F,&FF,&F0,&FF, &1F,&FF,&F8,&FF, &3F,&FF,&FC,&FF, &7F,&FF,&FE,&FF
 5115 DATA &FF,&FF,&FF,&FF, &FF,&EF,&FF,&FB, &FF,&CF,&FF,&F3, &FF,&8F,&FF,&E3
 5120 DATA &FF,&FF,&FF,&FF, &DF,&FF,&FD,&FF, &9F,&FF,&F9,&FF, &FF,&FF,&FF,&FF
 5125 DATA &FF,&7F,&FF,&FE, &FF,&3F,&FF,&FC, &FF,&FF,&FF,&FF, &EE,&EE,&EE,&EE
 5130 DATA &FF,&FF,&FF,&FF, &AA,&AA,&AA,&AA, &FF,&FF,&FF,&FF, &CC,&CC,&CC,&CC
 5135 DATA &CC,&CC,&CC,&CC, &FF,&FF,&FF,&FF, &55,&55,&55,&55, &FF,&FF,&FF,&FF
 5190 REM --- 5200: Pasarela industrial 32x32 px (4 bandas x 32 bytes) ---
 5200 DATA &00,&00,&00,&00, &FF,&FF,&FF,&FF, &FF,&FF,&FF,&FF, &88,&88,&88,&88
 5205 DATA &FF,&FF,&FF,&FF, &C3,&C3,&C3,&C3, &E7,&E7,&E7,&E7, &FF,&FF,&FF,&FF
 5210 DATA &81,&81,&81,&81, &C3,&C3,&C3,&C3, &66,&66,&66,&66, &3C,&3C,&3C,&3C
 5215 DATA &3C,&3C,&3C,&3C, &66,&66,&66,&66, &C3,&C3,&C3,&C3, &81,&81,&81,&81
 5220 DATA &FF,&FF,&FF,&FF, &F0,&0F,&F0,&0F, &F0,&0F,&F0,&0F, &FF,&FF,&FF,&FF
 5225 DATA &AA,&AA,&AA,&AA, &FF,&FF,&FF,&FF, &0F,&F0,&0F,&F0, &FF,&FF,&FF,&FF
 5230 DATA &FF,&FF,&FF,&FF, &DB,&DB,&DB,&DB, &DB,&DB,&DB,&DB, &FF,&FF,&FF,&FF
 5235 DATA &66,&66,&66,&66, &FF,&FF,&FF,&FF, &FF,&FF,&FF,&FF, &00,&00,&00,&00
 5290 REM --- 5300: Patrones de Sprites 16x16 (4 x 32 bytes: TL, BL, TR, BR) ---
 5300 DATA &00,&00,&30,&38,&3C,&7F,&FF,&FF, &FF,&FF,&7F,&3C,&38,&30,&00,&00
 5305 DATA &00,&00,&00,&00,&C0,&F0,&FC,&FE, &FE,&FC,&F0,&C0,&00,&00,&00,&00
 5310 DATA &00,&00,&00,&00,&00,&00,&FF,&FF, &FF,&00,&00,&00,&00,&00,&00,&00
 5315 DATA &00,&00,&00,&00,&00,&00,&FC,&FE, &FC,&00,&00,&00,&00,&00,&00,&00
 5320 DATA &00,&00,&03,&0F,&1F,&3F,&7F,&FF, &FF,&7F,&3F,&1F,&0F,&03,&00,&00
 5325 DATA &00,&00,&C0,&F0,&F8,&BC,&9E,&FE, &FE,&9E,&BC,&F8,&F0,&C0,&00,&00
 5330 DATA &00,&10,&44,&12,&09,&3C,&7E,&FF, &FF,&7E,&3C,&09,&12,&44,&10,&00
 5335 DATA &00,&08,&22,&48,&90,&3C,&7E,&FF, &FF,&7E,&3C,&90,&48,&22,&08,&00
 5390 REM --- 5400: Tablas de color 16 lineas (Nave, Laser, Enemigo, Boom) ---
 5400 DATA 5,5,7,7,15,15,11,10, 10,11,15,15,7,7,5,5
 5405 DATA 10,10,10,10,10,11,15,15, 11,10,10,10,10,10,10,10
 5410 DATA 6,6,8,8,9,13,11,15, 15,11,13,9,8,8,6,6
 5415 DATA 8,9,10,11,15,15,15,15, 15,15,11,10,9,8,6,6