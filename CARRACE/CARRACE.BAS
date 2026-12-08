' CARRACE.BAS - A car race program for QBasic
' Copyright (C) 2026 Ercan Ersoy
' This code licensed under MIT License.
'
' Written with Claude Code Opus 5.5.
'
' CAR RACE - a top-down 2D lap racing game
' ----------------------------------------
' Runs in QBasic 1.1 / QuickBASIC 4.5. Needs EGA/VGA (SCREEN 7).
' To start:  QBASIC /RUN CARRACE.BAS
'
' Features:
'  - Main menu: Play, Settings, About, Exit
'  - 2 to 8 cars (1 player, the rest driven by the computer)
'  - 5 different lap racing tracks, 1 to 8 laps
'  - PC speaker engine sound and effects (ports 42h/43h/61h)
'  - Colour, grayscale and two-colour (mono) display modes
'  - Settings are saved to CARRACE.CFG
'
' Controls: arrow keys or W A S D, ESC = pause

DEFINT A-Z
DECLARE SUB InitTables ()
DECLARE SUB LoadSettings ()
DECLARE SUB SaveSettings ()
DECLARE SUB LoadMap (m%)
DECLARE SUB DrawTile (c%, r%)
DECLARE SUB DrawTrack ()
DECLARE SUB Disc (cx%, cy%, r%, c%)
DECLARE SUB DrawCarAt (x!, y!, a!, clr%, ws%)
DECLARE SUB DrawMiniMap (m%, x0%, y0%, sz%)
DECLARE SUB BigText (t$, x0%, y0%, sc%, c1%, c2%, shc%, ap%)
DECLARE SUB DrawFrame ()
DECLARE SUB MenuLine (row%, t$, sel%)
DECLARE SUB CfgLine (row%, lb$, v$, sel%)
DECLARE SUB CenterText (row%, t$, clr%)
DECLARE SUB DrawMainScreen ()
DECLARE SUB PlayMenu ()
DECLARE SUB SettingsMenu ()
DECLARE SUB AboutScreen ()
DECLARE SUB Race ()
DECLARE SUB SetupCars ()
DECLARE SUB Physics (i%, thr!, st!)
DECLARE SUB AIControl (i%, thr!, st!)
DECLARE SUB Collisions ()
DECLARE SUB Progress (i%)
DECLARE SUB RankCars ()
DECLARE SUB RenderRace ()
DECLARE SUB ShowPage ()
DECLARE SUB DrawLights (n%, c%)
DECLARE SUB DrawHUD ()
DECLARE SUB PauseGame ()
DECLARE SUB Results ()
DECLARE SUB WaitFrame ()
DECLARE SUB PollInput ()
DECLARE SUB FlushKeys ()
DECLARE SUB KbdRate (v%)
DECLARE SUB SpkSet (f%)
DECLARE SUB SpeakerOff ()
DECLARE SUB SoundTick ()
DECLARE SUB Sfx (f%, t%)
DECLARE SUB Bip (f%, d%)
DECLARE SUB Jingle (m$)
DECLARE FUNCTION MainMenu% ()
DECLARE FUNCTION GetKey% ()
DECLARE FUNCTION Held% (id%)
DECLARE FUNCTION EscHit% ()
DECLARE FUNCTION Solid% (x!, y!)
DECLARE FUNCTION OnRoad% (x!, y!)
DECLARE SUB SetTheme ()
DECLARE FUNCTION DispName$ (d%)
DECLARE FUNCTION IsRoad% (c%, r%)
DECLARE FUNCTION Ang2! (dy!, dx!)
DECLARE FUNCTION NormA! (a!)
DECLARE FUNCTION FmtTime$ (f&)
DECLARE FUNCTION Clamp% (v%, lo%, hi%)
DECLARE FUNCTION DiffName$ (d%)
DECLARE FUNCTION SpdName$ (d%)
DECLARE FUNCTION SteerName$ (d%)
DECLARE FUNCTION Ordinal$ (n%)

CONST PI = 3.141593
CONST NMAP = 5
CONST MAXLAPS = 8
CONST WPR2 = 576
CONST LINEW = 20

TYPE CarT
  x AS SINGLE
  y AS SINGLE
  a AS SINGLE
  s AS SINGLE
  skill AS SINGLE
  ox AS SINGLE
  oy AS SINGLE
  ld AS SINGLE
  clr AS INTEGER
  ai AS INTEGER
  nxt AS INTEGER
  passed AS INTEGER
  fin AS INTEGER
  stuck AS INTEGER
  rev AS INTEGER
  ftime AS LONG
  lapst AS LONG
  best AS LONG
END TYPE

DIM SHARED car(1 TO 8) AS CarT
DIM SHARED prg(1 TO 8) AS SINGLE
DIM SHARED ord(1 TO 8)
DIM SHARED tile(19, 10)
DIM SHARED wpx(40) AS SINGLE, wpy(40) AS SINGLE, wpturn(40) AS SINGLE
DIM SHARED nwp, groundC, startA!
DIM SHARED mapName$(1 TO NMAP), mapGround(1 TO NMAP)
DIM SHARED clrTab(1 TO 8), clrName$(1 TO 8), drvName$(1 TO 8)
DIM SHARED kd(255)
DIM SHARED seen(5) AS LONG
DIM SHARED frameNo AS LONG
DIM SHARED lastT!, spdK!, turnR!
DIM SHARED escFlag, quitRace, finCount, wwCount, raceOn, ioErr
DIM SHARED sfxF, sfxT, spkOn, curF
DIM SHARED drawPg, visPg
' Display theme colours (set by SetTheme)
DIM SHARED cRoad, cGround, cGravel, cGravDot, cWater, cWave, cKerbA, cKerbB
DIM SHARED cTreeSh, cTreeRim, cTreeTop, cTreeHi, cRoofA1, cRoofA2, cRoofB1
DIM SHARED cRoofB2, cRidge, cFlat, cAC, cOutline, cDim, cMiniB
' Program settings
DIM SHARED sndOn, engOn, ctrlMode, gameSpd, steerLv, dispMode
' Race configuration
DIM SHARED selMap, nCars, nLaps, diff, pColor

RANDOMIZE TIMER
InitTables
LoadSettings
KbdRate 0
SCREEN 7, , 0, 0
SetTheme
DO
  SELECT CASE MainMenu
    CASE 1: PlayMenu
    CASE 2: SettingsMenu
    CASE 3: AboutScreen
    CASE 4: EXIT DO
  END SELECT
LOOP
SpeakerOff
' Restore the keyboard's power-on repeat rate (10.9/s, 500 ms delay)
KbdRate &H2B
PALETTE
SCREEN 0, , 0, 0
WIDTH 80
COLOR 7, 0
CLS
SYSTEM

' File error handler (used by LoadSettings and SaveSettings): remember
' the error and carry on, so a missing file or a write-protected disk
' does not stop the game.
IOFail:
ioErr = ERR
RESUME NEXT

' ---------------------------------------------------------------
' DATA
' ---------------------------------------------------------------
ColorData:
DATA 12,"Red",9,"Blue",14,"Yellow",13,"Pink"
DATA 11,"Cyan",15,"White",10,"Green",5,"Purple"

' Grayscale palette: each colour mapped to black, dark gray, light gray
' or white by its brightness
GrayPal:
DATA 0,8,8,7,8,8,8,7,8,7,7,15,7,7,15,15

NameData:
DATA "You","Player 1","Player 2","Player 3","Player 4","Player 5","Player 6","Player 7"

' Track data: name, ground colour, number of points, points (x,y),
' then 11 map rows (20 columns, each tile is 16x16 pixels).
' The first point is the start/finish line. Points are multiplied by 16.
' Tiles: # asphalt  . grass  : gravel  T tree  ~ water  B building
MapData:
DATA "Green Oval",2,5,8,9,18,9,18,2,2,2,2,9
DATA "....................",".##################.",".##################.",".##..............##."
DATA ".##.T.T..TT.TT...##.",".##....T.....T...##.",".##.TT......T.T..##.",".##..............##."
DATA ".##################.",".##################.","...................."
DATA "Twisty Valley",2,9,9,9,17,9,17,2,13,2,13,6,6,6,6,2,2,2,2,9
DATA "...:...:.TT..:...:..",".######.T...######.T",":######:.TT.######:.",".##:.##.TTT:##..##.."
DATA ".##:.##..:.:##:.##.T",".##::#########.:##:.",":##..#########..##:T",":##.:::.....:...##.T"
DATA ".#################.T",".#################..",".:...::.:::........."
DATA "Lakeside",2,9,10,2,2,2,2,9,7,9,7,6,12,6,12,9,18,9,18,2
DATA "~..................~",".##################.",".##################.",".##..............##."
DATA ".##.~~~~~~~~~~~~.##.",".##.~.#######.~~.##.",".##.~.#######.~~.##.",".##.~.##.~.##.~~.##."
DATA ".#######.~.########.",".#######.~.########.","~........~.........~"
DATA "Desert Pass",6,11,7,9,18,9,18,6,14,6,14,2,10,2,10,5,6,5,6,2,2,2,2,9
DATA "..:.:.:.:......:...T",":######.:######..TTT",".######..######.T.TT",".##..##..##:.##.T.TT"
DATA ".##..######:.##...:.",":##..######..######.",".##.::...:.:.######:",".##.:.......::::.##."
DATA ".##################:",":##################.","....:..:..:.:....:.:"
DATA "City Circuit",7,11,10,9,18,9,18,6,15,6,15,2,9,2,9,6,5,6,5,2,2,2,2,9
DATA ".................BBB",".#####..########.BBB",".#####..########.B.B",".##.##..##....##.BBB"
DATA ".##.##..##.BB.##....",".##.######.B..#####.",".##.######.BB.#####.",".##..............##."
DATA ".##################.",".##################.","...................."

' ---------------------------------------------------------------
' PROCEDURES
' ---------------------------------------------------------------
DEFINT A-Z
SUB AboutScreen
  SCREEN 7, , 0, 0
  CLS
  DrawFrame
  CenterText 3, "ABOUT", 15
  CenterText 6, "CAR RACE  Version 1.2", 15
  CenterText 7, "A 2D lap racing game in QBasic", 7
  COLOR 7
  LOCATE 9, 3: PRINT "- 5 different tracks, 1 to 8 laps";
  LOCATE 10, 3: PRINT "- 2 to 8 cars: you + computer cars";
  LOCATE 11, 3: PRINT "- PC speaker engine and effects";
  COLOR 11
  LOCATE 13, 3: PRINT "CONTROLS";
  COLOR 7
  LOCATE 14, 3: PRINT "Up    / W  : Accelerate";
  LOCATE 15, 3: PRINT "Down  / S  : Brake / Reverse";
  LOCATE 16, 3: PRINT "Left  / A  : Steer left";
  LOCATE 17, 3: PRINT "Right / D  : Steer right";
  LOCATE 18, 3: PRINT "ESC        : Pause";
  COLOR 3
  LOCATE 19, 3: PRINT "Laps count at the start/finish line.";
  COLOR 3
  LOCATE 20, 3: PRINT "Stay on the track: its edges are";
  LOCATE 21, 3: PRINT "walls you slide along.";
  CenterText 22, "(C) 2026 Ercan Ersoy - MIT License", cDim
  CenterText 24, "Press any key to go back", cDim
  FlushKeys
  k = GetKey
END SUB

DEFINT A-Z
SUB AIControl (i, thr!, st!)
  n = car(i).nxt
  tx! = wpx(n) + car(i).ox
  ty! = wpy(n) + car(i).oy
  dx! = tx! - car(i).x
  dy! = ty! - car(i).y
  d! = SQR(dx! * dx! + dy! * dy!)
  df! = NormA!(Ang2!(dy!, dx!) - car(i).a)

  ' Reverse out when stuck
  IF car(i).rev > 0 THEN
    car(i).rev = car(i).rev - 1
    thr! = -1
    st! = -SGN(df!)
    EXIT SUB
  END IF

  ' The computer always steers at the same rate, whatever the setting
  lim! = .17 / turnR!
  st! = df! / turnR!
  IF st! > lim! THEN st! = lim!
  IF st! < -lim! THEN st! = -lim!

  tg! = 4 * spdK! * car(i).skill
  IF ABS(df!) > .5 THEN tg! = 2
  IF ABS(df!) > 1.2 THEN tg! = 1.2
  IF d! < 50 AND wpturn(n) > .7 THEN
    cs! = 3.4 - wpturn(n) * .6
    IF tg! > cs! THEN tg! = cs!
  END IF

  IF car(i).s < tg! - .1 THEN
    thr! = 1
  ELSEIF car(i).s > tg! + .3 THEN
    thr! = -1
  ELSE
    thr! = 0
  END IF

  IF ABS(car(i).s) < .3 THEN car(i).stuck = car(i).stuck + 1 ELSE car(i).stuck = 0
  IF car(i).stuck > 25 THEN car(i).rev = 14: car(i).stuck = 0
END SUB

DEFINT A-Z
FUNCTION Ang2! (dy!, dx!)
  IF dx! > 0 THEN
    Ang2! = ATN(dy! / dx!)
  ELSEIF dx! < 0 THEN
    IF dy! >= 0 THEN
      Ang2! = ATN(dy! / dx!) + PI
    ELSE
      Ang2! = ATN(dy! / dx!) - PI
    END IF
  ELSE
    IF dy! > 0 THEN
      Ang2! = PI / 2
    ELSEIF dy! < 0 THEN
      Ang2! = -PI / 2
    ELSE
      Ang2! = 0
    END IF
  END IF
END FUNCTION

DEFINT A-Z
SUB BigText (t$, x0, y0, sc, c1, c2, shc, ap)
  ' Print the text on a hidden page, then draw its pixels enlarged
  n = LEN(t$) * 8
  REDIM px(n - 1, 7)
  SCREEN 7, , 3, ap
  LINE (0, 0)-(n + 7, 7), 0, BF
  COLOR 15
  LOCATE 1, 1: PRINT t$;
  FOR yy = 0 TO 7
    FOR xx = 0 TO n - 1
      px(xx, yy) = POINT(xx, yy)
    NEXT
  NEXT
  SCREEN 7, , ap, ap
  IF shc >= 0 THEN
    FOR yy = 0 TO 7
      FOR xx = 0 TO n - 1
        IF px(xx, yy) THEN LINE (x0 + xx * sc + 2, y0 + yy * sc + 2)-STEP(sc - 1, sc - 1), shc, BF
      NEXT
    NEXT
  END IF
  FOR yy = 0 TO 7
    IF yy < 4 THEN cc = c1 ELSE cc = c2
    FOR xx = 0 TO n - 1
      IF px(xx, yy) THEN LINE (x0 + xx * sc, y0 + yy * sc)-STEP(sc - 1, sc - 1), cc, BF
    NEXT
  NEXT
END SUB

DEFINT A-Z
SUB Bip (f, d)
  IF sndOn THEN SOUND f, d
END SUB

DEFINT A-Z
SUB CenterText (row, t$, clr)
  COLOR clr
  LOCATE row, 2: PRINT SPACE$(38);
  LOCATE row, (40 - LEN(t$)) \ 2 + 1: PRINT t$;
END SUB

DEFINT A-Z
SUB CfgLine (row, lb$, v$, sel)
  IF sel THEN COLOR 14: m$ = ">" ELSE COLOR 7: m$ = " "
  LOCATE row, 3: PRINT m$; " "; LEFT$(lb$ + SPACE$(15), 15);
  IF sel THEN COLOR 15 ELSE COLOR 3
  PRINT "< "; LEFT$(v$ + SPACE$(13), 13); " >";
END SUB

DEFINT A-Z
FUNCTION Clamp (v, lo, hi)
  IF v < lo THEN
    Clamp = lo
  ELSEIF v > hi THEN
    Clamp = hi
  ELSE
    Clamp = v
  END IF
END FUNCTION

DEFINT A-Z
SUB Collisions
  FOR i = 1 TO nCars - 1
    FOR j = i + 1 TO nCars
      dx! = car(j).x - car(i).x
      IF ABS(dx!) < 7 THEN
        dy! = car(j).y - car(i).y
        IF ABS(dy!) < 7 THEN
          d! = SQR(dx! * dx! + dy! * dy!)
          IF d! < 6.5 THEN
            IF d! < .1 THEN dx! = .1: dy! = 0: d! = .1
            p! = (6.5 - d!) / (2 * d!)
            nx! = car(i).x - dx! * p!: ny! = car(i).y - dy! * p!
            IF NOT Solid(nx!, ny!) THEN car(i).x = nx!: car(i).y = ny!
            nx! = car(j).x + dx! * p!: ny! = car(j).y + dy! * p!
            IF NOT Solid(nx!, ny!) THEN car(j).x = nx!: car(j).y = ny!
            car(i).s = car(i).s * .9
            car(j).s = car(j).s * .9
            IF i = 1 AND sfxT = 0 THEN Sfx 150, 1
          END IF
        END IF
      END IF
    NEXT
  NEXT
END SUB

DEFINT A-Z
FUNCTION DispName$ (d)
  SELECT CASE d
    CASE 0: DispName$ = "Colour"
    CASE 1: DispName$ = "Grayscale"
    CASE ELSE: DispName$ = "Mono"
  END SELECT
END FUNCTION

DEFINT A-Z
FUNCTION DiffName$ (d)
  SELECT CASE d
    CASE 0: DiffName$ = "Easy"
    CASE 1: DiffName$ = "Normal"
    CASE ELSE: DiffName$ = "Hard"
  END SELECT
END FUNCTION

DEFINT A-Z
SUB Disc (cx, cy, r, c)
  ' Filled circle made of horizontal lines
  FOR k = -r TO r
    w = INT(SQR(r * r - k * k) + .5)
    LINE (cx - w, cy + k)-(cx + w, cy + k), c
  NEXT
END SUB

DEFINT A-Z
SUB DrawCarAt (x!, y!, a!, clr, ws)
  ca! = COS(a!): sa! = SIN(a!)
  ' Wheels
  FOR k = -1 TO 1 STEP 2
    FOR j = -1 TO 1 STEP 2
      wx! = x! + ca! * 2.6 * k - sa! * 2.3 * j
      wy! = y! + sa! * 2.6 * k + ca! * 2.3 * j
      LINE (wx! - ca!, wy! - sa!)-(wx! + ca!, wy! + sa!), 0
    NEXT
  NEXT
  ' Body
  fx! = ca! * 4: fy! = sa! * 4
  FOR w = -3 TO 3
    ox! = -sa! * w * .6: oy! = ca! * w * .6
    LINE (x! - fx! + ox!, y! - fy! + oy!)-(x! + fx! + ox!, y! + fy! + oy!), clr
  NEXT
  ' Window colours. ws <> 0 marks the player's car.
  IF dispMode = 0 THEN
    IF ws THEN wc = 15 ELSE wc = 0
    rc = 8
  ELSE
    IF clr = 0 THEN wc = 7 ELSE wc = 0
    rc = wc
  END IF
  ' Windscreen
  wx! = x! + ca! * 1.5: wy! = y! + sa! * 1.5
  LINE (wx! - sa! * 1.5, wy! + ca! * 1.5)-(wx! + sa! * 1.5, wy! - ca! * 1.5), wc
  ' Rear window
  wx! = x! - ca! * 2: wy! = y! - sa! * 2
  LINE (wx! - sa! * 1.2, wy! + ca! * 1.2)-(wx! + sa! * 1.2, wy! - ca! * 1.2), rc
  ' Gray/mono: the player's car has a black racing stripe
  IF ws AND dispMode > 0 THEN
    LINE (x! - ca! * 4, y! - sa! * 4)-(x! + ca! * 4, y! + sa! * 4), 0
  END IF
END SUB

DEFINT A-Z
SUB DrawFrame
  LINE (0, 0)-(319, 199), 1, B
  LINE (2, 2)-(317, 197), 9, B
  FOR x = 4 TO 312 STEP 4
    IF (x \ 4) MOD 2 = 0 THEN c1 = 15: c2 = 8 ELSE c1 = 8: c2 = 15
    LINE (x, 4)-STEP(3, 1), c1, BF
    LINE (x, 6)-STEP(3, 1), c2, BF
  NEXT
END SUB

DEFINT A-Z
SUB DrawHUD
  lap = (car(1).passed - 1) \ nwp + 1
  IF lap < 1 THEN lap = 1
  IF lap > nLaps THEN lap = nLaps
  pl = 1
  FOR k = 1 TO nCars
    IF ord(k) = 1 THEN pl = k
  NEXT
  IF car(1).fin THEN t& = car(1).ftime ELSE t& = frameNo
  ' The clock stands at zero during the start countdown
  IF raceOn = 0 THEN t& = 0

  COLOR 7: LOCATE 23, 2: PRINT "LAP";
  COLOR 14: PRINT STR$(lap); "/"; LTRIM$(STR$(nLaps));
  COLOR 7: LOCATE 23, 13: PRINT "POS";
  COLOR 14: PRINT STR$(pl); "/"; LTRIM$(STR$(nCars));
  COLOR 7: LOCATE 23, 25: PRINT "TIME ";
  COLOR 15: PRINT FmtTime$(t&);

  COLOR 7: LOCATE 24, 2: PRINT "SPEED";
  LINE (48, 185)-(129, 190), cDim, B
  w = INT(ABS(car(1).s) / (4 * spdK!) * 79)
  IF w > 79 THEN w = 79
  IF w > 60 THEN
    bc = 12
  ELSEIF w > 35 THEN
    bc = 14
  ELSE
    bc = 10
  END IF
  IF w > 0 THEN LINE (49, 186)-(49 + w, 189), bc, BF
  COLOR 7: LOCATE 24, 19: PRINT "BEST LAP ";
  COLOR 11
  IF car(1).best > 0 THEN
    PRINT FmtTime$(car(1).best);
  ELSE
    PRINT "--:--.-";
  END IF

  COLOR 7: LOCATE 25, 2: PRINT "ORDER";
  FOR k = 1 TO nCars
    c = ord(k)
    bx = 54 + (k - 1) * 14
    LINE (bx, 193)-STEP(10, 5), car(c).clr, BF
    IF dispMode = 0 THEN
      IF c = 1 THEN LINE (bx - 1, 192)-STEP(12, 7), 15, B
    ELSE
      LINE (bx, 193)-STEP(10, 5), 7, B
      IF c = 1 THEN LINE (bx + 3, 194)-STEP(4, 3), 0, BF
    END IF
  NEXT
END SUB

DEFINT A-Z
SUB DrawLights (n, c)
  ' Start lights panel: n lamps lit with colour c
  LINE (122, 48)-(198, 72), 0, BF
  LINE (122, 48)-(198, 72), 7, B
  FOR k = 0 TO 2
    IF k < n THEN cc = c ELSE cc = 8
    Disc 136 + k * 24, 60, 7, cc
  NEXT
END SUB

DEFINT A-Z
SUB DrawMainScreen
  SCREEN 7, , 0, 0
  CLS
  DrawFrame
  BigText "CAR RACE", 64, 22, 3, 15, 15, 8, 0
  CenterText 7, "~ 2D Lap Racing ~", 11
  ' Decorative road with cars
  LINE (4, 150)-(315, 174), 8, BF
  FOR x = 4 TO 312 STEP 8
    IF (x \ 8) MOD 2 = 0 THEN c = 12 ELSE c = 15
    LINE (x, 149)-STEP(7, 0), c
    LINE (x, 175)-STEP(7, 0), c
  NEXT
  FOR x = 12 TO 300 STEP 24
    LINE (x, 162)-STEP(11, 0), 15
  NEXT
  DrawCarAt 250, 156, 0, 12, 1
  DrawCarAt 222, 168, 0, 9, 0
  DrawCarAt 190, 156, 0, 14, 0
  DrawCarAt 150, 168, 0, 13, 0
  DrawCarAt 100, 156, 0, 11, 0
  ' Finish line
  FOR y = 150 TO 172 STEP 2
    FOR k = 0 TO 1
      IF ((y \ 2) + k) MOD 2 = 0 THEN c = 15 ELSE c = 0
      LINE (280 + k * 2, y)-STEP(1, 1), c, BF
    NEXT
  NEXT
  CenterText 24, "Arrows: Select   Enter: Confirm", cDim
END SUB

DEFINT A-Z
SUB DrawMiniMap (m, x0, y0, sz)
  LoadMap m
  IF dispMode = 0 THEN g = groundC ELSE g = cGround
  gv = cGravel
  IF dispMode = 0 AND g = 7 THEN gv = 6
  FOR r = 0 TO 10
    FOR c = 0 TO 19
      SELECT CASE tile(c, r)
        CASE 35: cc = cRoad
        CASE 58: cc = gv
        CASE 84: cc = cTreeRim
        CASE 126: cc = cWater
        CASE 66: cc = cMiniB
        CASE ELSE: cc = g
      END SELECT
      LINE (x0 + c * sz, y0 + r * sz)-STEP(sz - 1, sz - 1), cc, BF
    NEXT
  NEXT
  LINE (x0 - 2, y0 - 2)-(x0 + 20 * sz + 1, y0 + 11 * sz + 1), 15, B
  ' Start line
  sx = INT(wpx(0) * sz / 16) + x0
  sy = INT(wpy(0) * sz / 16) + y0
  IF cRoad = 15 THEN lc = 0 ELSE lc = 15
  IF ABS(COS(startA!)) > .5 THEN
    LINE (sx, sy - sz)-(sx, sy + sz - 1), lc
  ELSE
    LINE (sx - sz, sy)-(sx + sz - 1, sy), lc
  END IF
END SUB

DEFINT A-Z
SUB DrawTile (c, r)
  x = c * 16: y = r * 16
  t = tile(c, r)
  ' Ground colour: per track in colour mode, fixed in gray/mono modes
  IF dispMode = 0 THEN g = groundC ELSE g = cGround
  gv = cGravel
  IF dispMode = 0 AND g = 7 THEN gv = 6
  SELECT CASE t
    CASE 35
      ' Asphalt with kerbs
      LINE (x, y)-STEP(15, 15), cRoad, BF
      FOR k = 0 TO 12 STEP 4
        IF NOT IsRoad(c, r - 1) THEN LINE (x + k, y)-STEP(1, 0), cKerbA: LINE (x + k + 2, y)-STEP(1, 0), cKerbB
        IF NOT IsRoad(c, r + 1) THEN LINE (x + k, y + 15)-STEP(1, 0), cKerbA: LINE (x + k + 2, y + 15)-STEP(1, 0), cKerbB
        IF NOT IsRoad(c - 1, r) THEN LINE (x, y + k)-STEP(0, 1), cKerbA: LINE (x, y + k + 2)-STEP(0, 1), cKerbB
        IF NOT IsRoad(c + 1, r) THEN LINE (x + 15, y + k)-STEP(0, 1), cKerbA: LINE (x + 15, y + k + 2)-STEP(0, 1), cKerbB
      NEXT
    CASE 58
      ' Gravel trap (dashed stripes in mono mode)
      LINE (x, y)-STEP(15, 15), gv, BF
      IF cGravDot >= 0 THEN
        FOR yy = y + 2 TO y + 14 STEP 4
          LINE (x, yy)-(x + 15, yy), cGravDot, , &HCCCC
        NEXT
      END IF
    CASE 126
      ' Water
      LINE (x, y)-STEP(15, 15), cWater, BF
      LINE (x + 2, y + 5)-STEP(2, -1), cWave: LINE (x + 4, y + 4)-STEP(2, 1), cWave
      LINE (x + 9, y + 11)-STEP(2, -1), cWave: LINE (x + 11, y + 10)-STEP(2, 1), cWave
    CASE ELSE
      LINE (x, y)-STEP(15, 15), g, BF
  END SELECT
  SELECT CASE t
    CASE 84
      ' Tree seen from above: shadow, rim, top, highlight
      IF cTreeSh >= 0 THEN Disc x + 9, y + 9, 6, cTreeSh
      Disc x + 7, y + 7, 6, cTreeRim
      Disc x + 6, y + 6, 4, cTreeTop
      IF cTreeHi >= 0 THEN Disc x + 5, y + 5, 1, cTreeHi
    CASE 66
      ' Building seen from above: roof only
      sh = 0
      IF dispMode = 0 AND g = 7 THEN sh = 8
      IF dispMode = 1 THEN sh = 8
      LINE (x + 3, y + 3)-(x + 15, y + 15), sh, BF
      SELECT CASE (c * 2 + r) MOD 3
        CASE 0
          ' Pitched roof, ridge left to right
          LINE (x + 1, y + 1)-(x + 13, y + 6), cRoofA1, BF
          LINE (x + 1, y + 7)-(x + 13, y + 13), cRoofA2, BF
          IF cRidge >= 0 THEN LINE (x + 1, y + 7)-(x + 13, y + 7), cRidge
        CASE 1
          ' Pitched roof, ridge top to bottom
          LINE (x + 1, y + 1)-(x + 6, y + 13), cRoofB1, BF
          LINE (x + 7, y + 1)-(x + 13, y + 13), cRoofB2, BF
          IF cRidge >= 0 THEN LINE (x + 7, y + 1)-(x + 7, y + 13), cRidge
        CASE ELSE
          ' Flat roof with an air conditioner
          LINE (x + 1, y + 1)-(x + 13, y + 13), cFlat, BF
          LINE (x + 4, y + 4)-STEP(3, 3), cAC, BF
      END SELECT
      LINE (x + 1, y + 1)-(x + 13, y + 13), cOutline, B
  END SELECT
END SUB

DEFINT A-Z
SUB DrawTrack
  CLS
  FOR r = 0 TO 10
    FOR c = 0 TO 19
      DrawTile c, r
    NEXT
  NEXT
  ' Chequered start/finish line
  sx = INT(wpx(0)): sy = INT(wpy(0))
  IF ABS(COS(startA!)) > .5 THEN
    FOR y = sy - 16 TO sy + 14 STEP 2
      FOR k = 0 TO 1
        IF ((y \ 2) + k) MOD 2 = 0 THEN cc = 15 ELSE cc = 0
        LINE (sx - 2 + k * 2, y)-STEP(1, 1), cc, BF
      NEXT
    NEXT
  ELSE
    FOR x = sx - 16 TO sx + 14 STEP 2
      FOR k = 0 TO 1
        IF ((x \ 2) + k) MOD 2 = 0 THEN cc = 15 ELSE cc = 0
        LINE (x, sy - 2 + k * 2)-STEP(1, 1), cc, BF
      NEXT
    NEXT
  END IF
  ' Dashboard area
  LINE (0, 176)-(319, 199), 0, BF
  LINE (0, 176)-(319, 176), 8
END SUB

DEFINT A-Z
FUNCTION EscHit
  EscHit = escFlag
  escFlag = 0
END FUNCTION

DEFINT A-Z
SUB FlushKeys
  DO WHILE INKEY$ <> ""
  LOOP
END SUB

DEFINT A-Z
FUNCTION FmtTime$ (f&)
  t10& = INT(f& / 1.82065)
  m = t10& \ 600
  s = (t10& \ 10) MOD 60
  d = t10& MOD 10
  FmtTime$ = RIGHT$("0" + LTRIM$(STR$(m)), 2) + ":" + RIGHT$("0" + LTRIM$(STR$(s)), 2) + "." + LTRIM$(STR$(d))
END FUNCTION

DEFINT A-Z
FUNCTION GetKey
  DO
    k$ = INKEY$
  LOOP WHILE k$ = ""
  IF LEN(k$) = 2 THEN GetKey = 256 + ASC(RIGHT$(k$, 1)) ELSE GetKey = ASC(k$)
END FUNCTION

DEFINT A-Z
FUNCTION Held (id)
  IF ctrlMode = 0 THEN
    SELECT CASE id
      CASE 1: Held = kd(72) OR kd(17)
      CASE 2: Held = kd(80) OR kd(31)
      CASE 3: Held = kd(75) OR kd(30)
      CASE 4: Held = kd(77) OR kd(32)
    END SELECT
  ELSE
    ' INKEY$ mode: a key counts as held for a few frames after it repeats
    IF id <= 2 THEN w = 7 ELSE w = 5
    Held = (frameNo - seen(id) <= w)
  END IF
END FUNCTION

DEFINT A-Z
SUB InitTables
  RESTORE ColorData
  FOR i = 1 TO 8
    READ clrTab(i), clrName$(i)
  NEXT
  RESTORE NameData
  FOR i = 1 TO 8
    READ drvName$(i)
  NEXT
  RESTORE MapData
  FOR m = 1 TO NMAP
    READ mapName$(m), mapGround(m), n
    FOR j = 1 TO n * 2: READ d: NEXT
    FOR j = 1 TO 11: READ d$: NEXT
  NEXT
  ' Default settings
  sndOn = 1: engOn = 1: ctrlMode = 0: gameSpd = 1: steerLv = 1: dispMode = 0
  selMap = 1: nCars = 6: nLaps = 3: diff = 1: pColor = 1
END SUB

DEFINT A-Z
FUNCTION IsRoad (c, r)
  IF c < 0 OR c > 19 OR r < 0 OR r > 10 THEN
    IsRoad = 0
  ELSE
    IsRoad = (tile(c, r) = 35)
  END IF
END FUNCTION

DEFINT A-Z
SUB Jingle (m$)
  IF sndOn THEN PLAY "MF" + m$
END SUB

DEFINT A-Z
SUB KbdRate (v)
  ' Set keyboard repeat rate (0 = fastest, 250 ms delay).
  ' A short delay makes held keys respond quickly.
  t! = TIMER
  DO: LOOP WHILE (INP(&H64) AND 2) AND ABS(TIMER - t!) < .2
  OUT &H60, &HF3
  t! = TIMER
  DO: LOOP WHILE (INP(&H64) AND 2) AND ABS(TIMER - t!) < .2
  OUT &H60, v
  t! = TIMER
  DO: LOOP WHILE ABS(TIMER - t!) < .06
  FlushKeys
END SUB

DEFINT A-Z
SUB LoadMap (m)
  RESTORE MapData
  FOR k = 1 TO m
    READ nm$, gc, n
    IF k = m THEN
      groundC = gc: nwp = n
      FOR j = 0 TO n - 1
        READ wx, wy
        wpx(j) = wx * 16: wpy(j) = wy * 16
      NEXT
      FOR r = 0 TO 10
        READ row$
        FOR c = 0 TO 19
          tile(c, r) = ASC(MID$(row$, c + 1, 1))
        NEXT
      NEXT
    ELSE
      FOR j = 1 TO n * 2: READ d: NEXT
      FOR j = 1 TO 11: READ row$: NEXT
    END IF
  NEXT
  ' Corner sharpness (used by the computer drivers to brake)
  FOR j = 0 TO nwp - 1
    p = (j + nwp - 1) MOD nwp: q = (j + 1) MOD nwp
    a1! = Ang2!(wpy(j) - wpy(p), wpx(j) - wpx(p))
    a2! = Ang2!(wpy(q) - wpy(j), wpx(q) - wpx(j))
    wpturn(j) = ABS(NormA!(a2! - a1!))
  NEXT
  startA! = Ang2!(wpy(1) - wpy(0), wpx(1) - wpx(0))
END SUB

DEFINT A-Z
SUB LoadSettings
  ' A missing or damaged file leaves the default settings in place
  ioErr = 0
  ON ERROR GOTO IOFail
  OPEN "CARRACE.CFG" FOR INPUT AS #1
  IF ioErr THEN
    ON ERROR GOTO 0
    EXIT SUB
  END IF
  FOR k = 1 TO 11
    IF EOF(1) THEN EXIT FOR
    INPUT #1, v
    IF ioErr THEN EXIT FOR
    SELECT CASE k
      CASE 1: sndOn = v
      CASE 2: engOn = v
      CASE 3: ctrlMode = v
      CASE 4: gameSpd = v
      CASE 5: selMap = v
      CASE 6: nCars = v
      CASE 7: nLaps = v
      CASE 8: diff = v
      CASE 9: pColor = v
      CASE 10: steerLv = v
      CASE 11: dispMode = v
    END SELECT
  NEXT
  CLOSE #1
  ON ERROR GOTO 0
  sndOn = Clamp(sndOn, 0, 1): engOn = Clamp(engOn, 0, 1)
  ctrlMode = Clamp(ctrlMode, 0, 1): gameSpd = Clamp(gameSpd, 0, 2)
  selMap = Clamp(selMap, 1, NMAP): nCars = Clamp(nCars, 2, 8)
  nLaps = Clamp(nLaps, 1, MAXLAPS): diff = Clamp(diff, 0, 2)
  pColor = Clamp(pColor, 1, 8): steerLv = Clamp(steerLv, 0, 2)
  dispMode = Clamp(dispMode, 0, 2)
END SUB

DEFINT A-Z
FUNCTION MainMenu
  DrawMainScreen
  it$ = "PLAY    SETTINGSABOUT   EXIT    "
  sel = 1
  DO
    FOR k = 1 TO 4
      MenuLine 9 + k * 2, RTRIM$(MID$(it$, (k - 1) * 8 + 1, 8)), (k = sel)
    NEXT
    k = GetKey
    SELECT CASE k
      CASE 256 + 72
        sel = sel - 1: IF sel < 1 THEN sel = 4
        Bip 700, 1
      CASE 256 + 80
        sel = sel + 1: IF sel > 4 THEN sel = 1
        Bip 700, 1
      CASE 13, 32
        Bip 1200, 1
        MainMenu = sel
        EXIT FUNCTION
      CASE 27
        sel = 4
    END SELECT
  LOOP
END FUNCTION

DEFINT A-Z
SUB MenuLine (row, t$, sel)
  IF sel THEN
    COLOR 14: s$ = ">> " + t$ + " <<"
  ELSE
    COLOR 7: s$ = "   " + t$ + "   "
  END IF
  LOCATE row, (40 - LEN(s$)) \ 2 + 1: PRINT s$;
END SUB

DEFINT A-Z
FUNCTION NormA! (a!)
  b! = a!
  DO WHILE b! > PI: b! = b! - 2 * PI: LOOP
  DO WHILE b! < -PI: b! = b! + 2 * PI: LOOP
  NormA! = b!
END FUNCTION

DEFINT A-Z
FUNCTION OnRoad (x!, y!)
  ' True when the whole car (a 7x7 box around x,y) is on asphalt
  OnRoad = 0
  IF x! < 3 OR x! > 316 OR y! < 3 OR y! > 172 THEN EXIT FUNCTION
  c1 = INT((x! - 3) / 16): c2 = INT((x! + 3) / 16)
  r1 = INT((y! - 3) / 16): r2 = INT((y! + 3) / 16)
  IF tile(c1, r1) <> 35 OR tile(c2, r1) <> 35 THEN EXIT FUNCTION
  IF tile(c1, r2) <> 35 OR tile(c2, r2) <> 35 THEN EXIT FUNCTION
  OnRoad = -1
END FUNCTION

DEFINT A-Z
FUNCTION Ordinal$ (n)
  SELECT CASE n
    CASE 1: o$ = "st"
    CASE 2: o$ = "nd"
    CASE 3: o$ = "rd"
    CASE ELSE: o$ = "th"
  END SELECT
  Ordinal$ = LTRIM$(STR$(n)) + o$
END FUNCTION

DEFINT A-Z
SUB PauseGame
  SpeakerOff
  ' Copy the visible frame and draw the pause box on it
  PCOPY visPg, drawPg
  LINE (64, 68)-(255, 116), 0, BF
  LINE (64, 68)-(255, 116), 15, B
  COLOR 14: LOCATE 10, 18: PRINT "PAUSED";
  COLOR 7: LOCATE 12, 11: PRINT "ESC/Enter : Resume";
  LOCATE 13, 11: PRINT "Q         : Quit race";
  ShowPage
  IF ctrlMode = 0 THEN
    ' Wait until ESC is released, or its key repeat ends the pause at once
    t! = TIMER
    DO
    LOOP WHILE INP(&H60) = 1 AND ABS(TIMER - t!) < 1
  END IF
  FlushKeys
  DO
    k = GetKey
    IF k = 27 OR k = 13 THEN EXIT DO
    IF k = 81 OR k = 113 THEN quitRace = 1: EXIT DO
  LOOP
  IF ctrlMode = 0 THEN
    ' Wait until ESC is released
    t! = TIMER
    DO
    LOOP WHILE INP(&H60) = 1 AND ABS(TIMER - t!) < 1
  END IF
  ERASE kd
  escFlag = 0
  FlushKeys
  lastT! = TIMER
END SUB

DEFINT A-Z
SUB Physics (i, thr!, st!)
  mx! = 4 * spdK! * car(i).skill
  s! = car(i).s

  IF thr! > 0 THEN
    IF s! < 0 THEN
      s! = s! + .4
    ELSEIF s! < mx! THEN
      s! = s! + .22 * spdK!
      IF s! > mx! THEN s! = mx!
    END IF
  ELSEIF thr! < 0 THEN
    IF s! > 0 THEN
      s! = s! - .4
      IF s! < 0 THEN s! = 0
    ELSE
      s! = s! - .15
    END IF
  ELSE
    s! = s! * .95
    IF ABS(s!) < .05 THEN s! = 0
  END IF
  IF s! > mx! THEN s! = s! - (s! - mx!) * .25
  IF s! < -mx! * .45 THEN s! = -mx! * .45

  ' Steering: full lock is reached already at low speed
  f! = ABS(s!) / .8
  IF f! > 1 THEN f! = 1
  IF s! < 0 THEN f! = -f!
  a! = NormA!(car(i).a + st! * turnR! * f!)
  car(i).a = a!
  ' Tyres scrub off a little speed in fast turns (helps cornering)
  IF st! <> 0 AND s! > 3 * spdK! THEN s! = s! * .985

  nx! = car(i).x + COS(a!) * s!
  ny! = car(i).y + SIN(a!) * s!
  ' The track edge is a wall: slide along it when possible
  IF OnRoad(nx!, ny!) THEN
    car(i).x = nx!: car(i).y = ny!
  ELSEIF OnRoad(nx!, car(i).y) THEN
    car(i).x = nx!: s! = s! * .85
    IF i = 1 AND ABS(s!) > 2 AND sfxT = 0 THEN Sfx 120, 1
  ELSEIF OnRoad(car(i).x, ny!) THEN
    car(i).y = ny!: s! = s! * .85
    IF i = 1 AND ABS(s!) > 2 AND sfxT = 0 THEN Sfx 120, 1
  ELSE
    IF i = 1 AND ABS(s!) > 1 THEN Sfx 90, 2
    s! = -s! * .3
  END IF
  car(i).s = s!
END SUB

DEFINT A-Z
SUB PlayMenu
  sel = 1: redraw = 1
  DO
    IF redraw THEN
      SCREEN 7, , 0, 0
      CLS
      DrawFrame
      CenterText 3, "RACE SETUP", 15
      CenterText 24, "Left/Right: Change  Enter: Select", cDim
      redraw = 0: mapDirty = 1
    END IF
    CfgLine 6, "Track", mapName$(selMap), (sel = 1)
    CfgLine 7, "Cars", LTRIM$(STR$(nCars)), (sel = 2)
    CfgLine 8, "Laps", LTRIM$(STR$(nLaps)), (sel = 3)
    CfgLine 9, "Difficulty", DiffName$(diff), (sel = 4)
    CfgLine 10, "Your Car", clrName$(pColor), (sel = 5)
    LINE (298, 73)-STEP(10, 5), clrTab(pColor), BF
    MenuLine 12, "START RACE", (sel = 6)
    MenuLine 13, "BACK", (sel = 7)
    IF mapDirty THEN
      CenterText 15, "Track: " + mapName$(selMap), 11
      LINE (104, 124)-(215, 182), 0, BF
      DrawMiniMap selMap, 110, 126, 5
      mapDirty = 0
    END IF

    k = GetKey
    d = 0
    SELECT CASE k
      CASE 256 + 72
        sel = sel - 1: IF sel < 1 THEN sel = 7
        Bip 700, 1
      CASE 256 + 80
        sel = sel + 1: IF sel > 7 THEN sel = 1
        Bip 700, 1
      CASE 256 + 75: d = -1
      CASE 256 + 77: d = 1
      CASE 13, 32
        IF sel = 6 THEN
          Bip 1200, 1
          SaveSettings
          Race
          redraw = 1
        ELSEIF sel = 7 THEN
          SaveSettings
          EXIT SUB
        ELSE
          d = 1
        END IF
      CASE 27
        SaveSettings
        EXIT SUB
    END SELECT
    IF d <> 0 THEN
      Bip 900, 1
      SELECT CASE sel
        CASE 1
          selMap = selMap + d
          IF selMap < 1 THEN selMap = NMAP
          IF selMap > NMAP THEN selMap = 1
          mapDirty = 1
        CASE 2
          nCars = nCars + d
          IF nCars < 2 THEN nCars = 8
          IF nCars > 8 THEN nCars = 2
        CASE 3
          nLaps = nLaps + d
          IF nLaps < 1 THEN nLaps = MAXLAPS
          IF nLaps > MAXLAPS THEN nLaps = 1
        CASE 4
          diff = (diff + d + 3) MOD 3
        CASE 5
          pColor = pColor + d
          IF pColor < 1 THEN pColor = 8
          IF pColor > 8 THEN pColor = 1
      END SELECT
    END IF
  LOOP
END SUB

DEFINT A-Z
SUB PollInput
  IF ctrlMode = 0 THEN
    ' Read the keyboard controller directly (several keys at once)
    k = INP(&H60)
    IF k < 128 THEN
      IF k = 1 AND kd(1) = 0 THEN escFlag = 1
      kd(k) = 1
    ELSE
      kd(k - 128) = 0
    END IF
    ' Empty the BIOS key buffer (prevents the buffer-full beep)
    DEF SEG = 0
    POKE &H41A, PEEK(&H41C)
    DEF SEG
  ELSE
    k$ = INKEY$
    DO WHILE k$ <> ""
      IF LEN(k$) = 2 THEN
        SELECT CASE ASC(RIGHT$(k$, 1))
          CASE 72: seen(1) = frameNo
          CASE 80: seen(2) = frameNo
          CASE 75: seen(3) = frameNo
          CASE 77: seen(4) = frameNo
        END SELECT
      ELSE
        SELECT CASE UCASE$(k$)
          CASE "W": seen(1) = frameNo
          CASE "S": seen(2) = frameNo
          CASE "A": seen(3) = frameNo
          CASE "D": seen(4) = frameNo
          CASE CHR$(27): escFlag = 1
        END SELECT
      END IF
      k$ = INKEY$
    LOOP
  END IF
END SUB

DEFINT A-Z
SUB Progress (i)
  ' Checkpoints 1..nwp-1 are passed by driving near them. Checkpoint 0
  ' is the start/finish line: it only counts when the car really
  ' crosses the line forwards, after all other checkpoints of the lap.
  n = car(i).nxt
  ca! = COS(startA!): sa! = SIN(startA!)
  rx! = car(i).x - wpx(0): ry! = car(i).y - wpy(0)
  d! = rx! * ca! + ry! * sa!
  ld! = car(i).ld
  car(i).ld = d!
  IF n = 0 THEN
    hit = 0
    IF ld! < 0 AND d! >= 0 THEN
      IF ABS(ry! * ca! - rx! * sa!) < LINEW THEN hit = -1
    END IF
  ELSE
    dx! = wpx(n) - car(i).x
    dy! = wpy(n) - car(i).y
    hit = (dx! * dx! + dy! * dy! < WPR2)
  END IF
  IF hit THEN
    car(i).passed = car(i).passed + 1
    ' Laps driven after the finish do not count for the best lap
    IF n = 0 AND car(i).passed > 1 AND car(i).fin = 0 THEN
      lt& = frameNo - car(i).lapst
      car(i).lapst = frameNo
      IF car(i).best = 0 OR lt& < car(i).best THEN car(i).best = lt&
      IF i = 1 THEN Sfx 988, 3
    END IF
    car(i).nxt = (n + 1) MOD nwp
    IF car(i).fin = 0 AND car(i).passed >= nLaps * nwp + 1 THEN
      finCount = finCount + 1
      car(i).fin = finCount
      car(i).ftime = frameNo
      IF i = 1 THEN Sfx 1319, 8
    END IF
  END IF
END SUB

DEFINT A-Z
SUB Race
  LoadMap selMap
  spdK! = .8 + gameSpd * .2
  turnR! = .17 + steerLv * .05
  ' Page 2 holds the static background (the track)
  SCREEN 7, , 2, 0
  DrawTrack
  SetupCars
  ' Pages 0 and 1 are flipped: draw on one while the other is shown
  drawPg = 1: visPg = 0
  SCREEN 7, , drawPg, visPg
  ERASE kd
  escFlag = 0: quitRace = 0: finCount = 0: wwCount = 0: sfxT = 0
  FlushKeys
  RankCars

  ' Countdown lights
  raceOn = 0
  frameNo = 0
  lastT! = TIMER
  FOR cd = 0 TO 53
    WaitFrame
    IF cd MOD 18 = 0 THEN Sfx 440, 4
    SoundTick
    RenderRace
    lit = cd \ 18 + 1
    DrawLights lit, 12
    COLOR 15: LOCATE 11, 20: PRINT LTRIM$(STR$(4 - lit));
    ShowPage
    IF EscHit THEN PauseGame
    IF quitRace THEN EXIT FOR
  NEXT

  ' The race
  raceOn = 1
  frameNo = 0
  FOR k = 1 TO 5: seen(k) = -100: NEXT
  endF& = -1
  IF quitRace = 0 THEN Sfx 880, 10
  DO WHILE quitRace = 0
    WaitFrame
    IF EscHit THEN
      PauseGame
      IF quitRace THEN EXIT DO
    END IF

    FOR i = 1 TO nCars
      thr! = 0: st! = 0
      IF car(i).ai THEN
        AIControl i, thr!, st!
      ELSE
        IF Held(1) THEN thr! = 1
        IF Held(2) THEN thr! = -1
        IF Held(3) THEN st! = -1
        IF Held(4) THEN st! = st! + 1
      END IF
      Physics i, thr!, st!
    NEXT
    PollInput
    Collisions
    FOR i = 1 TO nCars
      Progress i
    NEXT
    RankCars

    ' Wrong way warning
    IF car(1).fin = 0 THEN
      n = car(1).nxt
      df! = NormA!(Ang2!(wpy(n) - car(1).y, wpx(n) - car(1).x) - car(1).a)
      IF ABS(df!) > 2.2 AND car(1).s > .5 THEN wwCount = wwCount + 1 ELSE wwCount = 0
    ELSE
      wwCount = 0
    END IF

    SoundTick
    RenderRace
    PollInput
    IF frameNo < 20 THEN
      DrawLights 3, 10
      COLOR 10: LOCATE 11, 19: PRINT "GO!";
    END IF
    IF wwCount > 12 AND (frameNo AND 4) THEN
      COLOR 12: LOCATE 8, 16: PRINT "WRONG WAY!";
    END IF
    IF endF& >= 0 THEN
      FOR k = 1 TO nCars
        IF ord(k) = 1 THEN pl = k
      NEXT
      COLOR 14: LOCATE 9, 15: PRINT " RACE OVER! ";
      m$ = " You are " + Ordinal$(pl) + " "
      COLOR 15: LOCATE 10, (40 - LEN(m$)) \ 2 + 1: PRINT m$;
    ELSEIF car(1).passed > 1 AND (car(1).passed - 1) \ nwp = nLaps - 1 AND nLaps > 1 THEN
      IF frameNo - car(1).lapst < 30 THEN
        COLOR 11: LOCATE 9, 16: PRINT "FINAL LAP!";
      END IF
    END IF
    ShowPage

    ' End of race check
    IF car(1).fin > 0 AND endF& < 0 THEN
      endF& = frameNo
      car(1).ai = 1: car(1).skill = .6
      car(1).ox = 0: car(1).oy = 0
    END IF
    IF endF& >= 0 THEN
      IF frameNo - endF& > 90 OR finCount = nCars THEN EXIT DO
    END IF
  LOOP
  SpeakerOff
  FlushKeys
  IF quitRace = 0 THEN Results
END SUB

DEFINT A-Z
SUB RankCars
  FOR i = 1 TO nCars
    IF car(i).fin THEN
      prg(i) = 1000000! - car(i).fin * 1000!
    ELSE
      n = car(i).nxt
      dx! = wpx(n) - car(i).x: dy! = wpy(n) - car(i).y
      prg(i) = car(i).passed * 1000! - SQR(dx! * dx! + dy! * dy!)
    END IF
    ord(i) = i
  NEXT
  FOR i = 2 TO nCars
    j = i
    DO WHILE j > 1
      IF prg(ord(j)) > prg(ord(j - 1)) THEN SWAP ord(j), ord(j - 1): j = j - 1 ELSE EXIT DO
    LOOP
  NEXT
END SUB

DEFINT A-Z
SUB RenderRace
  ' Build the next frame on the hidden page
  PCOPY 2, drawPg
  FOR i = nCars TO 1 STEP -1
    DrawCarAt car(i).x, car(i).y, car(i).a, car(i).clr, (i = 1)
  NEXT
  DrawHUD
END SUB

DEFINT A-Z
SUB Results
  SCREEN 7, , 0, 0
  CLS
  DrawFrame
  CenterText 3, "RESULTS", 15
  IF nLaps = 1 THEN l$ = " lap" ELSE l$ = " laps"
  CenterText 6, mapName$(selMap) + " -" + STR$(nLaps) + l$, 11
  COLOR 3
  LOCATE 8, 2: PRINT "POS";
  LOCATE 8, 9: PRINT "DRIVER";
  LOCATE 8, 21: PRINT "TIME";
  LOCATE 8, 31: PRINT "BEST LAP";
  pl = 1
  FOR k = 1 TO nCars
    i = ord(k)
    row = 8 + k
    IF i = 1 THEN COLOR 14: pl = k ELSE COLOR 7
    LOCATE row, 2: PRINT Ordinal$(k);
    LINE (48, (row - 1) * 8 + 1)-STEP(8, 5), car(i).clr, BF
    LOCATE row, 9: PRINT drvName$(i);
    LOCATE row, 20
    IF car(i).fin THEN
      PRINT FmtTime$(car(i).ftime);
    ELSE
      PRINT "  DNF";
    END IF
    LOCATE row, 31
    IF car(i).best > 0 THEN
      PRINT FmtTime$(car(i).best);
    ELSE
      PRINT "   -";
    END IF
  NEXT
  IF pl = 1 THEN
    CenterText 19, "CONGRATULATIONS! YOU WON!", 10
    CenterText 24, "Press any key to continue", cDim
    Jingle "T150 O3 L8 C E G O4 C4 P8 O3 G O4 C2"
  ELSE
    CenterText 19, "You finished " + Ordinal$(pl) + ".", 15
    CenterText 24, "Press any key to continue", cDim
    Jingle "T150 O3 L8 G E C P8 O2 G2"
  END IF
  FlushKeys
  k = GetKey
END SUB

DEFINT A-Z
SUB SaveSettings
  ' A write-protected disk must not stop the game: the file is skipped
  ioErr = 0
  ON ERROR GOTO IOFail
  OPEN "CARRACE.CFG" FOR OUTPUT AS #1
  IF ioErr = 0 THEN
    WRITE #1, sndOn, engOn, ctrlMode, gameSpd, selMap, nCars, nLaps, diff, pColor, steerLv, dispMode
    CLOSE #1
  END IF
  ON ERROR GOTO 0
END SUB

DEFINT A-Z
SUB SettingsMenu
  SCREEN 7, , 0, 0
  CLS
  DrawFrame
  CenterText 3, "SETTINGS", 15
  CenterText 24, "Left/Right: Change  Enter: Select", cDim
  sel = 1
  DO
    IF sndOn THEN a$ = "On" ELSE a$ = "Off"
    CfgLine 7, "Speaker Sound", a$, (sel = 1)
    IF engOn THEN a$ = "On" ELSE a$ = "Off"
    CfgLine 8, "Engine Sound", a$, (sel = 2)
    IF ctrlMode = 0 THEN a$ = "Port 60h" ELSE a$ = "INKEY$"
    CfgLine 9, "Controls", a$, (sel = 3)
    CfgLine 10, "Steering", SteerName$(steerLv), (sel = 4)
    CfgLine 11, "Game Speed", SpdName$(gameSpd), (sel = 5)
    CfgLine 12, "Display", DispName$(dispMode), (sel = 6)
    MenuLine 14, "SOUND TEST", (sel = 7)
    MenuLine 15, "SAVE AND BACK", (sel = 8)
    SELECT CASE sel
      CASE 1: h1$ = "Turns all PC speaker sounds on/off.": h2$ = ""
      CASE 2: h1$ = "Engine sound during the race.": h2$ = "(continuous tone via port 42h/61h)"
      CASE 3
        h1$ = "Port 60h: several keys at once."
        h2$ = "INKEY$: simple mode for emulators."
      CASE 4: h1$ = "How fast the car turns.": h2$ = "Higher = sharper steering."
      CASE 5: h1$ = "Overall speed of all cars.": h2$ = ""
      CASE 6: h1$ = "Colour, grayscale or two-colour": h2$ = "(mono) screen."
      CASE 7: h1$ = "Tests the speaker (tune + engine).": h2$ = ""
      CASE 8: h1$ = "Settings are saved to CARRACE.CFG": h2$ = ""
    END SELECT
    CenterText 17, h1$, 7
    CenterText 18, h2$, 7

    k = GetKey
    ' Clear an old "Sound is off!" message
    CenterText 20, "", 0
    d = 0
    SELECT CASE k
      CASE 256 + 72
        sel = sel - 1: IF sel < 1 THEN sel = 8
        Bip 700, 1
      CASE 256 + 80
        sel = sel + 1: IF sel > 8 THEN sel = 1
        Bip 700, 1
      CASE 256 + 75: d = -1
      CASE 256 + 77: d = 1
      CASE 13, 32
        IF sel = 7 THEN
          IF sndOn THEN
            Jingle "T180 O3 L16 C D E F G A B O4 C4"
            FOR f = 80 TO 600 STEP 20
              SpkSet f
              t! = TIMER
              DO: LOOP WHILE TIMER = t!
            NEXT
            SpeakerOff
          ELSE
            CenterText 20, "Sound is off!", 12
          END IF
        ELSEIF sel = 8 THEN
          SaveSettings
          EXIT SUB
        ELSE
          d = 1
        END IF
      CASE 27
        SaveSettings
        EXIT SUB
    END SELECT
    IF d <> 0 THEN
      SELECT CASE sel
        CASE 1: sndOn = 1 - sndOn
        CASE 2: engOn = 1 - engOn
        CASE 3: ctrlMode = 1 - ctrlMode
        CASE 4: steerLv = (steerLv + d + 3) MOD 3
        CASE 5: gameSpd = (gameSpd + d + 3) MOD 3
        CASE 6
          dispMode = (dispMode + d + 3) MOD 3
          SetTheme
          CenterText 24, "Left/Right: Change  Enter: Select", cDim
      END SELECT
      Bip 900, 1
    END IF
  LOOP
END SUB

DEFINT A-Z
SUB SetupCars
  ca! = COS(startA!): sa! = SIN(startA!)
  SELECT CASE diff
    CASE 0: bs! = .72
    CASE 1: bs! = .85
    CASE ELSE: bs! = .97
  END SELECT
  ci = 1
  FOR i = 1 TO nCars
    ' The player starts at the back of the grid
    IF i = 1 THEN g = nCars - 1 ELSE g = i - 2
    back! = 12 + (g \ 2) * 14
    side! = (g MOD 2) * 16 - 8
    car(i).x = wpx(0) - ca! * back! - sa! * side!
    car(i).y = wpy(0) - sa! * back! + ca! * side!
    car(i).a = startA!
    car(i).s = 0
    car(i).nxt = 0: car(i).passed = 0: car(i).fin = 0
    car(i).stuck = 0: car(i).rev = 0
    car(i).ftime = 0: car(i).lapst = 0: car(i).best = 0
    ' Signed distance to the start/finish line (negative = behind it)
    car(i).ld = (car(i).x - wpx(0)) * ca! + (car(i).y - wpy(0)) * sa!
    IF i = 1 THEN
      car(i).ai = 0
      car(i).skill = 1
      car(i).clr = clrTab(pColor)
      IF dispMode > 0 THEN car(i).clr = 15
      car(i).ox = 0: car(i).oy = 0
    ELSE
      car(i).ai = 1
      car(i).skill = bs! * (.93 + RND * .07)
      IF ci = pColor THEN ci = ci + 1
      car(i).clr = clrTab(ci)
      ci = ci + 1
      ' Gray: computer cars alternate light gray and black. Mono: all white.
      IF dispMode = 1 THEN car(i).clr = 7 * (i MOD 2)
      IF dispMode = 2 THEN car(i).clr = 15
      car(i).ox = RND * 8 - 4: car(i).oy = RND * 8 - 4
    END IF
  NEXT
END SUB

DEFINT A-Z
SUB SetTheme
  ' Palette and drawing colours for the chosen display mode
  PALETTE
  SELECT CASE dispMode
    CASE 0
      ' Full colour
      cRoad = 8: cGround = 2: cGravel = 7: cGravDot = -1
      cWater = 1: cWave = 9: cKerbA = 12: cKerbB = 15
      cTreeSh = 0: cTreeRim = 2: cTreeTop = 10: cTreeHi = -1
      cRoofA1 = 12: cRoofA2 = 4: cRoofB1 = 9: cRoofB2 = 1: cRidge = -1
      cFlat = 3: cAC = 7: cOutline = 0: cDim = 8: cMiniB = 4
    CASE 1
      ' Grayscale: black, dark gray, light gray and white only
      RESTORE GrayPal
      FOR i = 0 TO 15
        READ v
        PALETTE i, v
      NEXT
      cRoad = 8: cGround = 7: cGravel = 15: cGravDot = -1
      cWater = 0: cWave = 8: cKerbA = 15: cKerbB = 0
      cTreeSh = 0: cTreeRim = 8: cTreeTop = 15: cTreeHi = -1
      cRoofA1 = 15: cRoofA2 = 7: cRoofB1 = 15: cRoofB2 = 8: cRidge = -1
      cFlat = 8: cAC = 15: cOutline = 0: cDim = 7: cMiniB = 0
    CASE ELSE
      ' Two colours: black and white only
      FOR i = 1 TO 15
        IF i = 8 THEN PALETTE i, 0 ELSE PALETTE i, 15
      NEXT
      cRoad = 0: cGround = 15: cGravel = 15: cGravDot = 0
      cWater = 0: cWave = 15: cKerbA = 15: cKerbB = 0
      cTreeSh = -1: cTreeRim = 0: cTreeTop = 0: cTreeHi = 15
      cRoofA1 = 15: cRoofA2 = 15: cRoofB1 = 15: cRoofB2 = 15: cRidge = 0
      cFlat = 15: cAC = 0: cOutline = 0: cDim = 7: cMiniB = 0
  END SELECT
END SUB

DEFINT A-Z
SUB Sfx (f, t)
  sfxF = f: sfxT = t
END SUB

DEFINT A-Z
SUB ShowPage
  ' Show the page just drawn and draw the next frame on the other one
  visPg = drawPg
  drawPg = 1 - drawPg
  SCREEN 7, , drawPg, visPg
END SUB

DEFINT A-Z
FUNCTION Solid (x!, y!)
  Solid = NOT OnRoad(x!, y!)
END FUNCTION

DEFINT A-Z
SUB SoundTick
  IF sfxT > 0 THEN
    sfxT = sfxT - 1
    SpkSet sfxF
  ELSEIF engOn THEN
    SpkSet 55 + INT(ABS(car(1).s) * 40) + (frameNo AND 1) * 6
  ELSE
    SpkSet 0
  END IF
END SUB

DEFINT A-Z
SUB SpeakerOff
  OUT &H61, INP(&H61) AND 252
  spkOn = 0: curF = 0
END SUB

DEFINT A-Z
FUNCTION SpdName$ (d)
  SELECT CASE d
    CASE 0: SpdName$ = "Slow"
    CASE 1: SpdName$ = "Normal"
    CASE ELSE: SpdName$ = "Fast"
  END SELECT
END FUNCTION

DEFINT A-Z
SUB SpkSet (f)
  ' PC speaker: program PIT channel 2 for a square wave
  IF sndOn = 0 OR f <= 0 THEN
    IF spkOn THEN SpeakerOff
    EXIT SUB
  END IF
  IF f <> curF THEN
    dv& = 1193180 \ f
    OUT &H43, 182
    OUT &H42, dv& AND 255
    OUT &H42, dv& \ 256
    curF = f
  END IF
  IF spkOn = 0 THEN
    OUT &H61, INP(&H61) OR 3
    spkOn = 1
  END IF
END SUB

DEFINT A-Z
FUNCTION SteerName$ (d)
  SELECT CASE d
    CASE 0: SteerName$ = "Gentle"
    CASE 1: SteerName$ = "Normal"
    CASE ELSE: SteerName$ = "Sharp"
  END SELECT
END FUNCTION

DEFINT A-Z
SUB WaitFrame
  ' One frame per BIOS clock tick (about 18.2 per second)
  DO
    PollInput
  LOOP WHILE TIMER = lastT!
  lastT! = TIMER
  frameNo = frameNo + 1
END SUB
