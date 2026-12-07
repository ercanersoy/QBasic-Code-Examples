' 3DFPS.BAS - A 3D FPS game for DOS
' Copyright (C) 2026 Ercan Ersoy
' This code licensed under MIT License.
'
' This example mostly written by GitHub Copilot GPT-5.4 model mini and
' Claude Code Opus 5.5 model.

'Controls: W/S or Up/Down move, A/D or Left/Right turn, Q/E strafe,
'          J jumps, Space fires, Esc quits.
'Goal:     kill every monster, then walk to the exit door.
'
'The floor has heights: stairs, a sunken room, a balcony and crates to
'jump on. Steps up to STEPUP are climbed by walking.
'
'The keyboard interrupt (IRQ1) is masked while the game runs and the
'keyboard controller is polled directly, so Ctrl+Break does not work.
'Use Esc to quit.

DECLARE FUNCTION Blocked% (X!, Y!, R!, Z!)
DECLARE FUNCTION Num$ (N%, W%)
DECLARE FUNCTION SecondsSince! (T0!)
DECLARE FUNCTION Support% (X!, Y!, R!)
DECLARE SUB CastColumn (X%, RX%, RY%)
DECLARE SUB CastRay (RX%, RY%)
DECLARE SUB DrawColumn (X%, Best%, E1%, E2%)
DECLARE SUB PaintGaps (X%)
DECLARE SUB PaintGrad (X0%, A%, B%, G%, E1%, E2%)
DECLARE SUB DrawHud ()
DECLARE SUB DrawSpan (X0%, A%, B%, C%, E1%, E2%)
DECLARE SUB DrawSpriteCol (X0%, SX0%, I%, E1%, E2%, X%)
DECLARE SUB DrawStaticScreen ()
DECLARE SUB FireWeapon ()
DECLARE SUB LoadMap ()
DECLARE SUB LoadTextures ()
DECLARE SUB MiniRestore (X1%, Y1%, X2%, Y2%)
DECLARE SUB MiniTile (MX%, MY%)
DECLARE SUB MoveBody (X!, Y!, NX!, NY!, R!, Z!)
DECLARE SUB OpenDoors ()
DECLARE SUB RayOrigin ()
DECLARE SUB ReadKeys ()
DECLARE SUB RenderView ()
DECLARE SUB RestoreKeyboard ()
DECLARE SUB SetupPalette ()
DECLARE SUB ShowMessage (Msg$, C%)
DECLARE SUB UpdateEnemies ()
DECLARE SUB UpdateLights ()
DECLARE SUB UpdateMinimap ()
DECLARE SUB UpdatePlayer ()
DECLARE SUB UpdateTiming ()

DEFINT A-Z

'Map cells. Wall cells have odd numbers: (cell AND 1) <> 0 means wall,
'and cell \ 2 is the wall texture.
CONST MAPSIZE = 24
CONST CEMPTY = 0, CWALL = 1, CGOAL = 2, CDOOR = 3, CDOOROPEN = 5
CONST MAXENEMY = 16

'Heights are in 1/64 cell. A floor height digit in the map is 1/8 cell.
'Walls are CEILH high, the eye is EYEH above the feet. Wall cells get
'the height WALLH, so one test finds both walls and floor steps.
'Wall textures span from TEXBASE (the normal floor) up to CEILH.
CONST CEILH = 128, EYEH = 38, STEPUP = 20, WALLH = 30000, TEXBASE = 32

'3D view: 160x100 pixels at (80,50), drawn as 20 columns of 8 pixels.
'PLANE! is TAN(FOV / 2) for a 60 degree view, PROJ! = (VIEWW / 2) / PLANE!.
'A height of 1 cell is WALLSCALE! pixels high at distance 1.
CONST XOFF = 80, YOFF = 50, VIEWW = 160, VIEWH = 100, HALFH = 50
CONST COLS = 20, COLW = 8
CONST PLANE! = .57735, PROJ! = 138.564
CONST WALLSCALE! = 80, SHADETOP = 12

'Spans per view column (see CastColumn) and height changes kept per
'column for hiding sprites behind steps. SPW is the room one column
'takes in SpA% and SpCo%.
CONST MAXSP = 24, MAXCL = 8, SPW = MAXSP + 1
'Span colour codes for the gradients: floors of the 3 height sets and
'the ceiling. Their colour depends on the view row (see GradCol%).
CONST GFLOOR = -1, GCEIL = -4

'Monster size on screen at distance 1: half width = 0.45 cells *
'PROJ! / 2, height = 0.8 cells * WALLSCALE!.
CONST MONHW! = 31.177, MONSH! = 64

'Monster textures: TEXW x TEXH texels each, read from DATA lines.
'Texel X,Y of texture T is TexL%((T * TEXW + X) * TEXH + Y); after the
'textures comes one column of see-through texels at TEXOUT.
CONST TEXW = 12, TEXH = 16, NTEX = 2
CONST TXMONSTER = 0
CONST TEXOUT = NTEX * TEXW * TEXH

'Wall textures: WTW x WTH texels, stretched over the wall. A
'texel is a material: 0-9 are brightness steps around the distance
'shade of its column (6 = none), 10-23 fixed colours.
'ShadeTab%(material, shade) is the colour.
'Textures: 0 metal (#), 1 exit door shut, 2 exit door open
CONST WTW = 16, WTH = 16, NWTEX = 3, NMATERIAL = 24

'Gun picture: GUNW x GUNH pixels, drawn once at view pixel GUNX,GUNY.
'The 3D view paints each column it covers only down to the row above
'the gun there; below that only the see-through pixels beside the gun
'(at most MAXGAP boxes per column, see PaintGaps) get the background.
CONST GUNX = 120, GUNY = 74, GUNW = 24, GUNH = 26, MAXGAP = 12

'Colours: 32-47 wall shades, 80-84 ceiling bands, 100-114 floor bands
'(3 sets of 5: low, middle, high floors) (SetupPalette); 65-79, 90 and
'92-96 texture colours (LoadTextures). 90 (gun muzzle) and 92 (gun
'cells) are animated by UpdateLights.
CONST WALLBASE = 32, CEILBASE = 80, FLOORBASE = 100
CONST MUZZLECOL = 90, GLOWCOL = 92

'Minimap
CONST MINIX = 246, MINIY = 52, MTILE = 3

'Speeds are per second, distances in map cells, heights in 1/64 cell,
'angles in radians
CONST MOVESPEED! = 2.4, BACKSPEED! = 1.8, STRAFESPEED! = 1.8
CONST TURNSPEED! = 1.8, ENEMYSPEED! = .3
CONST JUMPSPEED! = 140, GRAVITY! = 256, RISESPEED! = 160
CONST PRADIUS! = .2, ERADIUS! = .25, CATCHDIST! = .35, CATCHZ = 40
CONST FIRECONE! = .1, HITRADIUS! = .3, FLASHTIME! = .12
CONST MAXDT! = .1, ANIMRATE! = 4
CONST TWOPI! = 6.283185, RAD2DEG! = 57.29578

'Keyboard scan codes
CONST KESC = 1, KQ = 16, KW = 17, KE = 18, KA = 30, KS = 31, KD = 32
CONST KJ = 36, KSPACE = 57, KUP = 72, KLEFT = 75, KRIGHT = 77, KDOWN = 80

DIM SHARED Map%(MAPSIZE - 1, MAPSIZE - 1)
'The same map as one row after the other, cell X,Y at Y * MAPSIZE + X,
'and the floor height of each cell (WALLH for walls)
DIM SHARED MapL%(MAPSIZE * MAPSIZE - 1), MapH%(MAPSIZE * MAPSIZE - 1)
DIM SHARED TexL%(TEXOUT + TEXH - 1)

'Wall texture columns (texture * WTW + column), each cut into runs of
'equal texels: run K covers texel rows WRunS..WRunE - 1 and is made of
'material WRunV.
DIM SHARED WTex%(NWTEX * WTW - 1, WTH - 1), WRunN%(NWTEX * WTW - 1)
DIM SHARED WRunS%(NWTEX * WTW - 1, WTH - 1), WRunE%(NWTEX * WTW - 1, WTH - 1)
DIM SHARED WRunV%(NWTEX * WTW - 1, WTH - 1)
DIM SHARED ShadeTab%(NMATERIAL - 1, 15)

'First row of the 10 row band each view row is in
DIM SHARED BandStart%(VIEWH - 1)
'Colour of gradient G (GFLOOR - set or GCEIL) at view row R:
'GradCol%((-1 - G) * VIEWH + R)
DIM SHARED GradCol%(4 * VIEWH - 1)

'Last view row the spans may paint in each column (rows below are gun)
'and the see-through boxes beside the gun below it: pixels GapX1..GapX2
'of the column, view rows GapY1..GapY2
DIM SHARED GunLim%(COLS - 1), GapN%(COLS - 1)
DIM SHARED GapX1%(COLS - 1, MAXGAP - 1), GapX2%(COLS - 1, MAXGAP - 1)
DIM SHARED GapY1%(COLS - 1, MAXGAP - 1), GapY2%(COLS - 1, MAXGAP - 1)

'Objects 1..EnemyCount% are the monsters, ObjZ% their floor height.
DIM SHARED ObjX!(MAXENEMY), ObjY!(MAXENEMY), ObjZ%(MAXENEMY), ObjOn%(MAXENEMY)

'Screen projection of each object, rebuilt every frame. X1..X2 and
'Y1..Y2 are the whole sprite, even the parts outside the view.
DIM SHARED SprX1%(MAXENEMY), SprX2%(MAXENEMY)
DIM SHARED SprY1%(MAXENEMY), SprY2%(MAXENEMY)
DIM SHARED SprZ%(MAXENEMY), SprTex%(MAXENEMY)

'Ray casting works in integers, which QBasic runs about five times
'faster than floating point: distances and positions in 1/256 cell,
'directions in 1/128.
'Per column: camera plane offset (1/128) and the distance to the wall
'found by the last ray cast.
DIM SHARED RayK%(COLS - 1), ColSD%(COLS - 1)
DIM SHARED RayPX!, RayPY!, RayPA!, RayEZ%, CurEZ%
'Columns that some sprite may cover this frame (they are painted after
'the sprites are sorted out; the others are painted while being cast)
DIM SHARED Cover%(COLS - 1)

'Each view column as a list of spans from top to bottom. With XB =
'X * SPW, span K starts at row SpA%(XB + K) and has colour SpCo%(XB + K)
'(a negative colour is a gradient); the spans are K = SpF%(X) .. MAXSP
'- 1, and SpA%(XB + MAXSP) is one row past the last.
DIM SHARED SpA%(COLS * SPW - 1), SpCo%(COLS * SPW - 1), SpF%(COLS - 1)

'Gradient rows that are already on the screen, so need no painting:
'rows 0..LastCeil% are ceiling, rows LastFlA%..(gun) are floor of
'gradient LastFlG%. -1 / VIEWH = nothing known (after a sprite).
DIM SHARED LastCeil%(COLS - 1), LastFlA%(COLS - 1), LastFlG%(COLS - 1)

'Where the floor steps along each column's ray: at distance ClSD% the
'rows below ClY% were already covered by nearer floor or steps.
DIM SHARED ClN%(COLS - 1), ClSD%(COLS - 1, MAXCL - 1), ClY%(COLS - 1, MAXCL - 1)

'Ray start (see RayOrigin) and the result of CastRay
DIM SHARED RayM0%, RayFX&, RayFY&, RayPX256&, RayPY256&
DIM SHARED HitSD%, HitSide%, HitM%

'Nearest visible sprite of each column and its visible rows
DIM SHARED ColBest%(COLS - 1), ColE1%(COLS - 1), ColE2%(COLS - 1)

'Sprite drawn in each column last frame (to skip unchanged columns)
DIM SHARED LastSN%(COLS - 1), LastSL%(COLS - 1), LastSR%(COLS - 1)
DIM SHARED LastST%(COLS - 1), LastSB%(COLS - 1), LastE2%(COLS - 1)

'Horizontal pieces of the sprite column being drawn (see DrawSpriteCol)
DIM SHARED SegA%(COLW + 1), SegT%(COLW + 1)

'Minimap marker positions as last drawn (-1 = not drawn)
DIM SHARED MiniEnX%(MAXENEMY), MiniEnY%(MAXENEMY)
DIM SHARED MiniPX%, MiniPY%, MiniDX%, MiniDY%

DIM SHARED KeyDown%(127)
DIM SHARED KeyHit%, QuitRequested%, FireQueued%, JumpQueued%, OldPicMask%

'CosA! and SinA! always hold COS(PA!) and SIN(PA!). PZ! is the height
'of the feet, VZ! the vertical speed (1/64 cell per second).
DIM SHARED PX!, PY!, PZ!, VZ!, PA!, CosA!, SinA!
DIM SHARED EnemyCount%, Kills%, GameOver%, Won%
DIM SHARED FrameDt!, StatT!, StatFrames%, FlashLeft!, AnimT!, Fps%
DIM SHARED LightLv%, MuzzleOn%, StepNo%

'HUD values as last printed (-1 = not printed yet)
DIM SHARED HudKills%, HudTX%, HudTY%, HudDeg%, HudFps%, HudWarn%

'--- Setup ---------------------------------------------------------------

SCREEN 13
SetupPalette
LoadMap
LoadTextures
PZ! = Support%(PX!, PY!, PRADIUS!)
FOR I = 1 TO EnemyCount%
	ObjZ%(I) = Support%(ObjX!(I), ObjY!(I), ERADIUS!)
NEXT I
IF EnemyCount% = 0 THEN OpenDoors

'Camera plane offset of each column's ray, from -PLANE! to +PLANE!,
'in 1/128
FOR X = 0 TO COLS - 1
	RayK%(X) = ((X + .5) * 2 / COLS - 1) * PLANE! * 128
	ColBest%(X) = -1
	LastSN%(X) = -1
	LastCeil%(X) = -1
	LastFlA%(X) = VIEWH
NEXT X
LightLv% = -1
RayEZ% = -1
CosA! = COS(PA!)
SinA! = SIN(PA!)

MiniPX% = -1
FOR I = 0 TO MAXENEMY
	MiniEnX%(I) = -1
NEXT I
HudKills% = -1
HudDeg% = -1
HudFps% = -1
HudWarn% = 1

DrawStaticScreen

'Mask IRQ1 so the BIOS leaves the scan codes to ReadKeys. From here on
'every way out, runtime errors included, goes through RestoreKeyboard.
OldPicMask% = INP(&H21)
ON ERROR GOTO Fatal
OUT &H21, OldPicMask% OR 2
ReadKeys
QuitRequested% = 0
FireQueued% = 0
JumpQueued% = 0
KeyHit% = 0

FrameDt! = .05
StatT! = TIMER

'--- Main loop -----------------------------------------------------------

DO
	UpdateTiming
	ReadKeys
	IF QuitRequested% THEN EXIT DO

	UpdatePlayer
	IF FireQueued% THEN
		FireWeapon
		FireQueued% = 0
	END IF
	UpdateEnemies
	IF FlashLeft! > 0 THEN FlashLeft! = FlashLeft! - FrameDt!
	IF Kills% = EnemyCount% AND Map%(INT(PX!), INT(PY!)) = CGOAL THEN Won% = 1

	UpdateLights
	RenderView
	UpdateMinimap
	DrawHud

	IF GameOver% THEN
		ShowMessage "GAME OVER", 12
		EXIT DO
	END IF
	IF Won% THEN
		ShowMessage "YOU WIN", 10
		EXIT DO
	END IF
LOOP

RestoreKeyboard
SCREEN 0
WIDTH 80
IF Won% THEN
	PRINT "You win!";
ELSEIF GameOver% THEN
	PRINT "Game over.";
END IF
PRINT " Monsters killed:"; Kills%; "/"; EnemyCount%
END

Fatal:
RestoreKeyboard
SCREEN 0
WIDTH 80
PRINT "3DFPS: runtime error"; ERR
END

'Map legend: # wall, D exit door (in a wall),
'. floor, G floor in front of the exit door, P player start, E monster.
'Each line is one row (Y), characters are columns (X). The outer ring
'is always made solid by LoadMap.
DATA "########################"
DATA "#.........####.........#"
DATA "#.P.......####......E..#"
DATA "#......................#"
DATA "#......................#"
DATA "#.........####.........#"
DATA "#.........####.........#"
DATA "#.........####..E......#"
DATA "####..########.........#"
DATA "####..########.........#"
DATA "####..########.........#"
DATA "####..#############..###"
DATA "#.........#########..###"
DATA "#.........###..........#"
DATA "#.........###.......E..#"
DATA "#...E.....###..........#"
DATA "#...#..................#"
DATA "#......................#"
DATA "#.........###..E...#...#"
DATA "#.........###..........#"
DATA "#......E..###..#......GD"
DATA "#.........###..........#"
DATA "#.........###..........#"
DATA "########################"

'Floor heights in 1/8 cell (0-9), one digit per cell; ignored for walls.
'4 is the normal floor, 0 the sunken room, 8 the balcony, 7 crates.
DATA "000000000000000000000000"
DATA "044444444400004444888880"
DATA "044444444400004567888880"
DATA "044444444444444567888880"
DATA "044444444444444444888880"
DATA "044444444400004444444440"
DATA "044444444400004444444440"
DATA "044444444400004444444440"
DATA "000033000000004444444440"
DATA "000022000000004444444440"
DATA "000011000000004444444440"
DATA "000000000000000000044000"
DATA "000000000000000000044000"
DATA "000000000000044444444440"
DATA "000000033000044444444440"
DATA "000000000000044477444440"
DATA "000000000012344474444440"
DATA "000000000012344444444440"
DATA "000000000000044444404440"
DATA "000000000000044444444440"
DATA "000000000000044044444440"
DATA "000000000000044444444440"
DATA "000000000000044444444440"
DATA "000000000000000000000000"

'Texture colours: character, VGA colour number, red, green, blue (0-63).
'Colour -1 is see-through. Monsters, wall textures and the gun use them.
DATA 23
DATA ".", -1, 0, 0, 0
DATA "k", 66, 6, 16, 8
DATA "g", 67, 14, 34, 12
DATA "G", 68, 24, 50, 18
DATA "L", 69, 40, 60, 30
DATA "W", 70, 62, 62, 60
DATA "R", 71, 63, 6, 4
DATA "Y", 72, 62, 52, 16
DATA "M", 73, 34, 8, 12
DATA "F", 74, 20, 20, 24
DATA "B", 75, 34, 19, 8
DATA "b", 76, 18, 9, 3
DATA "e", 77, 6, 34, 10
DATA "E", 78, 18, 58, 22
DATA "H", 79, 50, 63, 46
DATA "K", 0, 0, 0, 0
DATA "P", 65, 63, 36, 40
DATA "n", 93, 5, 5, 7
DATA "o", 94, 13, 13, 16
DATA "s", 95, 22, 22, 26
DATA "t", 96, 38, 38, 43
DATA "m", 90, 20, 20, 22
DATA "c", 92, 10, 44, 54

'Monster textures, TEXH rows of TEXW characters each.
'Texture 0: monster, walking frame 1
DATA "..Y......Y.."
DATA "...k....k..."
DATA "..kkGGGGkk.."
DATA ".kGGLLLLGGk."
DATA "kGWWWGGWWWGk"
DATA "kGWKWGGWKWGk"
DATA "kGWWWGGWWWGk"
DATA "kPGGGGGGGGPk"
DATA "kGGMGGGGMGGk"
DATA "kGGGMMMMGGGk"
DATA "kGGGGGGGGGGk"
DATA ".kGGLLLLGGk."
DATA "..kGGGGGGk.."
DATA "...kkkkkk..."
DATA "...kYk.kYk.."
DATA "..kYYk.kYYk."
'Texture 1: monster, walking frame 2 (looks aside, other step)
DATA ".Y........Y."
DATA "..k......k.."
DATA "..kkGGGGkk.."
DATA ".kGGLLLLGGk."
DATA "kGWWWGGWWWGk"
DATA "kGWWKGGWWKGk"
DATA "kGWWWGGWWWGk"
DATA "kPGGGGGGGGPk"
DATA "kGGMGGGGMGGk"
DATA "kGGGMMMMGGGk"
DATA "kGGGGGGGGGGk"
DATA ".kGGLLLLGGk."
DATA "..kGGGGGGk.."
DATA "...kkkkkk..."
DATA "..kYk...kYk."
DATA ".kYYk...kYYk"

'Wall textures, WTH rows of WTW characters each, stretched over the
'whole wall height. Digits are brightness steps (6 = the distance shade
'itself, 0 = 6 steps darker, 9 = 3 steps brighter); other characters
'are fixed colours from the table above.
'Wall texture 0 (#): metal panels with rivets
DATA "4888888888888884"
DATA "4666666446666664"
DATA "4696666446666964"
DATA "4666666446666664"
DATA "4666666446666664"
DATA "4666666446666664"
DATA "4666666446666664"
DATA "4666666446666664"
DATA "3333333333333333"
DATA "4555555445555554"
DATA "4555555445555554"
DATA "4595555445555954"
DATA "4555555445555554"
DATA "4555555445555554"
DATA "3333333333333333"
DATA "3333333333333333"
'Wall texture 1 (D): exit door, locked (red lamp)
DATA "4888888888888884"
DATA "4666666666666664"
DATA "4666666666666664"
DATA "4666666666666664"
DATA "4666666666666664"
DATA "466FFFFFFFFFF664"
DATA "466FBBBBBBBBF664"
DATA "466FBbbBBbbBF664"
DATA "466FBbbBBbbBF664"
DATA "466FBBBBBRYBF664"
DATA "466FBbbBBbbBF664"
DATA "466FBbbBBbbBF664"
DATA "466FBBBBBBBBF664"
DATA "466FBbbBBbbBF664"
DATA "466FBbbBBbbBF664"
DATA "333FBBBBBBBBF333"
'Wall texture 2 (D after the last kill): exit door, open
DATA "4888888888888884"
DATA "4666666666666664"
DATA "4666666666666664"
DATA "4666666666666664"
DATA "4666666666666664"
DATA "466FFFFFFFFFF664"
DATA "466FBeeeeeeeF664"
DATA "466FBeEEEEEeF664"
DATA "466FBeEHHHEeF664"
DATA "466FBeEHHHEeF664"
DATA "466FBeEHHHEeF664"
DATA "466FBeEHHHEeF664"
DATA "466FBeEHHHEeF664"
DATA "466FBeEHHHEeF664"
DATA "466FBeEEEEEeF664"
DATA "333FBeeeeeeeF333"

'Gun, held on the right: barrel with energy vents, receiver with an
'ejection port and two energy cells, body. GUNH rows of GUNW characters,
'"." = see-through.
DATA "........nmmmmmmn........"
DATA "........nmmmmmmn........"
DATA "........nosttson........"
DATA "........nosttson........"
DATA "........nosccson........"
DATA "........nosttson........"
DATA "........nosccson........"
DATA "........nosttson........"
DATA "........nosccson........"
DATA "........nosttson........"
DATA ".....nttttttttttttn....."
DATA ".....nosssoooossson....."
DATA ".....nosssnnnnssson....."
DATA ".....nosssnnnnssson....."
DATA ".....nosccssssccson....."
DATA ".....nosccsttsccson....."
DATA ".....nosccsttsccson....."
DATA ".....nosssssssssson....."
DATA "...nttttttttttttttttn..."
DATA "...nssssssssssssssssn..."
DATA "...nooooossssssooooon..."
DATA "...nooooosnnnnsooooon..."
DATA "...nooooossssssooooon..."
DATA "...nooooosnnnnsooooon..."
DATA "...nooooossssssooooon..."
DATA "...nnnnnnnnnnnnnnnnnn..."

FUNCTION Blocked% (X!, Y!, R!, Z!)
'True if a square body with half-size R! centred on X!,Y! whose feet are
'at height Z! touches a wall or a floor more than STEPUP above its feet.
'The map has a solid outer ring, so a body can never reach its edge.
L = Z! + STEPUP
X1 = INT(X! - R!)
X2 = INT(X! + R!)
Y1 = INT(Y! - R!) * MAPSIZE
Y2 = INT(Y! + R!) * MAPSIZE
Blocked% = (MapH%(Y1 + X1) > L) OR (MapH%(Y1 + X2) > L) OR (MapH%(Y2 + X1) > L) OR (MapH%(Y2 + X2) > L)
END FUNCTION

SUB CastColumn (X%, RX%, RY%) STATIC
'Builds the spans of view column X% for a ray along RX%,RY% (in 1/128)
'from the point set by RayOrigin, at eye height CurEZ%.
'The ray steps through the map grid (DDA) in integers. Wherever the
'floor height changes it adds, from the bottom of the view up, the
'floor so far and the face of a step up; a step down needs no face, the
'lower floor is simply hidden behind the edge. At the first wall it
'adds the floor, the textured wall and the ceiling above it.
'Distances are counted along the view direction, so walls do not bend.
'Every column gets its own ray, so nothing between two rays can be
'missed (working columns out from their neighbours was tried: it was
'no faster, and could miss a small thing between the rays).
'The spans cover the whole column; rows below GunLim% are painted only
'in the gaps beside the gun.
'Spans are made bottom-up (GOSUB PushSpan: rows RowA..Clip in colour RowC),
'so whatever is nearer covers what is behind. A column no sprite covers
'is painted right away, span by span, which saves a second pass (the
'ceiling at the top and the floor at the bottom only where they were
'not on the screen already, as in DrawColumn). STATIC saves QBasic from
'clearing the many local variables on every call; all are set before
'use. No sum gets past 32767: DDX and DDY are at most 16000, a ray at
'most about 33 cells (8400) long.
XB = X% * SPW
X0 = XOFF + X% * COLW
DoPaint = (Cover%(X%) = 0)
PL = GunLim%(X%)
Clip = VIEWH - 1
J = XB + MAXSP
NC = 0
EZ = CurEZ%
HC = MapH%(RayM0%)

M = RayM0%
IF ABS(RX%) < 3 THEN DDX = 16000 ELSE DDX = 32768& \ ABS(RX%)
IF ABS(RY%) < 3 THEN DDY = 16000 ELSE DDY = 32768& \ ABS(RY%)
IF RX% < 0 THEN
	SX = -1
	SDX = RayFX& * DDX \ 256
ELSE
	SX = 1
	SDX = (256 - RayFX&) * DDX \ 256
END IF
IF RY% < 0 THEN
	SY = -MAPSIZE
	SDY = RayFY& * DDY \ 256
ELSE
	SY = MAPSIZE
	SDY = (256 - RayFY&) * DDY \ 256
END IF

DO
	IF SDX < SDY THEN
		M = M + SX
		IF MapH%(M) <> HC THEN
			SD = SDX
			Side = 0
			IF MapH%(M) = WALLH THEN EXIT DO
			GOSUB Ledge
		END IF
		SDX = SDX + DDX
	ELSE
		M = M + SY
		IF MapH%(M) <> HC THEN
			SD = SDY
			Side = 1
			IF MapH%(M) = WALLH THEN EXIT DO
			GOSUB Ledge
		END IF
		SDY = SDY + DDY
	END IF
LOOP
IF Side = 0 THEN
	W& = RY%
	U = (RayPY256& + SD * W& \ 128) AND 255
ELSE
	W& = RX%
	U = (RayPX256& + SD * W& \ 128) AND 255
END IF
IF SD < 13 THEN SD = 13
ColSD%(X%) = SD
ClN%(X%) = NC

'The wall: floor up to its foot, the texture runs from TEXBASE to
'CEILH (bottom run first; the bottom run goes on down to the floor of
'lower rooms), then one ceiling span above it.
IF SD < 13 THEN SD = 13
Q& = 81920 \ SD
Sh = SHADETOP - SD \ 213 - 2 * Side
IF Sh < 0 THEN Sh = 0
RowA = HALFH + (EZ - HC) * Q& \ 256
GOSUB FloorSpan
YT = HALFH + (EZ - CEILH) * Q& \ 256
WH& = HALFH + (EZ - TEXBASE) * Q& \ 256 - YT
TC = (MapL%(M) \ 2) * WTW + U \ 16
IF J - XB > WTH THEN
	'Room for every run: the fast way, without GOSUB
	FOR K = WRunN%(TC) - 1 TO 0 STEP -1
		RowA = YT + WH& * WRunS%(TC, K) \ WTH
		IF RowA <= Clip THEN
			IF RowA < 0 THEN RowA = 0
			J = J - 1
			RowC = ShadeTab%(WRunV%(TC, K), Sh)
			SpCo%(J) = RowC
			SpA%(J) = RowA
			IF DoPaint THEN
				IF Clip <= PL THEN
					LINE (X0, YOFF + RowA)-(X0 + COLW - 1, YOFF + Clip), RowC, BF
				ELSEIF RowA <= PL THEN
					LINE (X0, YOFF + RowA)-(X0 + COLW - 1, YOFF + PL), RowC, BF
				END IF
			END IF
			Clip = RowA - 1
			IF Clip < 0 THEN EXIT FOR
		END IF
	NEXT K
ELSE
	FOR K = WRunN%(TC) - 1 TO 0 STEP -1
		IF Clip < 0 THEN EXIT FOR
		RowA = YT + WH& * WRunS%(TC, K) \ WTH
		IF RowA <= Clip THEN
			RowC = ShadeTab%(WRunV%(TC, K), Sh)
			GOSUB PushSpan
		END IF
	NEXT K
END IF
IF Clip >= 0 THEN
	RowA = 0
	RowC = GCEIL
	GOSUB PushSpan
END IF
SpF%(X%) = J - XB
IF DoPaint THEN
	'Remember the gradients now on the screen.
	IF SpCo%(J) = GCEIL THEN LastCeil%(X%) = SpA%(J + 1) - 1 ELSE LastCeil%(X%) = -1
	RowC = SpCo%(XB + MAXSP - 1)
	IF RowC < 0 AND RowC <> GCEIL THEN
		LastFlA%(X%) = SpA%(XB + MAXSP - 1)
		LastFlG%(X%) = RowC
	ELSE
		LastFlA%(X%) = VIEWH
	END IF
	IF GapN%(X%) THEN PaintGaps X%
END IF
EXIT SUB

Ledge:
'The floor height changes at distance SD, into cell M through face Side.
'Standing right on a cell edge gives SD = 0; as for walls, nothing is
'nearer than 13 (0.05 cell), which also keeps 81920 \ SD finite.
IF SD < 13 THEN SD = 13
Q& = 81920 \ SD
RowA = HALFH + (EZ - HC) * Q& \ 256
GOSUB FloorSpan
H = MapH%(M)
IF H > HC THEN
	RowA = HALFH + (EZ - H) * Q& \ 256
	IF RowA <= Clip THEN
		Sh = SHADETOP - SD \ 213 - 2 * Side
		IF Sh < 0 THEN Sh = 0
		RowC = ShadeTab%(5, Sh)
		IF Clip - RowA >= 3 THEN
			'Step face with a bright front edge
			Top = RowA
			RowA = RowA + 1
			GOSUB PushSpan
			RowA = Top
			RowC = ShadeTab%(9, Sh)
		END IF
		GOSUB PushSpan
	END IF
END IF
IF NC < MAXCL THEN
	ClSD%(X%, NC) = SD
	ClY%(X%, NC) = Clip
	NC = NC + 1
END IF
HC = H
RETURN

FloorSpan:
'Floor of height HC from row RowA down to Clip, as one gradient span.
'Floors never reach above the horizon.
IF RowA < HALFH THEN RowA = HALFH
IF RowA <= Clip THEN
	IF HC < 24 THEN
		RowC = GFLOOR
	ELSEIF HC < 48 THEN
		RowC = GFLOOR - 1
	ELSE
		RowC = GFLOOR - 2
	END IF
	GOSUB PushSpan
END IF
RETURN

PushSpan:
'Rows RowA..Clip get colour RowC. When the list is full, the top span grows.
IF RowA < 0 THEN RowA = 0
IF J > XB THEN
	J = J - 1
	SpCo%(J) = RowC
END IF
SpA%(J) = RowA
IF DoPaint THEN
	IF RowC >= 0 THEN
		IF Clip <= PL THEN
			LINE (X0, YOFF + RowA)-(X0 + COLW - 1, YOFF + Clip), RowC, BF
		ELSEIF RowA <= PL THEN
			LINE (X0, YOFF + RowA)-(X0 + COLW - 1, YOFF + PL), RowC, BF
		END IF
	ELSE
		RowB = Clip
		IF RowB > PL THEN RowB = PL
		IF RowC = GCEIL THEN
			IF RowA <= LastCeil%(X%) THEN RowA = LastCeil%(X%) + 1
		ELSEIF J = XB + MAXSP - 1 AND RowC = LastFlG%(X%) THEN
			IF RowB >= LastFlA%(X%) THEN RowB = LastFlA%(X%) - 1
		END IF
		GB = (-1 - RowC) * VIEWH
		DO WHILE RowA <= RowB
			E = BandStart%(RowA) + 9
			IF E > RowB THEN E = RowB
			LINE (X0, YOFF + RowA)-(X0 + COLW - 1, YOFF + E), GradCol%(GB + RowA), BF
			RowA = E + 1
		LOOP
	END IF
END IF
Clip = SpA%(J) - 1
RETURN
END SUB

SUB CastRay (RX%, RY%)
'Steps through the map grid (DDA) from the point set by RayOrigin along
'the direction RX%,RY% (in 1/128) to the first wall, ignoring floor
'heights. Leaves in HitSD% the ray length in 1/256 units of the
'direction vector (for a unit vector: the distance), in HitSide% the
'kind of face (0 = X side, 1 = Y side) and in HitM% the wall cell.
M = RayM0%
IF ABS(RX%) < 3 THEN DDX = 16000 ELSE DDX = 32768& \ ABS(RX%)
IF ABS(RY%) < 3 THEN DDY = 16000 ELSE DDY = 32768& \ ABS(RY%)

IF RX% < 0 THEN
	SX = -1
	SDX = RayFX& * DDX \ 256
ELSE
	SX = 1
	SDX = (256 - RayFX&) * DDX \ 256
END IF
IF RY% < 0 THEN
	SY = -MAPSIZE
	SDY = RayFY& * DDY \ 256
ELSE
	SY = MAPSIZE
	SDY = (256 - RayFY&) * DDY \ 256
END IF

DO
	IF SDX < SDY THEN
		M = M + SX
		IF MapL%(M) AND 1 THEN
			HitSD% = SDX
			HitSide% = 0
			HitM% = M
			EXIT SUB
		END IF
		SDX = SDX + DDX
	ELSE
		M = M + SY
		IF MapL%(M) AND 1 THEN
			HitSD% = SDY
			HitSide% = 1
			HitM% = M
			EXIT SUB
		END IF
		SDY = SDY + DDY
	END IF
LOOP
END SUB

SUB DrawColumn (X%, Best%, E1%, E2%) STATIC
'Paints the spans of view column X%, leaving out the rows E1%..E2% of
'sprite Best% (-1 = none), then the sprite over them.
'Without a sprite, the ceiling at the top and the floor at the bottom
'are painted only where they were not already on the screen last frame.
XB = X% * SPW
X0 = XOFF + X% * COLW
F = SpF%(X%)
PL = GunLim%(X%)
IF Best% < 0 THEN
	FOR K = F TO MAXSP - 1
		C = SpCo%(XB + K)
		A = SpA%(XB + K)
		B = SpA%(XB + K + 1) - 1
		IF B > PL THEN B = PL
		IF C >= 0 THEN
			IF A <= B THEN LINE (X0, YOFF + A)-(X0 + COLW - 1, YOFF + B), C, BF
		ELSE
			IF K = F AND C = GCEIL THEN
				IF A <= LastCeil%(X%) THEN A = LastCeil%(X%) + 1
			ELSEIF K = MAXSP - 1 AND C = LastFlG%(X%) THEN
				IF B >= LastFlA%(X%) THEN B = LastFlA%(X%) - 1
			END IF
			IF A <= B THEN PaintGrad X0, A, B, C, VIEWH, VIEWH
		END IF
	NEXT K
	'Remember the gradients now on the screen.
	IF SpCo%(XB + F) = GCEIL THEN LastCeil%(X%) = SpA%(XB + F + 1) - 1 ELSE LastCeil%(X%) = -1
	C = SpCo%(XB + MAXSP - 1)
	IF C < 0 AND C <> GCEIL THEN
		LastFlA%(X%) = SpA%(XB + MAXSP - 1)
		LastFlG%(X%) = C
	ELSE
		LastFlA%(X%) = VIEWH
	END IF
ELSE
	FOR K = F TO MAXSP - 1
		C = SpCo%(XB + K)
		A = SpA%(XB + K)
		B = SpA%(XB + K + 1) - 1
		IF B > PL THEN B = PL
		IF C >= 0 THEN
			DrawSpan X0, A, B, C, E1%, E2%
		ELSE
			PaintGrad X0, A, B, C, E1%, E2%
		END IF
	NEXT K
	DrawSpriteCol X0, X% * COLW, Best%, E1%, E2%, X%
	'The sprite covers gradient rows: nothing is known any more.
	LastCeil%(X%) = -1
	LastFlA%(X%) = VIEWH
END IF
IF GapN%(X%) THEN PaintGaps X%
END SUB

SUB DrawHud
'The lines are rebuilt and printed only when a number on them changes,
'because string work is slow in QBasic.
TX = INT(PX!)
TY = INT(PY!)
Deg = INT(PA! * RAD2DEG!) MOD 360
Warn = (Kills% < EnemyCount% AND Map%(TX, TY) = CGOAL)

COLOR 15
IF Kills% <> HudKills% OR TX <> HudTX% OR TY <> HudTY% THEN
	L$ = "KILLS:" + Num$(Kills%, 2) + "  LEFT:" + Num$(EnemyCount% - Kills%, 2)
	L$ = L$ + "  TILE:" + Num$(TX, 2) + "," + Num$(TY, 2)
	LOCATE 21, 2: PRINT L$;
	IF Kills% <> HudKills% THEN
		IF EnemyCount% > 0 THEN Bar = Kills% * 30 \ EnemyCount% ELSE Bar = 30
		LOCATE 23, 2: PRINT "PROG:[" + STRING$(Bar, "#") + STRING$(30 - Bar, "-") + "]";
	END IF
	HudKills% = Kills%
	HudTX% = TX
	HudTY% = TY
END IF
IF Deg <> HudDeg% OR Fps% <> HudFps% THEN
	LOCATE 22, 2: PRINT "FACE:" + Num$(Deg, 3) + " DEG   FPS:" + Num$(Fps%, 3);
	HudDeg% = Deg
	HudFps% = Fps%
END IF
IF Warn <> HudWarn% THEN
	COLOR 14
	LOCATE 24, 2
	IF Warn THEN PRINT "KILL ALL MONSTERS FIRST!"; ELSE PRINT SPACE$(24);
	HudWarn% = Warn
END IF
END SUB

SUB DrawSpan (X0%, A%, B%, C%, E1%, E2%) STATIC
'Fills rows A%..B% of one view column with colour C%, leaving out rows
'E1%..E2% where a sprite goes. No pixel is painted twice in a frame, so
'the view does not flicker.
IF A% > B% THEN EXIT SUB
IF E1% > B% OR E2% < A% THEN
	LINE (X0%, YOFF + A%)-(X0% + COLW - 1, YOFF + B%), C%, BF
ELSE
	IF A% < E1% THEN LINE (X0%, YOFF + A%)-(X0% + COLW - 1, YOFF + E1% - 1), C%, BF
	IF B% > E2% THEN LINE (X0%, YOFF + E2% + 1)-(X0% + COLW - 1, YOFF + B%), C%, BF
END IF
END SUB

SUB DrawSpriteCol (X0%, SX0%, I%, E1%, E2%, X%) STATIC
'Draws rows E1%..E2% of view column X% (view pixel SX0%, screen X0%)
'with the texture of sprite I% scaled over it. See-through texels and
'the pixels beside the sprite get the colour of the column's span at
'that row, so, as in DrawSpan, no pixel is painted twice.
'Neighbouring pixels of the same colour are drawn as one box, so the
'work grows with the texture size, not with the size on the screen.
SL = SprX1%(I%)
SR = SprX2%(I%)
W = SR - SL + 1
ST = SprY1%(I%)
H = SprY2%(I%) - ST + 1
TB = SprTex%(I%) * TEXW * TEXH

'Split the 8 pixels of the column into pieces that share one texel
'column. Piece K starts at pixel SegA%(K); its texels start at
'TexL%(SegT%(K)), the see-through column outside the sprite.
N = 0
LastTx = -2
FOR P = 0 TO COLW - 1
	SX = SX0% + P
	IF SX < SL OR SX > SR THEN Tx = -1 ELSE Tx = (SX - SL) * TEXW \ W
	IF Tx <> LastTx THEN
		N = N + 1
		SegA%(N) = P
		IF Tx < 0 THEN SegT%(N) = TEXOUT ELSE SegT%(N) = TB + Tx * TEXH
		LastTx = Tx
	END IF
NEXT P

'Walk down the rows in bands that share one texel row and one span
'colour (a gradient span changes colour every 10 rows).
K = X% * SPW + SpF%(X%)
R = E1%
DO WHILE R <= E2%
	Ty = (R - ST) * TEXH \ H
	REnd = ST + ((Ty + 1) * H + TEXH - 1) \ TEXH - 1
	DO WHILE SpA%(K + 1) <= R
		K = K + 1
	LOOP
	Bg = SpCo%(K)
	IF SpA%(K + 1) <= REnd THEN REnd = SpA%(K + 1) - 1
	IF Bg < 0 THEN
		Bg = GradCol%((-1 - Bg) * VIEWH + R)
		IF BandStart%(R) + 9 < REnd THEN REnd = BandStart%(R) + 9
	END IF
	IF REnd > E2% THEN REnd = E2%

	RunA = 0
	RunC = TexL%(SegT%(1) + Ty)
	IF RunC < 0 THEN RunC = Bg
	FOR P = 2 TO N
		C = TexL%(SegT%(P) + Ty)
		IF C < 0 THEN C = Bg
		IF C <> RunC THEN
			LINE (X0% + RunA, YOFF + R)-(X0% + SegA%(P) - 1, YOFF + REnd), RunC, BF
			RunA = SegA%(P)
			RunC = C
		END IF
	NEXT P
	LINE (X0% + RunA, YOFF + R)-(X0% + COLW - 1, YOFF + REnd), RunC, BF
	R = REnd + 1
LOOP
END SUB

SUB DrawStaticScreen
'The parts of the screen that never change: minimap tiles, help text.
W = MAPSIZE * MTILE
LINE (MINIX - 2, MINIY - 2)-(MINIX + W + 1, MINIY + W + 1), 8, B
FOR MY% = 0 TO MAPSIZE - 1
	FOR MX% = 0 TO MAPSIZE - 1
		MiniTile MX%, MY%
	NEXT MX%
NEXT MY%

COLOR 7
LOCATE 1, 2: PRINT "WASD/ARROWS MOVE  Q/E STRAFE";
LOCATE 2, 2: PRINT "J JUMP  SPACE FIRE  ESC QUIT";
LOCATE 3, 2: PRINT "KILL ALL, THEN REACH THE EXIT DOOR";
END SUB

SUB FireWeapon
'Hits the nearest living monster under the crosshair that no wall hides.
'The aiming cone is at least as wide as the monster looks on screen.
'After the last kill the exit doors open.
FlashLeft! = FLASHTIME!
Best = 0
BestD! = 1E+30

FOR I = 1 TO EnemyCount%
	IF ObjOn%(I) THEN
		DX! = ObjX!(I) - PX!
		DY! = ObjY!(I) - PY!
		F! = DX! * CosA! + DY! * SinA!
		IF F! > .01 THEN
			L! = DY! * CosA! - DX! * SinA!
			D! = SQR(DX! * DX! + DY! * DY!)
			Cone! = ATN(HITRADIUS! / D!)
			IF Cone! < FIRECONE! THEN Cone! = FIRECONE!
			IF ABS(ATN(L! / F!)) < Cone! AND D! < BestD! THEN
				RayOrigin
				CastRay CINT(DX! / D! * 128), CINT(DY! / D! * 128)
				IF HitSD% > D! * 256 THEN
					Best = I
					BestD! = D!
				END IF
			END IF
		END IF
	END IF
NEXT I

IF Best > 0 THEN
	ObjOn%(Best) = 0
	Kills% = Kills% + 1
	IF Kills% = EnemyCount% THEN OpenDoors
END IF
END SUB

SUB LoadMap
'Reads the level and its floor heights from the DATA lines of the main
'module.
EnemyCount% = 0
FOR Y = 0 TO MAPSIZE - 1
	READ Row$
	FOR X = 0 TO MAPSIZE - 1
		Map%(X, Y) = CEMPTY
		SELECT CASE MID$(Row$, X + 1, 1)
			CASE "#"
				Map%(X, Y) = CWALL
			CASE "D"
				Map%(X, Y) = CDOOR
			CASE "G"
				Map%(X, Y) = CGOAL
			CASE "P"
				PX! = X + .5
				PY! = Y + .5
			CASE "E"
				IF EnemyCount% < MAXENEMY THEN
					EnemyCount% = EnemyCount% + 1
					ObjX!(EnemyCount%) = X + .5
					ObjY!(EnemyCount%) = Y + .5
					ObjOn%(EnemyCount%) = 1
				END IF
		END SELECT
	NEXT X
NEXT Y

'CastColumn, CastRay and Blocked% rely on a solid outer ring.
FOR I = 0 TO MAPSIZE - 1
	IF (Map%(I, 0) AND 1) = 0 THEN Map%(I, 0) = CWALL
	IF (Map%(I, MAPSIZE - 1) AND 1) = 0 THEN Map%(I, MAPSIZE - 1) = CWALL
	IF (Map%(0, I) AND 1) = 0 THEN Map%(0, I) = CWALL
	IF (Map%(MAPSIZE - 1, I) AND 1) = 0 THEN Map%(MAPSIZE - 1, I) = CWALL
NEXT I

FOR Y = 0 TO MAPSIZE - 1
	READ Row$
	FOR X = 0 TO MAPSIZE - 1
		M = Y * MAPSIZE + X
		MapL%(M) = Map%(X, Y)
		IF Map%(X, Y) AND 1 THEN
			MapH%(M) = WALLH
		ELSE
			MapH%(M) = VAL(MID$(Row$, X + 1, 1)) * 8
		END IF
	NEXT X
NEXT Y
END SUB

SUB LoadTextures
'Reads the colour table, the monster and wall textures and the gun from
'the DATA lines that follow the map, and draws the gun. Every monster
'character becomes a colour number, -1 = see-through.
DIM ColOf%(127)
READ N
FOR I = 1 TO N
	READ Ch$, C, R, G, B
	ColOf%(ASC(Ch$)) = C
	IF C >= 0 THEN PALETTE C, R + 256& * G + 65536 * B
NEXT I
FOR T = 0 TO NTEX - 1
	FOR Y = 0 TO TEXH - 1
		READ Row$
		FOR X = 0 TO TEXW - 1
			TexL%((T * TEXW + X) * TEXH + Y) = ColOf%(ASC(MID$(Row$, X + 1, 1)))
		NEXT X
	NEXT Y
NEXT T
FOR Y = 0 TO TEXH - 1
	TexL%(TEXOUT + Y) = -1
NEXT Y

'Wall materials 0-9: brightness steps 6 below to 3 above the shade.
FOR V = 0 TO 9
	FOR S = 0 TO 15
		C = S + V - 6
		IF C < 0 THEN C = 0
		IF C > 15 THEN C = 15
		ShadeTab%(V, S) = WALLBASE + C
	NEXT S
NEXT V

'Wall textures: a digit is a brightness step material, any other
'character a fixed colour, which gets the next free material.
NMat = 10
FOR T = 0 TO NWTEX - 1
	FOR Y = 0 TO WTH - 1
		READ Row$
		FOR X = 0 TO WTW - 1
			Ch = ASC(MID$(Row$, X + 1, 1))
			IF Ch >= 48 AND Ch <= 57 THEN
				V = Ch - 48
			ELSE
				C = ColOf%(Ch)
				V = 10
				DO WHILE V < NMat
					IF ShadeTab%(V, 0) = C THEN EXIT DO
					V = V + 1
				LOOP
				IF V = NMat THEN
					NMat = NMat + 1
					FOR S = 0 TO 15
						ShadeTab%(V, S) = C
					NEXT S
				END IF
			END IF
			WTex%(T * WTW + X, Y) = V
		NEXT X
	NEXT Y
NEXT T

'Cut every wall texture column into runs of equal texels, so that
'CastColumn needs one span per run instead of one per texel.
FOR TC = 0 TO NWTEX * WTW - 1
	N = -1
	FOR Y = 0 TO WTH - 1
		IF Y = 0 THEN
			NewRun = 1
		ELSE
			NewRun = (WTex%(TC, Y) <> WTex%(TC, Y - 1))
		END IF
		IF NewRun THEN
			N = N + 1
			WRunS%(TC, N) = Y
			WRunV%(TC, N) = WTex%(TC, Y)
		END IF
		WRunE%(TC, N) = Y + 1
	NEXT Y
	WRunN%(TC) = N + 1
NEXT TC

'The gun is drawn once. Each view column it covers is painted by the
'spans only down to the row above the gun's top in that column.
DIM GunRow$(GUNH - 1), Clr%(COLW - 1)
FOR X = 0 TO COLS - 1
	GunLim%(X) = VIEWH - 1
	GapN%(X) = 0
NEXT X
FOR Y = 0 TO GUNH - 1
	READ GunRow$(Y)
	FOR X = 0 TO GUNW - 1
		C = ColOf%(ASC(MID$(GunRow$(Y), X + 1, 1)))
		IF C >= 0 THEN
			PSET (XOFF + GUNX + X, YOFF + GUNY + Y), C
			Col = (GUNX + X) \ COLW
			IF GunLim%(Col) > GUNY + Y - 1 THEN GunLim%(Col) = GUNY + Y - 1
		END IF
	NEXT X
NEXT Y

'Below that, the runs of see-through pixels of each row become gaps;
'a run with the same pixels as one in the row above makes that gap
'one row taller.
FOR Col = GUNX \ COLW TO (GUNX + GUNW - 1) \ COLW
	FOR VY = GunLim%(Col) + 1 TO VIEWH - 1
		Y = VY - GUNY
		FOR P = 0 TO COLW - 1
			GX = Col * COLW + P - GUNX
			IF GX < 0 OR GX >= GUNW OR Y < 0 OR Y >= GUNH THEN
				Clr%(P) = 1
			ELSE
				Clr%(P) = (MID$(GunRow$(Y), GX + 1, 1) = ".")
			END IF
		NEXT P
		P = 0
		DO WHILE P < COLW
			IF Clr%(P) THEN
				P1 = P
				DO WHILE P < COLW - 1
					IF Clr%(P + 1) = 0 THEN EXIT DO
					P = P + 1
				LOOP
				Found = 0
				FOR G = 0 TO GapN%(Col) - 1
					IF GapX1%(Col, G) = P1 AND GapX2%(Col, G) = P AND GapY2%(Col, G) = VY - 1 THEN
						GapY2%(Col, G) = VY
						Found = 1
					END IF
				NEXT G
				IF Found = 0 AND GapN%(Col) < MAXGAP THEN
					G = GapN%(Col)
					GapX1%(Col, G) = P1
					GapX2%(Col, G) = P
					GapY1%(Col, G) = VY
					GapY2%(Col, G) = VY
					GapN%(Col) = G + 1
				END IF
			END IF
			P = P + 1
		LOOP
	NEXT VY
NEXT Col

'The spans of every column cover all view rows.
FOR X = 0 TO COLS - 1
	SpA%(X * SPW + MAXSP) = VIEWH
NEXT X
END SUB

SUB MiniRestore (X1%, Y1%, X2%, Y2%)
'Repaints the minimap tiles under the pixel rectangle X1%,Y1%-X2%,Y2%.
TX1 = (X1% - MINIX) \ MTILE
TY1 = (Y1% - MINIY) \ MTILE
TX2 = (X2% - MINIX) \ MTILE
TY2 = (Y2% - MINIY) \ MTILE
IF TX1 < 0 THEN TX1 = 0
IF TY1 < 0 THEN TY1 = 0
IF TX2 > MAPSIZE - 1 THEN TX2 = MAPSIZE - 1
IF TY2 > MAPSIZE - 1 THEN TY2 = MAPSIZE - 1
FOR TY% = TY1 TO TY2
	FOR TX% = TX1 TO TX2
		MiniTile TX%, TY%
	NEXT TX%
NEXT TY%
END SUB

SUB MiniTile (MX%, MY%)
'Walls grey, exit door red (green when open); floors
'darker the lower they are.
SELECT CASE Map%(MX%, MY%)
	CASE CWALL
		C = 8
	CASE CDOOR
		C = 4
	CASE CDOOROPEN, CGOAL
		C = 10
	CASE ELSE
		H = MapH%(MY% * MAPSIZE + MX%)
		IF H < 24 THEN
			C = 1
		ELSEIF H < 48 THEN
			C = 9
		ELSE
			C = 3
		END IF
END SELECT
X = MINIX + MX% * MTILE
Y = MINIY + MY% * MTILE
LINE (X, Y)-(X + MTILE - 1, Y + MTILE - 1), C, BF
END SUB

SUB MoveBody (X!, Y!, NX!, NY!, R!, Z!)
'Moves a body with its feet at Z! to NX!,NY! one axis at a time, so
'that it slides along walls and high steps instead of sticking.
IF Blocked%(NX!, Y!, R!, Z!) = 0 THEN X! = NX!
IF Blocked%(X!, NY!, R!, Z!) = 0 THEN Y! = NY!
END SUB

FUNCTION Num$ (N%, W%)
'N% right-aligned in W% characters
Num$ = RIGHT$(SPACE$(W%) + LTRIM$(STR$(N%)), W%)
END FUNCTION

SUB OpenDoors
'Every exit door turns into an open one: new texture, new minimap tile,
'and the view is cast again.
FOR Y = 0 TO MAPSIZE - 1
	FOR X = 0 TO MAPSIZE - 1
		IF Map%(X, Y) = CDOOR THEN
			Map%(X, Y) = CDOOROPEN
			MapL%(Y * MAPSIZE + X) = CDOOROPEN
			MiniTile X, Y
		END IF
	NEXT X
NEXT Y
RayEZ% = -1
END SUB

SUB PaintGaps (X%) STATIC
'Paints the see-through boxes beside the gun in view column X% with the
'colours of the column's spans at those rows, so the background shows
'around the gun. The gun's own pixels never change and are not touched.
XB = X% * SPW
X0 = XOFF + X% * COLW
FOR G = 0 TO GapN%(X%) - 1
	R = GapY1%(X%, G)
	Y2 = GapY2%(X%, G)
	K = XB + SpF%(X%)
	DO WHILE R <= Y2
		DO WHILE SpA%(K + 1) <= R
			K = K + 1
		LOOP
		C = SpCo%(K)
		E = SpA%(K + 1) - 1
		IF C < 0 THEN
			IF BandStart%(R) + 9 < E THEN E = BandStart%(R) + 9
			C = GradCol%((-1 - C) * VIEWH + R)
		END IF
		IF E > Y2 THEN E = Y2
		LINE (X0 + GapX1%(X%, G), YOFF + R)-(X0 + GapX2%(X%, G), YOFF + E), C, BF
		R = E + 1
	LOOP
NEXT G
END SUB

SUB PaintGrad (X0%, A%, B%, G%, E1%, E2%) STATIC
'Paints rows A%..B% of one view column with gradient G% in its 10 row
'bands, leaving out the sprite rows E1%..E2%.
R = A%
GB = (-1 - G%) * VIEWH
DO WHILE R <= B%
	E = BandStart%(R) + 9
	IF E > B% THEN E = B%
	IF E1% >= VIEWH THEN
		LINE (X0%, YOFF + R)-(X0% + COLW - 1, YOFF + E), GradCol%(GB + R), BF
	ELSE
		DrawSpan X0%, R, E, GradCol%(GB + R), E1%, E2%
	END IF
	R = E + 1
LOOP
END SUB

SUB RayOrigin
'Sets the start of the rays to the player position.
MX = INT(PX!)
MY = INT(PY!)
RayM0% = MY * MAPSIZE + MX
RayFX& = INT((PX! - MX) * 256)
RayFY& = INT((PY! - MY) * 256)
RayPX256& = MX * 256& + RayFX&
RayPY256& = MY * 256& + RayFY&
END SUB

SUB ReadKeys
'Reads every waiting byte from the keyboard controller and keeps
'KeyDown%() up to date. Only the first make code of a key counts as a
'press, so the typematic repeats of a held key neither fire or jump
'again nor skip the end-of-game message.
DO
	Status = INP(&H64)
	IF (Status AND 1) = 0 THEN EXIT DO
	Code = INP(&H60)
	'Skip mouse bytes, E0/E1 prefixes and controller replies.
	IF (Status AND &H20) = 0 AND Code > 0 AND Code < &HE0 THEN
		IF Code >= &H80 THEN
			KeyDown%(Code - &H80) = 0
		ELSE
			IF KeyDown%(Code) = 0 THEN
				KeyHit% = 1
				IF Code = KESC THEN QuitRequested% = 1
				IF Code = KSPACE THEN FireQueued% = 1
				IF Code = KJ THEN JumpQueued% = 1
			END IF
			KeyDown%(Code) = 1
		END IF
	END IF
LOOP
END SUB

SUB RenderView STATIC
'The view is cast again only when the player moves, turns, changes
'height or a door opens; otherwise only columns with sprites change.
EZ = INT(PZ!) + EYEH
Recast = (PX! <> RayPX! OR PY! <> RayPY! OR PA! <> RayPA! OR EZ <> RayEZ%)

'Project the living monsters. F! is the distance along the view
'direction (as for the walls); they stand on their floor. The columns
'they may cover are marked for CastColumn.
FOR X = 0 TO COLS - 1
	Cover%(X) = 0
NEXT X
Frame = INT(AnimT! * ANIMRATE!)
FOR I = 1 TO EnemyCount%
	SprZ%(I) = 0
	IF ObjOn%(I) THEN
		DX! = ObjX!(I) - PX!
		DY! = ObjY!(I) - PY!
		F! = DX! * CosA! + DY! * SinA!
		IF F! > .15 THEN
			InvF! = 1 / F!
			Center! = VIEWW / 2 + (DY! * CosA! - DX! * SinA!) * PROJ! * InvF!
			HW! = MONHW! * InvF!
			SH! = MONSH! * InvF!
			IF SH! >= 2 AND HW! >= 1 AND Center! + HW! >= 1 AND Center! - HW! < VIEWW THEN
				Bot! = HALFH + (EZ - ObjZ%(I)) * (WALLSCALE! / 64) * InvF!
				SprX1%(I) = INT(Center! - HW!)
				SprX2%(I) = INT(Center! + HW!) - 1
				SprY1%(I) = INT(Bot! - SH!)
				SprY2%(I) = INT(Bot!) - 1
				SprZ%(I) = F! * 256
				SprTex%(I) = TXMONSTER + ((Frame + I) AND 1)
				IF SprX1%(I) < 0 THEN C1 = 0 ELSE C1 = SprX1%(I) \ COLW
				C2 = SprX2%(I) \ COLW
				IF C2 > COLS - 1 THEN C2 = COLS - 1
				FOR X = C1 TO C2
					Cover%(X) = 1
				NEXT X
			END IF
		END IF
	END IF
NEXT I
IF Recast THEN
	RayOrigin
	CurEZ% = EZ
	CA = CosA! * 128
	SA = SinA! * 128
	FOR X = 0 TO COLS - 1
		CastColumn X, CA - SA * RayK%(X) \ 128, SA + CA * RayK%(X) \ 128
	NEXT X
	RayPX! = PX!
	RayPY! = PY!
	RayPA! = PA!
	RayEZ% = EZ
END IF

'Offer each projected monster to the view columns it covers. It must
'be in front of the wall, and steps nearer than it hide its lower part.
'Each column keeps the nearest one.
FOR I = 1 TO EnemyCount%
	FZ = SprZ%(I)
	IF FZ > 0 THEN
		IF SprX1%(I) < 0 THEN C1 = 0 ELSE C1 = SprX1%(I) \ COLW
		C2 = SprX2%(I) \ COLW
		IF C2 > COLS - 1 THEN C2 = COLS - 1
		FOR X = C1 TO C2
			IF FZ < ColSD%(X) THEN
				L = GunLim%(X)
				FOR K = 0 TO ClN%(X) - 1
					IF ClSD%(X, K) >= FZ THEN EXIT FOR
					L = ClY%(X, K)
				NEXT K
				E1 = SprY1%(I)
				IF E1 < 0 THEN E1 = 0
				E2 = SprY2%(I)
				IF E2 > L THEN E2 = L
				IF E2 > GunLim%(X) THEN E2 = GunLim%(X)
				IF E1 <= E2 THEN
					B = ColBest%(X)
					IF B < 0 THEN
						B = I
					ELSEIF FZ < SprZ%(B) THEN
						B = I
					END IF
					IF B = I THEN
						ColBest%(X) = I
						ColE1%(X) = E1
						ColE2%(X) = E2
					END IF
				END IF
			END IF
		NEXT X
	END IF
NEXT I

FOR X = 0 TO COLS - 1
	'The sprite chosen for this column above; cleared for the next frame.
	Best = ColBest%(X)
	ColBest%(X) = -1
	IF Best >= 0 THEN
		SL = SprX1%(Best)
		SR = SprX2%(Best)
		ST = SprY1%(Best)
		SB = SprY2%(Best)
		SN = SprTex%(Best)
		E2 = ColE2%(X)
	ELSE
		SL = 0
		SR = 0
		ST = 0
		SB = 0
		SN = -1
		E2 = 0
	END IF

	'Without new rays, a column changes only if its sprite does. A cast
	'column no sprite may cover was painted by CastColumn.
	IF Recast THEN
		Redraw = Cover%(X)
	ELSEIF Best < 0 AND LastSN%(X) < 0 THEN
		Redraw = 0
	ELSEIF SN <> LastSN%(X) OR SL <> LastSL%(X) OR SR <> LastSR%(X) OR ST <> LastST%(X) OR SB <> LastSB%(X) OR E2 <> LastE2%(X) THEN
		Redraw = 1
	ELSE
		Redraw = 0
	END IF
	IF Recast OR Redraw THEN
		IF Redraw THEN DrawColumn X, Best, ColE1%(X), E2
		LastSN%(X) = SN
		LastSL%(X) = SL
		LastSR%(X) = SR
		LastST%(X) = ST
		LastSB%(X) = SB
		LastE2%(X) = E2
	END IF
NEXT X

'Crosshair, yellow for a moment after a shot
IF FlashLeft! > 0 THEN CC = 14 ELSE CC = 15
CX = XOFF + VIEWW \ 2
CY = YOFF + HALFH
LINE (CX - 4, CY)-(CX + 4, CY), CC
LINE (CX, CY - 4)-(CX, CY + 4), CC
END SUB

SUB RestoreKeyboard
'Gives the keyboard back to the BIOS. Shift/Ctrl/Alt released while
'IRQ1 was masked (like the Shift of Shift+F5) would otherwise stay
'"held" in the BIOS flags, and the last scan code read by the game can
'reach the BIOS key buffer once IRQ1 is unmasked.
OUT &H21, OldPicMask%
DEF SEG = &H40
POKE &H17, PEEK(&H17) AND &HF0
POKE &H18, 0
POKE &H96, PEEK(&H96) AND &HF0
DEF SEG
DO WHILE INKEY$ <> ""
LOOP
END SUB

FUNCTION SecondsSince! (T0!)
'TIMER goes back to 0 at midnight.
D! = TIMER - T0!
IF D! < 0 THEN D! = D! + 86400
SecondsSince! = D!
END FUNCTION

SUB SetupPalette
'Colours 32-47: wall shades from dark to bright, in a warm metal tone.
'PALETTE takes red + 256 * green + 65536 * blue, each 0-63.
FOR L = 0 TO 15
	V = 6 + L * 57 \ 15
	PALETTE WALLBASE + L, V + 256& * (V * 13 \ 16) + 65536 * (V * 11 \ 16)
NEXT L

'Ceiling and floors are 5 bands each, darker towards the horizon, which
'looks like light fading with distance. A band is 10 view rows. Low
'floors are greenish, middle ones brown, high ones blue-grey.
FOR K = 0 TO 4
	F = 5 - K
	PALETTE CEILBASE + K, 3 + 2 * F + 256& * (4 + 2 * F) + 65536 * (10 + 3 * F)
	F = K + 1
	PALETTE FLOORBASE + K, 3 + 2 * F + 256& * (6 + 3 * F) + 65536 * (4 + 2 * F)
	PALETTE FLOORBASE + 5 + K, 6 + 3 * F + 256& * (5 + 5 * F \ 2) + 65536 * (4 + 2 * F)
	PALETTE FLOORBASE + 10 + K, 5 + 2 * F + 256& * (6 + 5 * F \ 2) + 65536 * (9 + 3 * F)
NEXT K
FOR R = 0 TO VIEWH - 1
	BandStart%(R) = (R \ 10) * 10
	GradCol%(R) = FLOORBASE + (R - HALFH) \ 10
	GradCol%(VIEWH + R) = FLOORBASE + 5 + (R - HALFH) \ 10
	GradCol%(2 * VIEWH + R) = FLOORBASE + 10 + (R - HALFH) \ 10
	GradCol%(3 * VIEWH + R) = CEILBASE + R \ 10
NEXT R
END SUB

SUB ShowMessage (Msg$, C%)
'Shows a message over the view and waits for a new key press.
COLOR C%
LOCATE 12, (40 - LEN(Msg$)) \ 2 + 1
PRINT Msg$;
COLOR 15
LOCATE 14, 14
PRINT "PRESS ANY KEY";

'A short pause, so a key hit in the heat of the moment does not
'dismiss the message straight away.
T0! = TIMER
DO
	ReadKeys
LOOP UNTIL SecondsSince!(T0!) >= .75
KeyHit% = 0
DO
	ReadKeys
LOOP UNTIL KeyHit%
END SUB

FUNCTION Support% (X!, Y!, R!)
'Height of the highest floor under a square body with half-size R!
'centred on X!,Y!: what it stands on.
X1 = INT(X! - R!)
X2 = INT(X! + R!)
Y1 = INT(Y! - R!) * MAPSIZE
Y2 = INT(Y! + R!) * MAPSIZE
H = MapH%(Y1 + X1)
IF MapH%(Y1 + X2) > H THEN H = MapH%(Y1 + X2)
IF MapH%(Y2 + X1) > H THEN H = MapH%(Y2 + X1)
IF MapH%(Y2 + X2) > H THEN H = MapH%(Y2 + X2)
Support% = H
END FUNCTION

SUB UpdateEnemies
'Monsters walk straight at the player, slide along walls and high
'steps, climb low steps and drop down from ledges. They are slow, so
'each one moves only every third frame, by three times the frame time,
'which saves two thirds of the floating point work. Catching is checked
'every frame, on the squared distance, which needs no SQR.
StepNo% = StepNo% + 1
IF StepNo% = 3 THEN StepNo% = 0
FOR I = 1 TO EnemyCount%
	IF ObjOn%(I) THEN
		DX! = PX! - ObjX!(I)
		DY! = PY! - ObjY!(I)
		D2! = DX! * DX! + DY! * DY!
		IF D2! < CATCHDIST! * CATCHDIST! AND ABS(PZ! - ObjZ%(I)) < CATCHZ THEN GameOver% = 1
		IF I MOD 3 = StepNo% AND D2! > .0001 THEN
			S! = 3 * ENEMYSPEED! * FrameDt! / SQR(D2!)
			MoveBody ObjX!(I), ObjY!(I), ObjX!(I) + DX! * S!, ObjY!(I) + DY! * S!, ERADIUS!, CSNG(ObjZ%(I))
			ObjZ%(I) = Support%(ObjX!(I), ObjY!(I), ERADIUS!)
		END IF
	END IF
NEXT I
END SUB

SUB UpdateLights
'The gun's cells pulse and the muzzle flashes by changing palette
'colours only: no pixel has to be drawn again.
Lv = INT(AnimT! * 6) MOD 12
IF Lv > 6 THEN Lv = 12 - Lv
IF Lv <> LightLv% THEN
	LightLv% = Lv
	PALETTE GLOWCOL, 6 + Lv + 256& * (36 + Lv * 4) + 65536 * (44 + Lv * 3)
END IF
Flash = (FlashLeft! > 0)
IF Flash <> MuzzleOn% THEN
	MuzzleOn% = Flash
	IF Flash THEN
		PALETTE MUZZLECOL, 63 + 256& * 58 + 65536 * 20
	ELSE
		PALETTE MUZZLECOL, 20 + 256& * 20 + 65536 * 22
	END IF
END IF
END SUB

SUB UpdateMinimap
'The tiles were drawn once by DrawStaticScreen. Markers that moved are
'erased by repainting the tiles under them, then all are drawn again.
MaxX = MINIX + MAPSIZE * MTILE - 1
MaxY = MINIY + MAPSIZE * MTILE - 1
PXX = MINIX + INT(PX! * MTILE)
PYY = MINIY + INT(PY! * MTILE)
EndX = PXX + CINT(5 * CosA!)
EndY = PYY + CINT(5 * SinA!)
IF EndX < MINIX THEN EndX = MINIX
IF EndX > MaxX THEN EndX = MaxX
IF EndY < MINIY THEN EndY = MINIY
IF EndY > MaxY THEN EndY = MaxY

Changed = 0
IF PXX <> MiniPX% OR PYY <> MiniPY% OR EndX <> MiniDX% OR EndY <> MiniDY% THEN
	IF MiniPX% >= 0 THEN
		X1 = MiniPX%
		Y1 = MiniPY%
		X2 = MiniPX% + 1
		Y2 = MiniPY% + 1
		IF MiniDX% < X1 THEN X1 = MiniDX%
		IF MiniDX% > X2 THEN X2 = MiniDX%
		IF MiniDY% < Y1 THEN Y1 = MiniDY%
		IF MiniDY% > Y2 THEN Y2 = MiniDY%
		MiniRestore X1, Y1, X2, Y2
	END IF
	MiniPX% = PXX
	MiniPY% = PYY
	MiniDX% = EndX
	MiniDY% = EndY
	Changed = 1
END IF

FOR I = 1 TO EnemyCount%
	IF ObjOn%(I) THEN
		EXX = MINIX + INT(ObjX!(I) * MTILE)
		EYY = MINIY + INT(ObjY!(I) * MTILE)
	ELSE
		EXX = -1
		EYY = -1
	END IF
	IF EXX <> MiniEnX%(I) OR EYY <> MiniEnY%(I) THEN
		IF MiniEnX%(I) >= 0 THEN MiniRestore MiniEnX%(I), MiniEnY%(I), MiniEnX%(I) + 1, MiniEnY%(I) + 1
		MiniEnX%(I) = EXX
		MiniEnY%(I) = EYY
		Changed = 1
	END IF
NEXT I
IF Changed = 0 THEN EXIT SUB

FOR I = 1 TO EnemyCount%
	IF MiniEnX%(I) >= 0 THEN LINE (MiniEnX%(I), MiniEnY%(I))-(MiniEnX%(I) + 1, MiniEnY%(I) + 1), 4, BF
NEXT I
LINE (PXX, PYY)-(PXX + 1, PYY + 1), 15, BF
LINE (PXX + 1, PYY + 1)-(EndX, EndY), 15
END SUB

SUB UpdatePlayer
'Turning, walking (low steps are climbed smoothly, high ones block),
'jumping and falling.
TurnDir = 0
IF KeyDown%(KD) OR KeyDown%(KRIGHT) THEN TurnDir = TurnDir + 1
IF KeyDown%(KA) OR KeyDown%(KLEFT) THEN TurnDir = TurnDir - 1
IF TurnDir THEN
	PA! = PA! + TurnDir * TURNSPEED! * FrameDt!
	IF PA! < 0 THEN PA! = PA! + TWOPI!
	IF PA! >= TWOPI! THEN PA! = PA! - TWOPI!
	CosA! = COS(PA!)
	SinA! = SIN(PA!)
END IF

MoveDir = 0
IF KeyDown%(KW) OR KeyDown%(KUP) THEN MoveDir = MoveDir + 1
IF KeyDown%(KS) OR KeyDown%(KDOWN) THEN MoveDir = MoveDir - 1
Fwd! = 0
IF MoveDir > 0 THEN Fwd! = MOVESPEED!
IF MoveDir < 0 THEN Fwd! = -BACKSPEED!

StrafeDir = 0
IF KeyDown%(KE) THEN StrafeDir = StrafeDir + 1
IF KeyDown%(KQ) THEN StrafeDir = StrafeDir - 1
Strafe! = StrafeDir * STRAFESPEED!

IF Fwd! <> 0 OR Strafe! <> 0 THEN
	MoveBody PX!, PY!, PX! + (CosA! * Fwd! - SinA! * Strafe!) * FrameDt!, PY! + (SinA! * Fwd! + CosA! * Strafe!) * FrameDt!, PRADIUS!, PZ!
END IF

'Vertical: rise onto a low step, or jump, fall and land.
Fl = Support%(PX!, PY!, PRADIUS!)
IF JumpQueued% THEN
	IF PZ! = Fl THEN VZ! = JUMPSPEED!
	JumpQueued% = 0
END IF
IF PZ! < Fl THEN
	PZ! = PZ! + RISESPEED! * FrameDt!
	IF PZ! > Fl THEN PZ! = Fl
	VZ! = 0
ELSEIF PZ! > Fl OR VZ! > 0 THEN
	VZ! = VZ! - GRAVITY! * FrameDt!
	PZ! = PZ! + VZ! * FrameDt!
	IF PZ! <= Fl THEN
		PZ! = Fl
		VZ! = 0
	END IF
END IF
IF PZ! > CEILH - 8 - EYEH THEN
	PZ! = CEILH - 8 - EYEH
	IF VZ! > 0 THEN VZ! = 0
END IF
END SUB

SUB UpdateTiming
'TIMER only ticks 18.2 times a second, so the frame time is averaged
'over half a second. All movement is scaled by FrameDt!, which keeps the
'game speed the same on slow and fast machines.
StatFrames% = StatFrames% + 1
E! = SecondsSince!(StatT!)
IF E! >= .5 THEN
	Fps% = CINT(StatFrames% / E!)
	FrameDt! = E! / StatFrames%
	IF FrameDt! > MAXDT! THEN FrameDt! = MAXDT!
	StatT! = TIMER
	StatFrames% = 0
END IF
AnimT! = AnimT! + FrameDt!
'Keeps INT(AnimT! * ANIMRATE!) small; 1000 s is a whole number of frames.
IF AnimT! >= 1000 THEN AnimT! = AnimT! - 1000
END SUB
