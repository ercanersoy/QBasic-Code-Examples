' CUBE.BAS - Cube animation
' Copyright (C) 2026 Ercan Ersoy
' This code licensed under MIT License.
'
' Written with Claude Code Opus 5.5.
'
' Flicker-free drawing: SCREEN 12 has no second video page, so the
' 4 VGA bit planes are split into two buffers:
'   buffer 0 = planes 0-1, buffer 1 = planes 2-3.
' The hidden buffer is drawn through the VGA map mask, then the palette
' is switched to show it all at once (palette page flipping).
'
' Hidden line removal: only the edges of faces turned towards the
' viewer are drawn, so the cube looks solid. A plain wireframe cube is
' ambiguous (Necker cube) and often looks distorted or inside out.
' Press any key to exit.

DECLARE SUB DrawCube (buf AS INTEGER, col AS INTEGER)

CONST NV = 8        ' number of vertices
CONST NE = 12       ' number of edges
CONST NF = 6        ' number of faces
CONST SIZE = 100    ' half of the cube's edge length
CONST DIST = 1000   ' camera distance (far enough to avoid distortion)
CONST FOV = 830     ' perspective factor (screen distance in pixels)
CONST CX = 320      ' screen center X
CONST CY = 240      ' screen center Y
CONST GRAY = 42 + 42 * 256& + 42 * 65536   ' light gray (R, G, B: 0-63)

DIM SHARED vx(NV - 1), vy(NV - 1), vz(NV - 1)       ' original vertices
DIM SHARED px(1, NV - 1) AS INTEGER                  ' screen coordinates
DIM SHARED py(1, NV - 1) AS INTEGER                  ' for each buffer
DIM SHARED e1(NE - 1) AS INTEGER, e2(NE - 1) AS INTEGER   ' edge endpoints
DIM SHARED ef1(NE - 1) AS INTEGER, ef2(NE - 1) AS INTEGER ' faces of each edge
DIM SHARED fa(NF - 1) AS INTEGER, fb(NF - 1) AS INTEGER   ' 3 vertices of each
DIM SHARED fc(NF - 1) AS INTEGER                          ' face (for winding)
DIM SHARED fv(NF - 1) AS INTEGER                     ' is the face visible?
DIM SHARED ed(1, NE - 1) AS INTEGER                  ' edges drawn per buffer
DIM SHARED mask(1) AS INTEGER                        ' buffer plane masks
mask(0) = 3: mask(1) = 12
DIM pal0(15) AS LONG, pal1(15) AS LONG               ' the two palettes
DIM vis AS INTEGER, hid AS INTEGER                   ' buffer numbers

' --- Read vertices ---
FOR i = 0 TO NV - 1
    READ x, y, z
    vx(i) = x * SIZE: vy(i) = y * SIZE: vz(i) = z * SIZE
NEXT i

' --- Read edges and the two faces each edge belongs to ---
FOR i = 0 TO NE - 1
    READ e1(i), e2(i), ef1(i), ef2(i)
NEXT i

' --- Read faces (first 3 vertices, in a consistent winding order) ---
FOR i = 0 TO NF - 1
    READ fa(i), fb(i), fc(i)
NEXT i

' Palette 0 shows buffer 0 (planes 0-1) and hides buffer 1.
' Palette 1 shows buffer 1 (planes 2-3) and hides buffer 0.
' A pixel is light gray when its visible buffer is non-zero.
FOR i = 0 TO 15
    IF (i AND 3) THEN pal0(i) = GRAY ELSE pal0(i) = 0
    IF (i \ 4) THEN pal1(i) = GRAY ELSE pal1(i) = 0
NEXT i

SCREEN 12
PALETTE USING pal0(0)
CLS
' Text is written to both buffers (color 15 = all planes).
COLOR 15
LOCATE 1, 33: PRINT "Cube Animation"
LOCATE 30, 30: PRINT "Press any key to exit";

vis = 0                       ' visible buffer
ax = 0: ay = 0: az = 0        ' rotation angles
dt = 1 / 70                   ' estimated frame time (seconds)
frames = 0: tm! = TIMER

DO
    ' Measure the average frame time every half second. TIMER only
    ' changes 18.2 times per second, so the angles are not taken from
    ' TIMER directly; they are advanced by dt each frame instead. This
    ' keeps the rotation speed independent of the computer's speed
    ' and the motion smooth.
    frames = frames + 1
    tn! = TIMER
    IF tn! < tm! THEN tm! = tn!: frames = 0      ' midnight rollover
    IF tn! - tm! >= .5 THEN dt = (tn! - tm!) / frames: frames = 0: tm! = tn!

    ax = ax + .6 * dt: ay = ay + .9 * dt: az = az + .35 * dt
    IF ax > 6.2832 THEN ax = ax - 6.2832
    IF ay > 6.2832 THEN ay = ay - 6.2832
    IF az > 6.2832 THEN az = az - 6.2832

    sx = SIN(ax): cx1 = COS(ax)
    sy = SIN(ay): cy1 = COS(ay)
    sz = SIN(az): cz1 = COS(az)

    ' Combine the X, Y and Z rotations into a single 3x3 matrix,
    ' so each vertex needs only 3 lines of math.
    m11 = cy1 * cz1: m12 = sx * sy * cz1 - cx1 * sz: m13 = cx1 * sy * cz1 + sx * sz
    m21 = cy1 * sz: m22 = sx * sy * sz + cx1 * cz1: m23 = cx1 * sy * sz - sx * cz1
    m31 = -sy: m32 = sx * cy1: m33 = cx1 * cy1

    hid = 1 - vis             ' draw into the hidden buffer

    ' Erase the old cube in the hidden buffer (its planes only)
    DrawCube hid, 0

    FOR i = 0 TO NV - 1
        x = vx(i): y = vy(i): z = vz(i)
        ' Rotate and apply perspective projection
        f = FOV / (x * m31 + y * m32 + z * m33 + DIST)
        px(hid, i) = CX + (x * m11 + y * m12 + z * m13) * f
        py(hid, i) = CY + (x * m21 + y * m22 + z * m23) * f
    NEXT i

    ' Draw the new cube into the hidden buffer
    DrawCube hid, 1

    ' Wait for vertical retrace and swap buffers
    WAIT &H3DA, 8
    IF hid = 0 THEN PALETTE USING pal0(0) ELSE PALETTE USING pal1(0)
    vis = hid
LOOP WHILE INKEY$ = ""

SCREEN 0
WIDTH 80
CLS
END

' --- Cube vertices (x, y, z) ---
DATA -1,-1,-1,  1,-1,-1,  1, 1,-1, -1, 1,-1
DATA -1,-1, 1,  1,-1, 1,  1, 1, 1, -1, 1, 1

' --- Edges (start, end, face 1, face 2) ---
DATA 0,1,0,2,  1,2,0,5,  2,3,0,3,  3,0,0,4
DATA 4,5,1,2,  5,6,1,5,  6,7,1,3,  7,4,1,4
DATA 0,4,2,4,  1,5,2,5,  2,6,3,5,  3,7,3,4

' --- Faces (3 vertices of each face, same winding for all faces) ---
DATA 0,1,2,  4,7,6,  0,4,5,  3,2,6,  0,3,7,  1,5,6

' Draw the cube into buffer "buf". col = 0 erases, col = 1 draws.
' When drawing, a face is visible if its projected vertices turn
' clockwise on the screen; an edge is drawn if one of its faces is
' visible. The drawn edges are remembered so they can be erased later.
' Color 5 sets a bit in both planes 0-1 and planes 2-3; the map mask
' decides which buffer is actually written.
' Note: QBasic resets the map mask to 15 after every LINE (BF included),
' so the mask is set again before each line.
SUB DrawCube (buf AS INTEGER, col AS INTEGER)
    IF col THEN
        FOR i = 0 TO NF - 1
            a = fa(i): b = fb(i): c = fc(i)
            ux = px(buf, b) - px(buf, a): uy = py(buf, b) - py(buf, a)
            wx = px(buf, c) - px(buf, a): wy = py(buf, c) - py(buf, a)
            fv(i) = (ux * wy - uy * wx > 0)
        NEXT i
        FOR i = 0 TO NE - 1
            ed(buf, i) = fv(ef1(i)) OR fv(ef2(i))
        NEXT i
    END IF

    m = mask(buf)
    FOR i = 0 TO NE - 1
        IF ed(buf, i) THEN
            OUT &H3C4, 2: OUT &H3C5, m
            LINE (px(buf, e1(i)), py(buf, e1(i)))-(px(buf, e2(i)), py(buf, e2(i))), col * 5
        END IF
    NEXT i
END SUB

