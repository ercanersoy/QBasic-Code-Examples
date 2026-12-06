' TUI.BAS - TUI for QBASIC
' Copyright (C) 2026 Ercan Ersoy
' This code licensed under MIT License.

' Written with Opus 5.5 of Claude Code.

DEFINT A-Z

DECLARE SUB InitApp ()
DECLARE SUB PText (r, c, s$, fg, bg)
DECLARE SUB PokeCh (r, c, ch, attr)
DECLARE SUB FillRect (r1, c1, r2, c2, ch$, fg, bg)
DECLARE SUB DrawBox (r1, c1, r2, c2, fg, bg, title$)
DECLARE SUB SaveRect (r1, c1, r2, c2)
DECLARE SUB RestoreRect ()
DECLARE SUB OpenWin (r1, c1, r2, c2, fg, bg, title$)
DECLARE SUB CloseWin ()
DECLARE SUB StatusBar (s$)
DECLARE SUB TitleBar (t$, rt$)
DECLARE SUB MainBars ()
DECLARE SUB DrawClock ()
DECLARE FUNCTION GetKey$ ()
DECLARE FUNCTION ReadKey ()
DECLARE FUNCTION MsgBox (title$, msg$, kind)
DECLARE FUNCTION InputBox$ (title$, prompt$, default$, maxlen)
DECLARE FUNCTION EditField$ (r, c, w, init$, maxlen, ek)
DECLARE FUNCTION ErrText$ (e)
DECLARE SUB ShowError (e, what$)
DECLARE SUB DrawDesktop ()
DECLARE SUB ShowHelp ()
DECLARE SUB SysInfo ()
DECLARE SUB DosShell ()
DECLARE SUB AsciiTable ()
DECLARE SUB AsciiCell (r1, c1, code, cur)
DECLARE FUNCTION GetCurDir$ ()
DECLARE FUNCTION PJoin$ (p$, n$)
DECLARE FUNCTION PParent$ (p$)
DECLARE FUNCTION PLast$ (p$)
DECLARE FUNCTION FileExists (f$)
DECLARE FUNCTION DirExists (d$)
DECLARE FUNCTION CopyFile (src$, dst$)
DECLARE FUNCTION FmtSize$ (v&)
DECLARE SUB FileManager ()
DECLARE SUB FmLoad ()
DECLARE SUB FmReadList (cmd$, isDir)
DECLARE SUB FmSort (a, b)
DECLARE SUB FmFrame ()
DECLARE SUB FmDrawList (sel, topI)
DECLARE SUB FmDrawInfo (sel)
DECLARE FUNCTION FmFind (n$)
DECLARE SUB FmMsg (s$)
DECLARE SUB Editor (f$)
DECLARE SUB EdClear ()
DECLARE SUB EdLoad (f$)
DECLARE FUNCTION EdClean$ (s$)
DECLARE FUNCTION EdSave (askName)
DECLARE FUNCTION EdConfirm ()
DECLARE FUNCTION EdCommand (code)
DECLARE FUNCTION EdInsLine (at, s$)
DECLARE SUB EdDelLine (at)
DECLARE SUB EdFrame ()
DECLARE SUB EdDrawLine (n)
DECLARE SUB EdDrawAll ()
DECLARE SUB EdStatus ()
DECLARE FUNCTION EdFind (s$, sy, sx)
DECLARE SUB EdReplace ()
DECLARE FUNCTION EdName$ ()
DECLARE FUNCTION EdGet$ (n)
DECLARE SUB Calculator ()
DECLARE SUB CalcDraw (r1, c1, fk)
DECLARE SUB CalcPress (lab$)
DECLARE FUNCTION EvalExpr# (s$)
DECLARE FUNCTION ParseSum# ()
DECLARE FUNCTION ParseProd# ()
DECLARE FUNCTION ParseUnary# ()
DECLARE FUNCTION ParsePow# ()
DECLARE FUNCTION ParsePost# ()
DECLARE FUNCTION ParseAtom# ()
DECLARE FUNCTION ExPeek$ ()
DECLARE FUNCTION FmtNum$ (v#)

CONST TRUE = -1, FALSE = 0
CONST MAXL = 600, MAXF = 400, MAXLVL = 8
CONST ETOP = 3, EROWS = 20, ELEFT = 2, ECOLS = 78, EMAXW = 100
CONST FTOP = 3, FROWS = 21

' --- Key codes (extended keys are negative) ---
CONST KENTER = 13, KESC = 27, KBS = 8, KTAB = 9, KSTAB = -15
CONST KF1 = -59, KF2 = -60, KF3 = -61, KF4 = -62, KF5 = -63
CONST KF6 = -64, KF7 = -65, KF8 = -66, KF9 = -67, KF10 = -68
CONST KUP = -72, KDN = -80, KLT = -75, KRT = -77
CONST KHOME = -71, KEND = -79, KPGUP = -73, KPGDN = -81
CONST KINS = -82, KDEL = -83
CONST KCLT = -115, KCRT = -116, KCEND = -117, KCHOME = -119

' Larger stack for the expression evaluator
CLEAR , , 4096

' Keep arrays in far memory (far heap)
' $DYNAMIC

' --- Global state ---
DIM SHARED VSeg AS LONG, ErrCode, DlgOK, ClockOn, LastClk$, TmpFile$, ClkR, ClkC
DIM SHARED ScrLvl, ScrBuf$(1 TO MAXLVL)
DIM SHARED ScrR1(1 TO MAXLVL), ScrC1(1 TO MAXLVL), ScrR2(1 TO MAXLVL), ScrC2(1 TO MAXLVL)
DIM SHARED ScrCR(1 TO MAXLVL), ScrCC(1 TO MAXLVL)

' --- File manager ---
DIM SHARED FmName$(1 TO MAXF), FmSize(1 TO MAXF) AS LONG, FmIsDir(1 TO MAXF)
DIM SHARED FmCount, FmPath$, FmDirs, FmFiles, FmTotal AS LONG, FmFull

' --- Text editor ---
' Lines live in a fixed-length array in far memory; it is only
' allocated with REDIM while the editor is open (600 x 100 bytes).
DIM SHARED EdL(1 TO 1) AS STRING * 100
DIM SHARED EdN, EdX, EdY, EdTop, EdLeft, EdMod, EdFile$
DIM SHARED EdIns, Clip$, ClipOK, FindS$, EdHiY, EdHiX, EdHiN, EdFull

' --- Calculator ---
DIM SHARED Ex$, XPos, ExErr, ExDepth, AnsV AS DOUBLE
DIM SHARED CalcExpr$, CalcRes$, CalcHist$(1 TO 3), CalcLab$(1 TO 25)

ON ERROR GOTO ErrTrap

InitApp
DrawDesktop

' Main screen: every option is selected with a function key
quit = FALSE
DO
  k = ReadKey
  SELECT CASE k
    CASE KF1
      ShowHelp
    CASE KF2
      FileManager
      DrawDesktop
    CASE KF3
      Editor ""
      DrawDesktop
    CASE KF4
      Calculator
    CASE KF5
      AsciiTable
    CASE KF6
      SysInfo
    CASE KF7
      DosShell
      DrawDesktop
    CASE KF10
      IF MsgBox("Exit", "Exit TUI?", 1) = 1 THEN quit = TRUE
  END SELECT
LOOP UNTIL quit

COLOR 7, 0: CLS
LOCATE 1, 1, 1
PRINT "TUI closed. Goodbye!"
SYSTEM

' --- Global error handler: stores the error code and continues ---
ErrTrap:
  ErrCode = ERR
  RESUME NEXT

' ===========================================================================
'  BASIC SCREEN ROUTINES
' ===========================================================================

SUB InitApp
  SCREEN 0
  WIDTH 80, 25
  DEF SEG = &H40
  IF PEEK(&H49) = 7 THEN VSeg = &HB000& ELSE VSeg = &HB800&
  DEF SEG = VSeg
  COLOR 7, 0: CLS
  LOCATE , , 0
  ClockOn = TRUE: ClkR = 25: ClkC = 72: EdIns = TRUE: ScrLvl = 0

  ' Temporary file: TEMP / TMP first, otherwise the current directory
  t$ = ENVIRON$("TEMP")
  IF t$ = "" THEN t$ = ENVIRON$("TMP")
  TmpFile$ = "TUI.TMP"
  IF t$ <> "" THEN
    ErrCode = 0
    h = FREEFILE
    OPEN PJoin$(t$, "TUI.TMP") FOR OUTPUT AS #h
    IF ErrCode = 0 THEN
      CLOSE #h
      TmpFile$ = PJoin$(t$, "TUI.TMP")
    END IF
  END IF
  FmPath$ = GetCurDir$

  ' Calculator key labels
  t$ = "7  8  9  /  C  4  5  6  *  <- 1  2  3  -  (  0  .  ^  +  )  SQR%  ANSPI ="
  FOR i = 1 TO 25
    CalcLab$(i) = RTRIM$(MID$(t$, (i - 1) * 3 + 1, 3))
  NEXT
  CalcRes$ = "0"
END SUB

' Prints text; clips at column 80 and writes the last cell of row 25
' directly to video memory so the screen does not scroll.
SUB PText (r, c, s$, fg, bg)
  IF r < 1 OR r > 25 OR c > 80 THEN EXIT SUB
  t$ = s$: cc = c
  IF cc < 1 THEN t$ = MID$(t$, 2 - cc): cc = 1
  IF cc + LEN(t$) - 1 > 80 THEN t$ = LEFT$(t$, 81 - cc)
  IF LEN(t$) = 0 THEN EXIT SUB
  COLOR fg, bg
  IF r = 25 AND cc + LEN(t$) - 1 = 80 THEN
    IF LEN(t$) > 1 THEN
      LOCATE 25, cc
      PRINT LEFT$(t$, LEN(t$) - 1);
    END IF
    PokeCh 25, 80, ASC(RIGHT$(t$, 1)), (bg AND 7) * 16 + (fg AND 15)
  ELSE
    LOCATE r, cc
    PRINT t$;
  END IF
END SUB

SUB PokeCh (r, c, ch, attr)
  DEF SEG = VSeg
  o = ((r - 1) * 80 + (c - 1)) * 2
  POKE o, ch
  POKE o + 1, attr
END SUB

SUB FillRect (r1, c1, r2, c2, ch$, fg, bg)
  IF c2 < c1 THEN EXIT SUB
  s$ = STRING$(c2 - c1 + 1, ch$)
  FOR r = r1 TO r2
    PText r, c1, s$, fg, bg
  NEXT
END SUB

SUB DrawBox (r1, c1, r2, c2, fg, bg, title$)
  w = c2 - c1 - 1
  PText r1, c1, CHR$(201) + STRING$(w, 205) + CHR$(187), fg, bg
  FOR r = r1 + 1 TO r2 - 1
    PText r, c1, CHR$(186) + SPACE$(w) + CHR$(186), fg, bg
  NEXT
  PText r2, c1, CHR$(200) + STRING$(w, 205) + CHR$(188), fg, bg
  IF title$ <> "" THEN
    t$ = " " + LEFT$(title$, w - 4) + " "
    PText r1, c1 + (c2 - c1 + 1 - LEN(t$)) \ 2, t$, fg, bg
  END IF
END SUB

SUB SaveRect (r1, c1, r2, c2)
  IF ScrLvl >= MAXLVL THEN EXIT SUB
  a = r1: b = c1: e = r2: d = c2
  IF e > 25 THEN e = 25
  IF d > 80 THEN d = 80
  ScrLvl = ScrLvl + 1
  ScrR1(ScrLvl) = a: ScrC1(ScrLvl) = b: ScrR2(ScrLvl) = e: ScrC2(ScrLvl) = d
  ScrCR(ScrLvl) = CSRLIN: ScrCC(ScrLvl) = POS(0)
  wb = (d - b + 1) * 2
  buf$ = SPACE$((e - a + 1) * wb)
  p = 1
  DEF SEG = VSeg
  FOR r = a TO e
    o = ((r - 1) * 80 + (b - 1)) * 2
    FOR i = 0 TO wb - 1
      MID$(buf$, p, 1) = CHR$(PEEK(o + i))
      p = p + 1
    NEXT
  NEXT
  ScrBuf$(ScrLvl) = buf$
END SUB

SUB RestoreRect
  IF ScrLvl < 1 THEN EXIT SUB
  a = ScrR1(ScrLvl): b = ScrC1(ScrLvl): e = ScrR2(ScrLvl): d = ScrC2(ScrLvl)
  wb = (d - b + 1) * 2
  p = 1
  DEF SEG = VSeg
  FOR r = a TO e
    o = ((r - 1) * 80 + (b - 1)) * 2
    FOR i = 0 TO wb - 1
      POKE o + i, ASC(MID$(ScrBuf$(ScrLvl), p, 1))
      p = p + 1
    NEXT
  NEXT
  ScrBuf$(ScrLvl) = ""
  LOCATE ScrCR(ScrLvl), ScrCC(ScrLvl)
  ScrLvl = ScrLvl - 1
END SUB

SUB OpenWin (r1, c1, r2, c2, fg, bg, title$)
  SaveRect r1, c1, r2, c2
  DrawBox r1, c1, r2, c2, fg, bg, title$
END SUB

SUB CloseWin
  RestoreRect
END SUB

SUB StatusBar (s$)
  PText 25, 1, LEFT$(s$ + SPACE$(71), 71), 0, 7
  LastClk$ = ""
  DrawClock
END SUB

' Top bar: "TUI for QBASIC" or "TUI for QBASIC - <component>",
' with optional text at the right edge
SUB TitleBar (t$, rt$)
  s$ = " TUI for QBASIC"
  IF t$ <> "" THEN s$ = s$ + " - " + t$
  s$ = LEFT$(s$ + SPACE$(80), 80)
  IF rt$ <> "" THEN MID$(s$, 80 - LEN(rt$), LEN(rt$)) = rt$
  PText 1, 1, s$, 0, 7
END SUB

SUB MainBars
  TitleBar "", ""
  StatusBar " Press a function key."
END SUB

SUB DrawClock
  IF NOT ClockOn THEN EXIT SUB
  t$ = TIME$
  IF t$ = LastClk$ THEN EXIT SUB
  LastClk$ = t$
  r = CSRLIN: c = POS(0)
  PText ClkR, ClkC, " " + t$, 0, 7
  LOCATE r, c
END SUB

' Waits for a key; updates the clock while waiting
FUNCTION GetKey$
  DO
    k$ = INKEY$
    IF k$ <> "" THEN EXIT DO
    DrawClock
  LOOP
  GetKey$ = k$
END FUNCTION

' Converts a key to a number: normal keys are ASCII, extended keys negative
FUNCTION ReadKey
  k$ = GetKey$
  IF LEN(k$) = 2 THEN ReadKey = -ASC(MID$(k$, 2, 1)) ELSE ReadKey = ASC(k$)
END FUNCTION

' ===========================================================================
'  DIALOGS
' ===========================================================================

' kind: 0=OK 1=Yes/No 2=Yes/No/Cancel ; +10 = error
' +100 = left-aligned lines
' Returns: 1=OK/Yes 2=No 0=Cancel/Esc.  Lines are separated by "|".
FUNCTION MsgBox (title$, msg$, kind)
  DIM ml$(1 TO 20), bt$(1 TO 3), bx(1 TO 3)
  n = 0: s$ = msg$
  DO
    n = n + 1
    p = INSTR(s$, "|")
    IF p = 0 THEN
      ml$(n) = s$
      EXIT DO
    END IF
    ml$(n) = LEFT$(s$, p - 1): s$ = MID$(s$, p + 1)
  LOOP UNTIL n = 20

  bk = kind MOD 10
  fg = 7: bg = 0
  IF bk = 0 THEN
    nb = 1: bt$(1) = "OK"
  ELSE
    nb = 2: bt$(1) = "Yes": bt$(2) = "No"
    IF bk = 2 THEN nb = 3: bt$(3) = "Cancel"
  END IF

  w = LEN(title$) + 4
  FOR i = 1 TO n
    IF LEN(ml$(i)) > w THEN w = LEN(ml$(i))
  NEXT
  bw = 0
  FOR i = 1 TO nb: bw = bw + LEN(bt$(i)) + 6: NEXT
  IF bw > w THEN w = bw
  w = w + 6
  IF w > 78 THEN w = 78
  h = n + 5
  r1 = (25 - h) \ 2 + 1: r2 = r1 + h - 1
  c1 = (80 - w) \ 2 + 1: c2 = c1 + w - 1

  OpenWin r1, c1, r2, c2, 7, 0, title$
  FOR i = 1 TO n
    t$ = LEFT$(ml$(i), w - 4)
    IF kind >= 100 THEN PText r1 + 1 + i, c1 + 3, t$, fg, bg ELSE PText r1 + 1 + i, c1 + (w - LEN(t$)) \ 2, t$, fg, bg
  NEXT
  x = c1 + (w - bw) \ 2 + 1
  FOR i = 1 TO nb
    bx(i) = x: x = x + LEN(bt$(i)) + 6
  NEXT

  sel = 1: res = -1
  LOCATE , , 0
  DO
    FOR i = 1 TO nb
      t$ = "[ " + bt$(i) + " ]"
      IF i = sel THEN PText r2 - 1, bx(i), t$, 0, 7 ELSE PText r2 - 1, bx(i), t$, 7, 0
    NEXT
    k = ReadKey
    SELECT CASE k
      CASE KLT, KSTAB
        sel = sel - 1: IF sel < 1 THEN sel = nb
      CASE KRT, KTAB
        sel = sel + 1: IF sel > nb THEN sel = 1
      CASE KENTER, 32
        res = sel
      CASE KESC
        res = 0
      CASE ELSE
        c$ = UCASE$(CHR$(ABS(k) MOD 256))
        IF k > 0 THEN
          IF bk = 0 AND c$ = "O" THEN res = 1
          IF bk > 0 AND c$ = "Y" THEN res = 1
          IF bk > 0 AND c$ = "N" THEN res = 2
          IF bk = 2 AND c$ = "C" THEN res = 0
        END IF
    END SELECT
  LOOP WHILE res = -1
  CloseWin
  IF res = 3 THEN res = 0
  MsgBox = res
END FUNCTION

FUNCTION InputBox$ (title$, prompt$, default$, maxlen)
  r1 = 9: r2 = 15: c1 = 9: c2 = 72
  OpenWin r1, c1, r2, c2, 7, 0, title$
  PText r1 + 2, c1 + 3, prompt$, 7, 0
  PText r1 + 5, c1 + 3, "Enter: OK    Esc: Cancel", 7, 0
  k = 0
  t$ = EditField$(r1 + 3, c1 + 3, c2 - c1 - 5, default$, maxlen, k)
  CloseWin
  IF k = KESC THEN
    DlgOK = FALSE: InputBox$ = ""
  ELSE
    DlgOK = TRUE: InputBox$ = LTRIM$(RTRIM$(t$))
  END IF
END FUNCTION

' Single-line edit field. Typing first replaces the default text.
FUNCTION EditField$ (r, c, w, init$, maxlen, ek)
  t$ = init$: p = LEN(t$) + 1: ofs = 1: first = TRUE
  DO
    IF p < ofs THEN ofs = p
    IF p > ofs + w - 1 THEN ofs = p - w + 1
    v$ = MID$(t$, ofs, w)
    IF first AND t$ <> "" THEN
      PText r, c, v$, 7, 0
      PText r, c + LEN(v$), SPACE$(w - LEN(v$)), 0, 7
    ELSE
      PText r, c, v$ + SPACE$(w - LEN(v$)), 0, 7
    END IF
    LOCATE r, c + p - ofs, 1, 6, 7
    k = ReadKey
    SELECT CASE k
      CASE KENTER, KESC
        ek = k
        EXIT DO
      CASE KLT
        IF p > 1 THEN p = p - 1
      CASE KRT
        IF p <= LEN(t$) THEN p = p + 1
      CASE KHOME
        p = 1
      CASE KEND
        p = LEN(t$) + 1
      CASE KBS
        IF first THEN
          t$ = "": p = 1
        ELSEIF p > 1 THEN
          t$ = LEFT$(t$, p - 2) + MID$(t$, p): p = p - 1
        END IF
      CASE KDEL
        IF first THEN
          t$ = "": p = 1
        ELSEIF p <= LEN(t$) THEN
          t$ = LEFT$(t$, p - 1) + MID$(t$, p + 1)
        END IF
      CASE 32 TO 126, 128 TO 255
        IF first THEN t$ = "": p = 1
        IF LEN(t$) < maxlen THEN
          t$ = LEFT$(t$, p - 1) + CHR$(k) + MID$(t$, p): p = p + 1
        END IF
    END SELECT
    first = FALSE
  LOOP
  LOCATE , , 0
  EditField$ = t$
END FUNCTION

FUNCTION ErrText$ (e)
  SELECT CASE e
    CASE 5: t$ = "Illegal function call"
    CASE 6: t$ = "Overflow"
    CASE 7: t$ = "Out of memory"
    CASE 11: t$ = "Division by zero"
    CASE 14: t$ = "Out of string space"
    CASE 52, 64: t$ = "Bad file name"
    CASE 53: t$ = "File not found"
    CASE 55: t$ = "File already open"
    CASE 57: t$ = "Device I/O error"
    CASE 58: t$ = "File already exists"
    CASE 61: t$ = "Disk full"
    CASE 62: t$ = "Input past end of file"
    CASE 67: t$ = "Too many files"
    CASE 68: t$ = "Device unavailable"
    CASE 70: t$ = "Permission denied (write-protected)"
    CASE 71: t$ = "Disk not ready"
    CASE 72: t$ = "Disk-media error"
    CASE 74: t$ = "Rename across disks"
    CASE 75: t$ = "Path/File access error"
    CASE 76: t$ = "Path not found"
    CASE ELSE: t$ = "Error"
  END SELECT
  ErrText$ = t$ + " (" + LTRIM$(STR$(e)) + ")"
END FUNCTION

SUB ShowError (e, what$)
  dummy = MsgBox("Error", what$ + "|" + ErrText$(e), 10)
END SUB

' ===========================================================================
'  DESKTOP AND MAIN COMMANDS
' ===========================================================================

SUB DrawDesktop
  DIM op$(1 TO 8)
  LOCATE , , 0
  COLOR 7, 0: CLS
  MainBars
  op$(1) = "F1   Help"
  op$(2) = "F2   File Manager"
  op$(3) = "F3   Text Editor"
  op$(4) = "F4   Calculator"
  op$(5) = "F5   ASCII Table"
  op$(6) = "F6   System Information"
  op$(7) = "F7   DOS Shell"
  op$(8) = "F10  Exit"
  r1 = 7: c1 = 25: r2 = 18: c2 = 56
  DrawBox r1, c1, r2, c2, 7, 0, "Main Menu"
  FOR i = 1 TO 8
    PText r1 + 1 + i, c1 + 4, op$(i), 7, 0
  NEXT
END SUB

SUB ShowHelp
  t$ = "TUI for QBASIC|"
  t$ = t$ + "A single BAS file for QBasic 1.1||"
  t$ = t$ + "MAIN SCREEN|"
  t$ = t$ + "F1 .................. This help|"
  t$ = t$ + "F2 .................. File Manager|"
  t$ = t$ + "F3 .................. Text Editor|"
  t$ = t$ + "F4 .................. Calculator|"
  t$ = t$ + "F5 .................. ASCII Table|"
  t$ = t$ + "F6 .................. System Information|"
  t$ = t$ + "F7 .................. DOS Shell|"
  t$ = t$ + "F10 ................. Exit||"
  t$ = t$ + "In dialogs: Arrows/Tab move, Enter selects, Esc cancels."
  TitleBar "Help", ""
  StatusBar " Enter/Esc Close"
  dummy = MsgBox("Help", t$, 100)
  MainBars
END SUB

SUB SysInfo
  d$ = DATE$
  t$ = "Date .............. " + d$ + "|"
  t$ = t$ + "Time .............. " + TIME$ + "|"
  t$ = t$ + "Current directory . " + LEFT$(GetCurDir$, 40) + "|"
  t$ = t$ + "Temporary file .... " + LEFT$(TmpFile$, 40) + "|"
  t$ = t$ + "Command interpreter " + LEFT$(ENVIRON$("COMSPEC"), 40) + "|"
  t$ = t$ + "Free string space . " + LTRIM$(STR$(FRE(""))) + " bytes|"
  t$ = t$ + "Free memory ....... " + LTRIM$(STR$(FRE(-1))) + " bytes|"
  t$ = t$ + "Video segment ..... " + HEX$(VSeg) + "h"
  TitleBar "System Information", ""
  StatusBar " Enter/Esc Close"
  dummy = MsgBox("System Information", t$, 100)
  MainBars
END SUB

SUB DosShell
  COLOR 7, 0: CLS
  LOCATE 1, 1, 1
  PRINT "TUI DOS shell. Type EXIT to return to TUI."
  PRINT
  ErrCode = 0
  SHELL
  IF ErrCode THEN
    PRINT "Could not start the shell: "; ErrText$(ErrCode)
    PRINT "Press any key..."
    k$ = GetKey$
  END IF
  LOCATE , , 0
END SUB

' ===========================================================================
'  ASCII TABLE
' ===========================================================================

SUB AsciiCell (r1, c1, code, cur)
  r = r1 + 2 + code \ 16: c = c1 + 6 + (code MOD 16) * 3
  IF code = cur THEN a = &H70 ELSE a = &H7
  PokeCh r, c, 32, a
  PokeCh r, c + 1, code, a
  PokeCh r, c + 2, 32, a
END SUB

SUB AsciiTable
  r1 = 2: c1 = 12: r2 = 23: c2 = 67
  TitleBar "ASCII Table", ""
  StatusBar " Arrows/PgUp/PgDn Select   Home/End First/Last   F10 Close"
  OpenWin r1, c1, r2, c2, 7, 0, "ASCII Table"
  FOR x = 0 TO 15
    PText r1 + 1, c1 + 7 + x * 3, HEX$(x), 7, 0
  NEXT
  FOR y = 0 TO 15
    PText r1 + 2 + y, c1 + 2, HEX$(y) + "x", 7, 0
  NEXT
  cur = 65
  FOR i = 0 TO 255
    AsciiCell r1, c1, i, cur
  NEXT
  PText r1 + 20, c1 + 2, "Arrows/PgUp/PgDn: Select   Esc/F10: Close", 7, 0
  LOCATE , , 0
  DO
    t$ = "Dec:" + STR$(cur) + "   Hex: " + RIGHT$("0" + HEX$(cur), 2) + "h   Oct: " + OCT$(cur) + "   Char: "
    t$ = LEFT$(t$ + SPACE$(50), 50)
    PText r1 + 19, c1 + 2, t$, 7, 0
    PokeCh r1 + 19, c1 + 2 + LEN(RTRIM$(t$)) + 1, cur, &H7
    k = ReadKey
    old = cur
    SELECT CASE k
      CASE KLT: cur = cur - 1
      CASE KRT: cur = cur + 1
      CASE KUP: cur = cur - 16
      CASE KDN: cur = cur + 16
      CASE KPGUP: cur = cur - 64
      CASE KPGDN: cur = cur + 64
      CASE KHOME: cur = 0
      CASE KEND: cur = 255
      CASE KESC, KENTER, KF10: EXIT DO
      CASE 32 TO 255: cur = k
    END SELECT
    cur = (cur + 256) MOD 256
    AsciiCell r1, c1, old, cur
    AsciiCell r1, c1, cur, cur
  LOOP
  CloseWin
  MainBars
END SUB

' ===========================================================================
'  FILE / DIRECTORY HELPERS
' ===========================================================================

FUNCTION GetCurDir$
  d$ = ""
  ErrCode = 0
  r = CSRLIN: c = POS(0)
  LOCATE 1, 1
  SHELL "CD > " + TmpFile$
  LOCATE r, c
  h = FREEFILE
  OPEN TmpFile$ FOR INPUT AS #h
  IF ErrCode = 0 THEN
    IF NOT EOF(h) THEN LINE INPUT #h, d$
    CLOSE #h
    KILL TmpFile$
  END IF
  ErrCode = 0
  d$ = UCASE$(LTRIM$(RTRIM$(d$)))
  IF MID$(d$, 2, 1) <> ":" THEN d$ = "C:\"
  GetCurDir$ = d$
END FUNCTION

FUNCTION PJoin$ (p$, n$)
  IF RIGHT$(p$, 1) = "\" OR RIGHT$(p$, 1) = ":" THEN PJoin$ = p$ + n$ ELSE PJoin$ = p$ + "\" + n$
END FUNCTION

FUNCTION PParent$ (p$)
  q = 0
  FOR i = LEN(p$) TO 1 STEP -1
    IF MID$(p$, i, 1) = "\" THEN q = i: EXIT FOR
  NEXT
  IF q <= 3 THEN PParent$ = LEFT$(p$, 2) + "\" ELSE PParent$ = LEFT$(p$, q - 1)
END FUNCTION

FUNCTION PLast$ (p$)
  q = 0
  FOR i = LEN(p$) TO 1 STEP -1
    IF MID$(p$, i, 1) = "\" THEN q = i: EXIT FOR
  NEXT
  PLast$ = MID$(p$, q + 1)
END FUNCTION

FUNCTION FileExists (f$)
  FileExists = FALSE
  IF f$ = "" OR INSTR(f$, "*") > 0 OR INSTR(f$, "?") > 0 THEN EXIT FUNCTION
  ErrCode = 0
  h = FREEFILE
  OPEN f$ FOR INPUT AS #h
  IF ErrCode = 0 THEN
    CLOSE #h
    FileExists = TRUE
  END IF
  ErrCode = 0
END FUNCTION

' Tests a directory with CHDIR, then returns to the current directory
FUNCTION DirExists (d$)
  ErrCode = 0
  CHDIR d$
  ok = (ErrCode = 0)
  ErrCode = 0
  IF FmPath$ <> "" THEN CHDIR FmPath$
  ErrCode = 0
  DirExists = ok
END FUNCTION

' Binary copy. Returns 0 on success, otherwise the error code
FUNCTION CopyFile (src$, dst$)
  IF UCASE$(src$) = UCASE$(dst$) THEN CopyFile = 58: EXIT FUNCTION
  ErrCode = 0
  h1 = FREEFILE
  OPEN src$ FOR BINARY ACCESS READ AS #h1
  IF ErrCode THEN CopyFile = ErrCode: EXIT FUNCTION
  KILL dst$
  ErrCode = 0
  h2 = FREEFILE
  OPEN dst$ FOR BINARY AS #h2
  IF ErrCode THEN
    e = ErrCode
    CLOSE #h1
    CopyFile = e
    EXIT FUNCTION
  END IF
  remain& = LOF(h1)
  DO WHILE remain& > 0 AND ErrCode = 0
    IF remain& > 4096 THEN n = 4096 ELSE n = remain&
    b$ = SPACE$(n)
    GET #h1, , b$
    PUT #h2, , b$
    remain& = remain& - n
  LOOP
  e = ErrCode
  CLOSE #h1, #h2
  b$ = ""
  CopyFile = e
  ErrCode = 0
END FUNCTION

FUNCTION FmtSize$ (v&)
  s$ = LTRIM$(STR$(v&)): t$ = ""
  DO WHILE LEN(s$) > 3
    t$ = "." + RIGHT$(s$, 3) + t$
    s$ = LEFT$(s$, LEN(s$) - 3)
  LOOP
  FmtSize$ = s$ + t$
END FUNCTION

' ===========================================================================
'  FILE MANAGER
' ===========================================================================

SUB FmReadList (cmd$, isDir)
  ErrCode = 0
  LOCATE 1, 1
  SHELL cmd$ + " > " + TmpFile$
  h = FREEFILE
  OPEN TmpFile$ FOR INPUT AS #h
  IF ErrCode THEN ErrCode = 0: EXIT SUB
  tn$ = UCASE$(PLast$(TmpFile$))
  DO WHILE NOT EOF(h)
    LINE INPUT #h, l$
    l$ = UCASE$(LTRIM$(RTRIM$(l$)))
    ok = TRUE
    IF l$ = "" OR l$ = "." OR l$ = ".." THEN ok = FALSE
    IF INSTR(l$, " ") OR INSTR(l$, ":") OR INSTR(l$, "\") THEN ok = FALSE
    IF isDir = FALSE AND l$ = tn$ THEN ok = FALSE
    IF ok THEN
      IF FmCount < MAXF THEN
        FmCount = FmCount + 1
        FmName$(FmCount) = l$: FmIsDir(FmCount) = isDir: FmSize(FmCount) = 0
      ELSE
        FmFull = TRUE
      END IF
    END IF
  LOOP
  CLOSE #h
  KILL TmpFile$
  ErrCode = 0
END SUB

SUB FmSort (a, b)
  FOR i = a + 1 TO b
    j = i
    DO WHILE j > a
      IF FmName$(j - 1) <= FmName$(j) THEN EXIT DO
      SWAP FmName$(j - 1), FmName$(j)
      SWAP FmSize(j - 1), FmSize(j)
      j = j - 1
    LOOP
  NEXT
END SUB

SUB FmLoad
  FmMsg "Reading directory..."
  FmCount = 0: FmFull = FALSE: FmTotal = 0
  IF LEN(FmPath$) > 3 THEN
    FmCount = 1: FmName$(1) = "..": FmIsDir(1) = TRUE: FmSize(1) = 0
  END IF
  first = FmCount + 1
  FmReadList "DIR " + PJoin$(FmPath$, "*.*") + " /B /AD", TRUE
  FmDirs = FmCount - first + 1
  FmSort first, FmCount
  first = FmCount + 1
  FmReadList "DIR " + PJoin$(FmPath$, "*.*") + " /B /A-D", FALSE
  FmFiles = FmCount - first + 1
  FOR i = first TO FmCount
    ErrCode = 0
    h = FREEFILE
    OPEN PJoin$(FmPath$, FmName$(i)) FOR BINARY ACCESS READ AS #h
    IF ErrCode = 0 THEN
      FmSize(i) = LOF(h)
      CLOSE #h
      FmTotal = FmTotal + FmSize(i)
    ELSE
      FmSize(i) = -1
    END IF
  NEXT
  ErrCode = 0
  FmSort first, FmCount
  IF FmFull THEN FmMsg "Warning: list limited to " + LTRIM$(STR$(MAXF)) + " items." ELSE FmMsg ""
END SUB

FUNCTION FmFind (n$)
  FmFind = 1
  FOR i = 1 TO FmCount
    IF FmName$(i) = UCASE$(n$) THEN FmFind = i: EXIT FOR
  NEXT
END FUNCTION

SUB FmMsg (s$)
  IF s$ = "" THEN
    StatusBar " F2 Drive F4 Edit F5 Copy F6 Move F7 MkDir F8 Delete F9 New F10 Back"
  ELSE
    StatusBar " " + s$
  END IF
END SUB

SUB FmFrame
  DIM k$(1 TO 12)
  COLOR 7, 0: CLS
  DrawBox 2, 1, 24, 54, 7, 0, ""
  DrawBox 2, 55, 24, 80, 7, 0, "Info"
  k$(1) = "Enter  Open/Run"
  k$(2) = "F2     Change drive"
  k$(3) = "F4     Edit"
  k$(4) = "F5     Copy"
  k$(5) = "F6     Move/Rename"
  k$(6) = "F7     New directory"
  k$(7) = "F8     Delete"
  k$(8) = "F9     New file"
  k$(9) = "Bksp   Parent dir"
  k$(10) = "Ctrl+R Refresh"
  k$(11) = "A-Z    Quick search"
  k$(12) = "F10    Main screen"
  PText 11, 55, CHR$(199) + STRING$(24, 196) + CHR$(182), 7, 0
  FOR i = 1 TO 12
    PText 11 + i, 57, LEFT$(k$(i), 7), 7, 0
    PText 11 + i, 64, MID$(k$(i), 8), 7, 0
  NEXT
END SUB

SUB FmDrawList (sel, topI)
  TitleBar "File Manager", ""
  t$ = " " + LEFT$(FmPath$, 48) + " "
  PText 2, 2, STRING$(52, 205), 7, 0
  PText 2, 2 + (52 - LEN(t$)) \ 2, t$, 7, 0
  FOR i = 0 TO FROWS - 1
    n = topI + i
    IF n <= FmCount THEN
      IF FmIsDir(n) THEN
        IF FmName$(n) = ".." THEN s$ = "<PARENT>" ELSE s$ = "<DIR>"
        fg = 7
      ELSE
        IF FmSize(n) < 0 THEN s$ = "?" ELSE s$ = FmtSize$(FmSize(n))
        fg = 7
      END IF
      t$ = " " + LEFT$(FmName$(n) + SPACE$(14), 14) + RIGHT$(SPACE$(14) + s$, 14)
      t$ = LEFT$(t$ + SPACE$(52), 52)
      IF n = sel THEN PText FTOP + i, 2, t$, 0, 7 ELSE PText FTOP + i, 2, t$, 7, 0
    ELSE
      PText FTOP + i, 2, SPACE$(52), 7, 0
    END IF
  NEXT
  ' scroll bar
  FOR i = 0 TO FROWS - 1
    PText FTOP + i, 54, CHR$(186), 7, 0
  NEXT
  IF FmCount > FROWS THEN
    th = FTOP + ((sel - 1) * (FROWS - 1)) \ (FmCount - 1)
    PText th, 54, CHR$(219), 7, 0
  END IF
END SUB

SUB FmDrawInfo (sel)
  FillRect 3, 56, 10, 79, " ", 7, 0
  IF FmCount = 0 THEN
    PText 4, 57, "(Empty directory)", 7, 0
  ELSE
    PText 4, 57, "Selected:", 7, 0
    PText 5, 57, FmName$(sel), 7, 0
    IF FmIsDir(sel) THEN
      PText 6, 57, "Type: Directory", 7, 0
    ELSE
      IF FmSize(sel) >= 0 THEN PText 6, 57, "Size: " + FmtSize$(FmSize(sel)) + " bytes", 7, 0
      e$ = ""
      p = INSTR(FmName$(sel), ".")
      IF p THEN e$ = MID$(FmName$(sel), p + 1)
      IF e$ = "EXE" OR e$ = "COM" OR e$ = "BAT" THEN PText 7, 57, "Type: Executable", 7, 1 ELSE PText 7, 57, "Type: File", 7, 0
    END IF
  END IF
  PText 9, 57, "Dirs:" + STR$(FmDirs) + "  Files:" + STR$(FmFiles), 7, 0
  PText 10, 57, "Total: " + FmtSize$(FmTotal) + " bytes", 7, 0
END SUB

SUB FileManager
  ErrCode = 0
  IF NOT DirExists(FmPath$) THEN FmPath$ = GetCurDir$
  CHDIR FmPath$
  ErrCode = 0
  LOCATE , , 0
  FmFrame
  FmLoad
  sel = 1: topI = 1: reload = FALSE: redraw = FALSE: selName$ = ""
  DO
    IF redraw THEN
      FmFrame
      redraw = FALSE
    END IF
    IF reload THEN
      FmLoad
      sel = 1
      IF selName$ <> "" THEN sel = FmFind(selName$)
      reload = FALSE: selName$ = ""
    END IF
    IF sel > FmCount THEN sel = FmCount
    IF sel < 1 THEN sel = 1
    IF sel < topI THEN topI = sel
    IF sel > topI + FROWS - 1 THEN topI = sel - FROWS + 1
    IF topI < 1 THEN topI = 1
    FmDrawList sel, topI
    FmDrawInfo sel
    LOCATE , , 0
    k = ReadKey
    IF FmCount > 0 THEN nm$ = FmName$(sel): full$ = PJoin$(FmPath$, nm$) ELSE nm$ = "": full$ = ""
    isD = FALSE
    IF FmCount > 0 THEN isD = FmIsDir(sel)
    SELECT CASE k
      CASE KUP: sel = sel - 1
      CASE KDN: sel = sel + 1
      CASE KPGUP: sel = sel - FROWS
      CASE KPGDN: sel = sel + FROWS
      CASE KHOME: sel = 1
      CASE KEND: sel = FmCount
      CASE KESC, KF10
        EXIT DO

      CASE KBS
        IF LEN(FmPath$) > 3 THEN
          selName$ = PLast$(FmPath$)
          FmPath$ = PParent$(FmPath$)
          CHDIR FmPath$: ErrCode = 0
          reload = TRUE
        END IF

      CASE 18
        selName$ = nm$: reload = TRUE

      CASE KENTER
        IF nm$ = ".." THEN
          selName$ = PLast$(FmPath$)
          FmPath$ = PParent$(FmPath$)
          CHDIR FmPath$: ErrCode = 0
          reload = TRUE
        ELSEIF isD THEN
          IF DirExists(full$) THEN
            FmPath$ = full$
            CHDIR FmPath$: ErrCode = 0
            reload = TRUE
          ELSE
            ShowError 76, full$
          END IF
        ELSEIF nm$ <> "" THEN
          e$ = ""
          p = INSTR(nm$, ".")
          IF p THEN e$ = MID$(nm$, p + 1)
          IF e$ = "EXE" OR e$ = "COM" OR e$ = "BAT" THEN
            IF MsgBox("Run", "Run " + nm$ + "?", 1) = 1 THEN
              COLOR 7, 0: CLS
              LOCATE 1, 1, 1
              ErrCode = 0
              SHELL full$
              IF ErrCode THEN PRINT ErrText$(ErrCode)
              PRINT
              PRINT "Press any key to return to TUI..."
              k$ = GetKey$
              LOCATE , , 0
              selName$ = nm$: reload = TRUE: redraw = TRUE
            END IF
          ELSE
            k = KF4
          END IF
        END IF

      CASE KF2
        d$ = InputBox$("Change Drive", "Drive letter (A-Z):", LEFT$(FmPath$, 1), 1)
        IF DlgOK AND d$ <> "" THEN
          d$ = UCASE$(LEFT$(d$, 1)) + ":\"
          IF DirExists(d$) THEN
            FmPath$ = d$
            CHDIR FmPath$: ErrCode = 0
            reload = TRUE
          ELSE
            ShowError 71, d$
          END IF
        END IF

      CASE KF5
        IF nm$ <> "" AND NOT isD THEN
          d$ = InputBox$("Copy", "Copy " + nm$ + " to (directory or file name):", FmPath$, 70)
          IF DlgOK AND d$ <> "" THEN
            d$ = UCASE$(d$)
            IF INSTR(d$, "\") = 0 AND INSTR(d$, ":") = 0 THEN d$ = PJoin$(FmPath$, d$)
            IF DirExists(d$) THEN d$ = PJoin$(d$, nm$)
            doIt = TRUE
            IF FileExists(d$) THEN
              IF MsgBox("Copy", d$ + " already exists.|Overwrite it?", 1) <> 1 THEN doIt = FALSE
            END IF
            IF doIt THEN
              FmMsg "Copying: " + nm$
              e = CopyFile(full$, d$)
              IF e THEN ShowError e, "Could not copy: " + d$
              selName$ = nm$: reload = TRUE
            END IF
          END IF
        ELSEIF isD THEN
          dummy = MsgBox("Copy", "Copying directories is not supported.", 0)
        END IF

      CASE KF6
        IF nm$ <> "" AND nm$ <> ".." THEN
          d$ = InputBox$("Move / Rename", "New name or target directory:", nm$, 70)
          IF DlgOK AND d$ <> "" AND UCASE$(d$) <> nm$ THEN
            d$ = UCASE$(d$)
            IF INSTR(d$, "\") = 0 AND INSTR(d$, ":") = 0 THEN d$ = PJoin$(FmPath$, d$)
            IF DirExists(d$) THEN d$ = PJoin$(d$, nm$)
            ErrCode = 0
            NAME full$ AS d$
            e = ErrCode: ErrCode = 0
            IF e = 74 AND NOT isD THEN
              ' different drive: copy + delete
              e = CopyFile(full$, d$)
              IF e = 0 THEN KILL full$: e = ErrCode: ErrCode = 0
            END IF
            IF e THEN ShowError e, "Could not move: " + nm$
            selName$ = PLast$(d$): reload = TRUE
          END IF
        END IF

      CASE KF7
        d$ = InputBox$("New Directory", "Directory name:", "", 70)
        IF DlgOK AND d$ <> "" THEN
          d$ = UCASE$(d$)
          ErrCode = 0
          MKDIR PJoin$(FmPath$, d$)
          IF ErrCode THEN ShowError ErrCode, "Could not create directory: " + d$
          ErrCode = 0
          selName$ = d$: reload = TRUE
        END IF

      CASE KF8, KDEL
        IF nm$ <> "" AND nm$ <> ".." THEN
          IF isD THEN q$ = "directory" ELSE q$ = "file"
          IF MsgBox("Delete", "Delete " + q$ + " " + nm$ + "?", 11) = 1 THEN
            ErrCode = 0
            IF isD THEN RMDIR full$ ELSE KILL full$
            IF ErrCode THEN
              IF isD THEN ShowError ErrCode, "Could not delete directory (it may not be empty)." ELSE ShowError ErrCode, "Could not delete file."
            END IF
            ErrCode = 0
            IF sel < FmCount THEN
              selName$ = FmName$(sel + 1)
            ELSEIF sel > 1 THEN
              selName$ = FmName$(sel - 1)
            END IF
            reload = TRUE
          END IF
        END IF

      CASE KF9
        d$ = InputBox$("New File", "File name:", "NEW.TXT", 70)
        IF DlgOK AND d$ <> "" THEN
          d$ = UCASE$(d$)
          f$ = PJoin$(FmPath$, d$)
          IF FileExists(f$) THEN
            dummy = MsgBox("New File", d$ + " already exists.", 10)
          ELSE
            ErrCode = 0
            h = FREEFILE
            OPEN f$ FOR OUTPUT AS #h
            IF ErrCode THEN
              ShowError ErrCode, "Could not create file."
            ELSE
              CLOSE #h
              Editor f$
              redraw = TRUE
            END IF
            ErrCode = 0
            selName$ = d$: reload = TRUE
          END IF
        END IF

      CASE 33 TO 126
        ' quick search: next item starting with this letter
        c$ = UCASE$(CHR$(k))
        FOR j = 1 TO FmCount
          i = ((sel - 1 + j) MOD FmCount) + 1
          IF LEFT$(FmName$(i), 1) = c$ THEN sel = i: EXIT FOR
        NEXT
    END SELECT

    IF k = KF4 AND nm$ <> "" AND NOT isD THEN
      IF FmSize(sel) > 60000 THEN
        dummy = MsgBox("Edit", "File is too large for the editor.", 10)
      ELSE
        Editor full$
        redraw = TRUE
        selName$ = nm$: reload = TRUE
      END IF
    END IF
  LOOP
END SUB

' ===========================================================================
'  TEXT EDITOR
' ===========================================================================

FUNCTION EdGet$ (n)
  EdGet$ = RTRIM$(EdL(n))
END FUNCTION

FUNCTION EdName$
  IF EdFile$ = "" THEN EdName$ = "UNTITLED" ELSE EdName$ = PLast$(EdFile$)
END FUNCTION

SUB EdClear
  FOR i = 1 TO EdN
    EdL(i) = ""
  NEXT
  EdN = 1: EdL(1) = ""
  EdX = 1: EdY = 1: EdTop = 1: EdLeft = 1: EdMod = FALSE: EdHiN = 0
  EdFile$ = ""
END SUB

' Expands tabs and blanks out control characters that PRINT interprets
FUNCTION EdClean$ (s$)
  t$ = s$
  DO
    p = INSTR(t$, CHR$(9))
    IF p = 0 THEN EXIT DO
    t$ = LEFT$(t$, p - 1) + SPACE$(8 - ((p - 1) MOD 8)) + MID$(t$, p + 1)
  LOOP
  FOR c = 1 TO 8
    SELECT CASE c
      CASE 1: ch$ = CHR$(7)
      CASE 2: ch$ = CHR$(11)
      CASE 3: ch$ = CHR$(12)
      CASE 4: ch$ = CHR$(13)
      CASE 5: ch$ = CHR$(28)
      CASE 6: ch$ = CHR$(29)
      CASE 7: ch$ = CHR$(30)
      CASE 8: ch$ = CHR$(31)
    END SELECT
    DO
      p = INSTR(t$, ch$)
      IF p = 0 THEN EXIT DO
      MID$(t$, p, 1) = " "
    LOOP
  NEXT
  EdClean$ = t$
END FUNCTION

SUB EdLoad (f$)
  EdClear
  EdFile$ = UCASE$(f$)
  IF NOT FileExists(f$) THEN EXIT SUB
  ErrCode = 0
  h = FREEFILE
  OPEN f$ FOR INPUT AS #h
  IF ErrCode THEN
    ShowError ErrCode, "Could not open: " + f$
    EXIT SUB
  END IF
  EdN = 0: trunc = FALSE: split = FALSE
  DO WHILE NOT EOF(h)
    LINE INPUT #h, l$
    IF ErrCode THEN EXIT DO
    DO
      p = INSTR(l$, CHR$(10))
      IF p THEN
        part$ = LEFT$(l$, p - 1): l$ = MID$(l$, p + 1)
      ELSE
        part$ = l$
      END IF
      part$ = RTRIM$(EdClean$(part$))
      DO
        IF EdN >= MAXL THEN
          trunc = TRUE
          EXIT DO
        END IF
        EdN = EdN + 1
        EdL(EdN) = LEFT$(part$, EMAXW)
        IF LEN(part$) <= EMAXW THEN EXIT DO
        part$ = MID$(part$, EMAXW + 1): split = TRUE
      LOOP
      IF trunc THEN EXIT DO
      IF p > 0 AND l$ = "" THEN EXIT DO
    LOOP WHILE p
    IF trunc THEN EXIT DO
  LOOP
  CLOSE #h
  e = ErrCode: ErrCode = 0
  l$ = "": part$ = ""
  IF EdN = 0 THEN EdN = 1: EdL(1) = ""
  IF e THEN ShowError e, "Read error: " + f$
  IF trunc THEN
    dummy = MsgBox("Warning", "File too large; only the first" + STR$(EdN) + " lines were loaded.", 10)
  END IF
  IF split THEN
    dummy = MsgBox("Warning", "Lines longer than" + STR$(EMAXW) + " characters were split.", 10)
  END IF
END SUB

FUNCTION EdSave (askName)
  EdSave = FALSE
  f$ = EdFile$
  IF askName OR f$ = "" THEN
    f$ = InputBox$("Save As", "File name:", f$, 70)
    IF NOT DlgOK OR f$ = "" THEN EXIT FUNCTION
    f$ = UCASE$(f$)
    IF f$ <> EdFile$ AND FileExists(f$) THEN
      IF MsgBox("Save", f$ + " already exists.|Overwrite it?", 1) <> 1 THEN EXIT FUNCTION
    END IF
  END IF
  ErrCode = 0
  h = FREEFILE
  OPEN f$ FOR OUTPUT AS #h
  IF ErrCode THEN
    ShowError ErrCode, "Could not save: " + f$
    EXIT FUNCTION
  END IF
  FOR i = 1 TO EdN
    PRINT #h, EdGet$(i)
    IF ErrCode THEN EXIT FOR
  NEXT
  CLOSE #h
  IF ErrCode THEN
    ShowError ErrCode, "Write error: " + f$
    ErrCode = 0
    EXIT FUNCTION
  END IF
  EdFile$ = f$: EdMod = FALSE
  EdSave = TRUE
END FUNCTION

' Asks about unsaved changes. TRUE = OK to continue
FUNCTION EdConfirm
  EdConfirm = TRUE
  IF NOT EdMod THEN EXIT FUNCTION
  r = MsgBox("Editor", EdName$ + " has been modified.|Save changes?", 2)
  IF r = 0 THEN
    EdConfirm = FALSE
  ELSEIF r = 1 THEN
    IF NOT EdSave(FALSE) THEN EdConfirm = FALSE
  END IF
END FUNCTION

FUNCTION EdInsLine (at, s$)
  IF EdN >= MAXL THEN
    BEEP
    EdInsLine = FALSE
    EXIT FUNCTION
  END IF
  EdN = EdN + 1
  FOR i = EdN TO at + 1 STEP -1
    SWAP EdL(i), EdL(i - 1)
  NEXT
  EdL(at) = s$
  EdInsLine = TRUE
END FUNCTION

SUB EdDelLine (at)
  FOR i = at TO EdN - 1
    SWAP EdL(i), EdL(i + 1)
  NEXT
  EdL(EdN) = ""
  EdN = EdN - 1
  IF EdN < 1 THEN EdN = 1: EdL(1) = ""
END SUB

SUB EdFrame
  COLOR 7, 0: CLS
  PText 2, 1, CHR$(218) + STRING$(78, 196) + CHR$(191), 7, 0
  FOR r = ETOP TO ETOP + EROWS - 1
    PText r, 1, CHR$(179), 7, 0
  NEXT
  PText ETOP + EROWS, 1, CHR$(192) + STRING$(78, 196) + CHR$(217), 7, 0
  PText 24, 1, LEFT$(" F1 Help   F2 Save     F3 Open     F4 Save As   F5 Find" + SPACE$(80), 80), 0, 7
  StatusBar " F6 Next   F7 Replace  F8 Go to    F9 New       F10 Close"
  EdFull = TRUE
END SUB

SUB EdDrawLine (n)
  r = ETOP + n - EdTop
  IF r < ETOP OR r > ETOP + EROWS - 1 THEN EXIT SUB
  IF n <= EdN THEN t$ = MID$(EdGet$(n), EdLeft, ECOLS) ELSE t$ = ""
  PText r, ELEFT, t$ + SPACE$(ECOLS - LEN(t$)), 7, 0
  IF n = EdHiY AND EdHiN > 0 THEN
    a = EdHiX - EdLeft + 1: b = a + EdHiN - 1
    IF a < 1 THEN a = 1
    IF b > ECOLS THEN b = ECOLS
    IF b >= a THEN PText r, ELEFT + a - 1, MID$(t$, a, b - a + 1), 0, 7
  END IF
END SUB

SUB EdDrawAll
  FOR i = 0 TO EROWS - 1
    EdDrawLine EdTop + i
  NEXT
END SUB

SUB EdStatus
  ' title
  t$ = " " + EdName$
  IF EdMod THEN t$ = t$ + " *"
  t$ = t$ + " "
  PText 2, 2, STRING$(78, 196), 7, 0
  PText 2, 2 + (78 - LEN(t$)) \ 2, t$, 7, 0
  ' scroll bar
  IF EdN > 1 THEN th = ETOP + ((EdY - 1) * (EROWS - 1)) \ (EdN - 1) ELSE th = ETOP
  FOR r = ETOP TO ETOP + EROWS - 1
    IF r = th THEN PText r, 80, CHR$(219), 7, 0 ELSE PText r, 80, CHR$(177), 7, 0
  NEXT
  IF EdIns THEN m$ = "INS" ELSE m$ = "OVR"
  p$ = "Ln:" + LTRIM$(STR$(EdY)) + "/" + LTRIM$(STR$(EdN)) + " Col:" + LTRIM$(STR$(EdX)) + " " + m$
  TitleBar "Text Editor", p$
  DrawClock
END SUB

FUNCTION EdFind (s$, sy, sx)
  EdFind = FALSE
  IF s$ = "" THEN EXIT FUNCTION
  u$ = UCASE$(s$)
  y = sy: x = sx
  IF y < 1 OR y > EdN THEN y = 1
  IF x < 1 THEN x = 1
  FOR cnt = 0 TO EdN
    p = INSTR(x, UCASE$(EdGet$(y)), u$)
    IF p THEN
      EdY = y: EdX = p
      EdHiY = y: EdHiX = p: EdHiN = LEN(s$)
      EdFind = TRUE
      EdFull = TRUE
      EXIT FUNCTION
    END IF
    y = y + 1: x = 1
    IF y > EdN THEN y = 1
  NEXT
END FUNCTION

SUB EdReplace
  f$ = InputBox$("Replace", "Find what:", FindS$, 60)
  IF NOT DlgOK OR f$ = "" THEN EXIT SUB
  FindS$ = f$
  r$ = InputBox$("Replace", "Replace with:", "", 60)
  IF NOT DlgOK THEN EXIT SUB
  uf$ = UCASE$(f$): cnt = 0
  FOR i = 1 TO EdN
    p = INSTR(UCASE$(EdGet$(i)), uf$)
    DO WHILE p
      t$ = EdGet$(i)
      t$ = LEFT$(t$, p - 1) + r$ + MID$(t$, p + LEN(f$))
      IF LEN(t$) > EMAXW THEN EXIT DO
      EdL(i) = t$
      cnt = cnt + 1
      st = p + LEN(r$)
      IF st > LEN(EdGet$(i)) THEN EXIT DO
      p = INSTR(st, UCASE$(EdGet$(i)), uf$)
    LOOP
  NEXT
  IF cnt THEN EdMod = TRUE: EdFull = TRUE
  IF EdX > LEN(EdGet$(EdY)) + 1 THEN EdX = LEN(EdGet$(EdY)) + 1
  dummy = MsgBox("Replace", LTRIM$(STR$(cnt)) + " occurrence(s) replaced.", 0)
END SUB

' Editor commands (function keys). Returns TRUE when the editor should close
FUNCTION EdCommand (code)
  EdCommand = FALSE
  SELECT CASE code
    CASE 101
      IF EdConfirm THEN
        EdClear
        EdFull = TRUE
      END IF
    CASE 102
      IF EdConfirm THEN
        f$ = InputBox$("Open File", "File to open:", "", 70)
        IF DlgOK AND f$ <> "" THEN
          IF NOT FileExists(f$) THEN
            IF MsgBox("Open File", UCASE$(f$) + " not found.|Create it as a new file?", 1) = 1 THEN
              EdLoad f$
            END IF
          ELSE
            EdLoad f$
          END IF
          EdFull = TRUE
        END IF
      END IF
    CASE 103
      dummy = EdSave(FALSE)
    CASE 104
      dummy = EdSave(TRUE)
    CASE 106
      IF EdConfirm THEN EdCommand = TRUE
    CASE 201
      Clip$ = EdGet$(EdY): ClipOK = TRUE
      EdDelLine EdY
      IF EdY > EdN THEN EdY = EdN
      EdX = 1: EdMod = TRUE: EdFull = TRUE
    CASE 202
      Clip$ = EdGet$(EdY): ClipOK = TRUE
    CASE 203
      IF ClipOK THEN
        IF EdInsLine(EdY, Clip$) THEN
          EdY = EdY + 1: EdX = 1: EdMod = TRUE: EdFull = TRUE
        END IF
      END IF
    CASE 204
      EdDelLine EdY
      IF EdY > EdN THEN EdY = EdN
      EdX = 1: EdMod = TRUE: EdFull = TRUE
    CASE 206
      f$ = InputBox$("Find", "Find what:", FindS$, 60)
      IF DlgOK AND f$ <> "" THEN
        FindS$ = f$
        IF NOT EdFind(FindS$, EdY, EdX) THEN dummy = MsgBox("Find", "'" + FindS$ + "' not found.", 0)
      END IF
    CASE 207
      IF FindS$ = "" THEN
        dummy = EdCommand(206)
      ELSEIF NOT EdFind(FindS$, EdY, EdX + 1) THEN
        dummy = MsgBox("Find", "'" + FindS$ + "' not found.", 0)
      END IF
    CASE 208
      EdReplace
    CASE 209
      f$ = InputBox$("Go to Line", "Line number (1-" + LTRIM$(STR$(EdN)) + "):", LTRIM$(STR$(EdY)), 5)
      IF DlgOK AND f$ <> "" THEN
        n = VAL(f$)
        IF n < 1 THEN n = 1
        IF n > EdN THEN n = EdN
        EdY = n: EdX = 1
      END IF
    CASE 301
      t$ = "Arrows, Home, End, PgUp, PgDn .. Move cursor|"
      t$ = t$ + "Ctrl+Left/Right ............... Word left/right|"
      t$ = t$ + "Ctrl+Home/End ................. Start/end of file|"
      t$ = t$ + "Ins ........................... Insert/Overwrite|"
      t$ = t$ + "Ctrl+X Cut line  Ctrl+K Copy line  Ctrl+V Paste|"
      t$ = t$ + "Ctrl+Y Delete line||"
      t$ = t$ + "F1 Help      F2 Save       F3 Open|"
      t$ = t$ + "F4 Save As   F5 Find       F6 Find next|"
      t$ = t$ + "F7 Replace   F8 Go to line F9 New|"
      t$ = t$ + "F10 / Esc .................... Close"
      dummy = MsgBox("Editor Keys", t$, 100)
  END SELECT
END FUNCTION

SUB Editor (f$)
  ErrCode = 0
  REDIM EdL(1 TO MAXL) AS STRING * 100
  IF ErrCode THEN
    ShowError ErrCode, "Could not allocate memory for the editor."
    ErrCode = 0
    EXIT SUB
  END IF
  EdN = 0
  EdClear
  IF f$ <> "" THEN EdLoad f$
  EdFrame
  DO
    ' keep the cursor inside the visible area
    IF EdY < 1 THEN EdY = 1
    IF EdY > EdN THEN EdY = EdN
    IF EdX < 1 THEN EdX = 1
    IF EdY < EdTop THEN EdTop = EdY: EdFull = TRUE
    IF EdY > EdTop + EROWS - 1 THEN EdTop = EdY - EROWS + 1: EdFull = TRUE
    IF EdX < EdLeft THEN EdLeft = EdX: EdFull = TRUE
    IF EdX > EdLeft + ECOLS - 1 THEN EdLeft = EdX - ECOLS + 10: EdFull = TRUE
    IF EdFull THEN
      EdDrawAll
      EdFull = FALSE
    ELSE
      EdDrawLine EdY
    END IF
    EdStatus
    IF EdIns THEN LOCATE ETOP + EdY - EdTop, ELEFT + EdX - EdLeft, 1, 6, 7 ELSE LOCATE ETOP + EdY - EdTop, ELEFT + EdX - EdLeft, 1, 0, 7

    k = ReadKey
    IF EdHiN THEN
      EdHiN = 0: EdFull = TRUE
    END IF
    oy = EdY
    l$ = EdGet$(EdY): ln = LEN(l$)
    code = 0
    SELECT CASE k
      CASE 32 TO 126, 128 TO 255
        IF EdX > ln + 1 THEN l$ = l$ + SPACE$(EdX - ln - 1): ln = LEN(l$)
        IF EdIns OR EdX > ln THEN
          IF ln < EMAXW AND EdX <= EMAXW THEN
            EdL(EdY) = LEFT$(l$, EdX - 1) + CHR$(k) + MID$(l$, EdX)
            EdX = EdX + 1: EdMod = TRUE
          ELSE
            BEEP
          END IF
        ELSE
          MID$(l$, EdX, 1) = CHR$(k)
          EdL(EdY) = l$
          EdX = EdX + 1: EdMod = TRUE
        END IF

      CASE KTAB
        n = 4 - ((EdX - 1) MOD 4)
        IF EdIns AND ln + n <= EMAXW THEN
          IF EdX > ln + 1 THEN l$ = l$ + SPACE$(EdX - ln - 1)
          EdL(EdY) = LEFT$(l$, EdX - 1) + SPACE$(n) + MID$(l$, EdX)
          EdMod = TRUE
        END IF
        EdX = EdX + n

      CASE KENTER
        IF EdX > ln + 1 THEN EdX = ln + 1
        lf$ = LEFT$(l$, EdX - 1): rt$ = MID$(l$, EdX)
        ind = LEN(lf$) - LEN(LTRIM$(lf$))
        IF LTRIM$(lf$) = "" THEN ind = 0
        IF EdInsLine(EdY + 1, SPACE$(ind) + LTRIM$(rt$)) THEN
          EdL(EdY) = lf$
          EdY = EdY + 1: EdX = ind + 1
          EdMod = TRUE: EdFull = TRUE
        END IF

      CASE KBS
        IF EdX > ln + 1 THEN
          EdX = EdX - 1
        ELSEIF EdX > 1 THEN
          EdL(EdY) = LEFT$(l$, EdX - 2) + MID$(l$, EdX)
          EdX = EdX - 1: EdMod = TRUE
        ELSEIF EdY > 1 AND LEN(EdGet$(EdY - 1)) + ln > EMAXW THEN
          BEEP
        ELSEIF EdY > 1 THEN
          EdX = LEN(EdGet$(EdY - 1)) + 1
          EdL(EdY - 1) = EdGet$(EdY - 1) + l$
          EdDelLine EdY
          EdY = EdY - 1: EdMod = TRUE: EdFull = TRUE
        END IF

      CASE KDEL
        IF EdX <= ln THEN
          EdL(EdY) = LEFT$(l$, EdX - 1) + MID$(l$, EdX + 1)
          EdMod = TRUE
        ELSEIF EdY < EdN AND EdX - 1 + LEN(EdGet$(EdY + 1)) > EMAXW THEN
          BEEP
        ELSEIF EdY < EdN THEN
          IF EdX > ln + 1 THEN l$ = l$ + SPACE$(EdX - ln - 1)
          EdL(EdY) = l$ + EdGet$(EdY + 1)
          EdDelLine EdY + 1
          EdMod = TRUE: EdFull = TRUE
        END IF

      CASE KUP: EdY = EdY - 1
      CASE KDN: EdY = EdY + 1
      CASE KLT
        IF EdX > 1 THEN
          EdX = EdX - 1
        ELSEIF EdY > 1 THEN
          EdY = EdY - 1: EdX = LEN(EdGet$(EdY)) + 1
        END IF
      CASE KRT
        IF EdX <= ln THEN
          EdX = EdX + 1
        ELSEIF EdY < EdN THEN
          EdY = EdY + 1: EdX = 1
        END IF
      CASE KHOME
        ind = ln - LEN(LTRIM$(l$)) + 1
        IF EdX = ind OR ind > ln THEN EdX = 1 ELSE EdX = ind
      CASE KEND: EdX = ln + 1
      CASE KPGUP
        EdY = EdY - EROWS: EdTop = EdTop - EROWS
        IF EdTop < 1 THEN EdTop = 1
        EdFull = TRUE
      CASE KPGDN
        EdY = EdY + EROWS
        IF EdTop + EROWS <= EdN THEN EdTop = EdTop + EROWS
        EdFull = TRUE
      CASE KCHOME: EdY = 1: EdX = 1
      CASE KCEND: EdY = EdN: EdX = LEN(EdGet$(EdN)) + 1
      CASE KCRT
        IF EdX > ln THEN
          IF EdY < EdN THEN EdY = EdY + 1: EdX = 1
        ELSE
          DO WHILE EdX <= ln
            IF MID$(l$, EdX, 1) = " " THEN EXIT DO
            EdX = EdX + 1
          LOOP
          DO WHILE EdX <= ln
            IF MID$(l$, EdX, 1) <> " " THEN EXIT DO
            EdX = EdX + 1
          LOOP
        END IF
      CASE KCLT
        IF EdX > ln + 1 THEN EdX = ln + 1
        IF EdX = 1 THEN
          IF EdY > 1 THEN EdY = EdY - 1: EdX = LEN(EdGet$(EdY)) + 1
        ELSE
          EdX = EdX - 1
          DO WHILE EdX > 1
            IF MID$(l$, EdX, 1) <> " " THEN EXIT DO
            EdX = EdX - 1
          LOOP
          DO WHILE EdX > 1
            IF MID$(l$, EdX - 1, 1) = " " THEN EXIT DO
            EdX = EdX - 1
          LOOP
        END IF
      CASE KINS: EdIns = NOT EdIns

      CASE KF1: code = 301
      CASE KF2: code = 103
      CASE KF3: code = 102
      CASE KF4: code = 104
      CASE KF5: code = 206
      CASE KF6: code = 207
      CASE KF7: code = 208
      CASE KF8: code = 209
      CASE KF9: code = 101
      CASE KF10, KESC: code = 106
      CASE 24: code = 201
      CASE 11: code = 202
      CASE 22: code = 203
      CASE 25: code = 204
    END SELECT

    IF code THEN
      LOCATE , , 0
      IF EdCommand(code) THEN EXIT DO
    END IF
    ' if the line changed, redraw the previous line
    IF oy <> EdY AND NOT EdFull THEN EdDrawLine oy
    ' keep the cursor column valid
    IF EdY >= 1 AND EdY <= EdN THEN
      IF EdX < 1 THEN EdX = 1
      ln = LEN(EdGet$(EdY))
    END IF
  LOOP
  EdN = 0
  ERASE EdL
  REDIM EdL(1 TO 1) AS STRING * 100
  LOCATE , , 0
END SUB

' ===========================================================================
'  CALCULATOR
' ===========================================================================

SUB CalcDraw (r1, c1, fk)
  ' history
  FOR i = 1 TO 3
    t$ = RIGHT$(CalcHist$(i), 33)
    PText r1 + i, c1 + 3, RIGHT$(SPACE$(33) + t$, 33), 7, 0
  NEXT
  ' expression and result
  t$ = RIGHT$(CalcExpr$, 32)
  PText r1 + 5, c1 + 3, " " + t$ + SPACE$(32 - LEN(t$)), 7, 0
  t$ = RIGHT$("= " + CalcRes$, 32)
  PText r1 + 6, c1 + 3, RIGHT$(SPACE$(33) + t$ + " ", 33), 7, 0
  ' keypad
  FOR i = 1 TO 25
    rr = r1 + 8 + ((i - 1) \ 5) * 2
    cc = c1 + 3 + ((i - 1) MOD 5) * 7
    lb$ = CalcLab$(i)
    t$ = LEFT$(SPACE$((5 - LEN(lb$) + 1) \ 2) + lb$ + SPACE$(5), 5)
    IF i = fk THEN fg = 0: bg = 7 ELSE fg = 7: bg = 0
    PText rr, cc, t$, fg, bg
  NEXT
  t$ = RIGHT$(CalcExpr$, 32)
  LOCATE r1 + 5, c1 + 4 + LEN(t$), 1, 6, 7
END SUB

SUB CalcPress (lab$)
  SELECT CASE lab$
    CASE "C"
      CalcExpr$ = "": CalcRes$ = "0"
    CASE "<-"
      IF LEN(CalcExpr$) THEN CalcExpr$ = LEFT$(CalcExpr$, LEN(CalcExpr$) - 1)
    CASE "="
      IF CalcExpr$ <> "" THEN
        v# = EvalExpr#(CalcExpr$)
        SELECT CASE ExErr
          CASE 0
            AnsV = v#
            CalcRes$ = FmtNum$(v#)
            CalcHist$(1) = CalcHist$(2): CalcHist$(2) = CalcHist$(3)
            CalcHist$(3) = CalcExpr$ + " = " + CalcRes$
            CalcExpr$ = ""
          CASE 1: CalcRes$ = "Syntax error"
          CASE 3: CalcRes$ = "Division by zero"
          CASE 4: CalcRes$ = "Unknown name"
          CASE 5: CalcRes$ = "Nested too deeply"
          CASE ELSE: CalcRes$ = "Math error"
        END SELECT
      END IF
    CASE ELSE
      t$ = lab$
      IF t$ = "SQR" THEN t$ = "SQR("
      IF CalcExpr$ = "" AND INSTR("+*/^%", t$) > 0 AND LEN(t$) = 1 THEN CalcExpr$ = "ANS"
      IF LEN(CalcExpr$) + LEN(t$) <= 80 THEN CalcExpr$ = CalcExpr$ + t$
  END SELECT
END SUB

SUB Calculator
  r1 = 3: c1 = 21: r2 = 22: c2 = 59
  TitleBar "Calculator", ""
  StatusBar " Enter Calculate  Space Press key  Arrows Move  Del Clear  F10 Close"
  OpenWin r1, c1, r2, c2, 7, 0, "Calculator"
  PText r1 + 4, c1 + 2, CHR$(218) + STRING$(33, 196) + CHR$(191), 7, 0
  PText r1 + 5, c1 + 2, CHR$(179), 7, 0: PText r1 + 5, c1 + 36, CHR$(179), 7, 0
  PText r1 + 6, c1 + 2, CHR$(179), 7, 0: PText r1 + 6, c1 + 36, CHR$(179), 7, 0
  PText r1 + 7, c1 + 2, CHR$(192) + STRING$(33, 196) + CHR$(217), 7, 0
  PText r1 + 18, c1 + 2, "SIN COS TAN ATN LOG EXP ABS INT SQR", 7, 0
  fk = 25
  DO
    CalcDraw r1, c1, fk
    k = ReadKey
    SELECT CASE k
      CASE KESC, KF10: EXIT DO
      CASE KENTER: CalcPress "=": fk = 25
      CASE KBS: CalcPress "<-": fk = 10
      CASE KDEL: CalcPress "C": fk = 5
      CASE KUP: fk = fk - 5: IF fk < 1 THEN fk = fk + 25
      CASE KDN: fk = fk + 5: IF fk > 25 THEN fk = fk - 25
      CASE KLT: fk = fk - 1: IF fk < 1 THEN fk = 25
      CASE KRT: fk = fk + 1: IF fk > 25 THEN fk = 1
      CASE 32: CalcPress CalcLab$(fk)
      CASE 33 TO 126
        c$ = UCASE$(CHR$(k))
        IF c$ = "," THEN c$ = "."
        IF c$ = "=" THEN
          CalcPress "=": fk = 25
        ELSEIF INSTR("0123456789.+-*/^%()ABCDEFGHIJKLMNOPQRSTUVWXYZ", c$) THEN
          CalcPress c$
          FOR i = 1 TO 25
            IF CalcLab$(i) = c$ THEN fk = i
          NEXT
        END IF
    END SELECT
  LOOP
  LOCATE , , 0
  CloseWin
  MainBars
END SUB

' --- Expression evaluator (recursive descent) ---
' Grammar: sum     = product {(+|-) product}
'          product = unary {(*|/) unary}
'          unary   = (+|-) unary | power
'          power   = postfix [^ unary]
'          postfix = atom {%}
'          atom    = number | ( sum ) | PI | ANS | function ( sum )

FUNCTION EvalExpr# (s$)
  Ex$ = ""
  FOR i = 1 TO LEN(s$)
    c$ = MID$(s$, i, 1)
    IF c$ <> " " THEN Ex$ = Ex$ + UCASE$(c$)
  NEXT
  XPos = 1: ExErr = 0: ErrCode = 0: ExDepth = 0
  v# = ParseSum#
  IF ExErr = 0 AND XPos <= LEN(Ex$) THEN ExErr = 1
  IF ExErr = 0 AND ErrCode <> 0 THEN
    IF ErrCode = 11 THEN ExErr = 3 ELSE ExErr = 2
  END IF
  ErrCode = 0
  EvalExpr# = v#
END FUNCTION

FUNCTION ExPeek$
  ExPeek$ = MID$(Ex$, XPos, 1)
END FUNCTION

FUNCTION ParseSum#
  v# = ParseProd#
  DO WHILE ExErr = 0
    c$ = ExPeek$
    IF c$ = "+" THEN
      XPos = XPos + 1: v# = v# + ParseProd#
    ELSEIF c$ = "-" THEN
      XPos = XPos + 1: v# = v# - ParseProd#
    ELSE
      EXIT DO
    END IF
  LOOP
  ParseSum# = v#
END FUNCTION

FUNCTION ParseProd#
  v# = ParseUnary#
  DO WHILE ExErr = 0
    c$ = ExPeek$
    IF c$ = "*" THEN
      XPos = XPos + 1: v# = v# * ParseUnary#
    ELSEIF c$ = "/" THEN
      XPos = XPos + 1: d# = ParseUnary#
      IF d# = 0 THEN
        IF ExErr = 0 THEN ExErr = 3
      ELSE
        v# = v# / d#
      END IF
    ELSE
      EXIT DO
    END IF
  LOOP
  ParseProd# = v#
END FUNCTION

FUNCTION ParseUnary#
  ParseUnary# = 0
  ExDepth = ExDepth + 1
  IF ExDepth > 16 THEN
    ExErr = 5
    EXIT FUNCTION
  END IF
  c$ = ExPeek$
  IF c$ = "-" THEN
    XPos = XPos + 1: ParseUnary# = -ParseUnary#
  ELSEIF c$ = "+" THEN
    XPos = XPos + 1: ParseUnary# = ParseUnary#
  ELSE
    ParseUnary# = ParsePow#
  END IF
  ExDepth = ExDepth - 1
END FUNCTION

FUNCTION ParsePow#
  b# = ParsePost#
  IF ExErr = 0 AND ExPeek$ = "^" THEN
    XPos = XPos + 1
    e# = ParseUnary#
    IF ExErr = 0 THEN b# = b# ^ e#
  END IF
  ParsePow# = b#
END FUNCTION

FUNCTION ParsePost#
  v# = ParseAtom#
  DO WHILE ExErr = 0 AND ExPeek$ = "%"
    XPos = XPos + 1: v# = v# / 100
  LOOP
  ParsePost# = v#
END FUNCTION

FUNCTION ParseAtom#
  ParseAtom# = 0
  IF ExErr THEN EXIT FUNCTION
  c$ = ExPeek$
  IF c$ = "" THEN ExErr = 1: EXIT FUNCTION

  IF c$ = "(" THEN
    XPos = XPos + 1
    v# = ParseSum#
    IF ExPeek$ = ")" THEN
      XPos = XPos + 1
    ELSEIF ExErr = 0 THEN
      ExErr = 1
    END IF
    ParseAtom# = v#
    EXIT FUNCTION
  END IF

  IF (c$ >= "0" AND c$ <= "9") OR c$ = "." THEN
    st = XPos: hasE = FALSE
    DO WHILE XPos <= LEN(Ex$)
      c$ = ExPeek$
      IF (c$ >= "0" AND c$ <= "9") OR c$ = "." THEN
        XPos = XPos + 1
      ELSEIF c$ = "E" AND NOT hasE THEN
        n$ = MID$(Ex$, XPos + 1, 1): sk = 1
        IF n$ = "+" OR n$ = "-" THEN n$ = MID$(Ex$, XPos + 2, 1): sk = 2
        IF n$ >= "0" AND n$ <= "9" AND n$ <> "" THEN
          XPos = XPos + sk: hasE = TRUE
        ELSE
          EXIT DO
        END IF
      ELSE
        EXIT DO
      END IF
    LOOP
    ParseAtom# = VAL(MID$(Ex$, st, XPos - st))
    EXIT FUNCTION
  END IF

  IF c$ >= "A" AND c$ <= "Z" THEN
    id$ = ""
    DO WHILE XPos <= LEN(Ex$)
      c$ = ExPeek$
      IF c$ < "A" OR c$ > "Z" THEN EXIT DO
      id$ = id$ + c$: XPos = XPos + 1
    LOOP
    IF id$ = "PI" THEN ParseAtom# = 3.141592653589793#: EXIT FUNCTION
    IF id$ = "ANS" THEN ParseAtom# = AnsV: EXIT FUNCTION
    IF ExPeek$ <> "(" THEN ExErr = 4: EXIT FUNCTION
    XPos = XPos + 1
    a# = ParseSum#
    IF ExErr THEN EXIT FUNCTION
    IF ExPeek$ <> ")" THEN ExErr = 1: EXIT FUNCTION
    XPos = XPos + 1
    SELECT CASE id$
      CASE "SQR", "SQRT": v# = SQR(a#)
      CASE "SIN": v# = SIN(a#)
      CASE "COS": v# = COS(a#)
      CASE "TAN": v# = TAN(a#)
      CASE "ATN": v# = ATN(a#)
      CASE "LOG", "LN": v# = LOG(a#)
      CASE "EXP": v# = EXP(a#)
      CASE "ABS": v# = ABS(a#)
      CASE "INT": v# = INT(a#)
      CASE ELSE: ExErr = 4
    END SELECT
    ParseAtom# = v#
    EXIT FUNCTION
  END IF
  ExErr = 1
END FUNCTION

FUNCTION FmtNum$ (v#)
  s$ = LTRIM$(STR$(v#))
  p = INSTR(s$, "D")
  IF p THEN MID$(s$, p, 1) = "E"
  IF LEFT$(s$, 1) = "." THEN s$ = "0" + s$
  IF LEFT$(s$, 2) = "-." THEN s$ = "-0" + MID$(s$, 2)
  FmtNum$ = s$
END FUNCTION
