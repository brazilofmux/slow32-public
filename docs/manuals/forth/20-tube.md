# The Tube

The tube is SLOW-32's graphics service (docs/TUBE.md): the emulator
takes pictures from a program and hands them to a viewer, `s32-crt`
in a terminal or `s32-crt-mac` in a window, and the viewer hands back
the keys pressed on it.  It has three modes; Forth speaks the first,
`vec`, a vector display like an arcade's of 1979, where a picture is
a list of lines the beam draws.

Nothing here is the standard's.  The kernel has the service's words,
and `forth/tube.fth` the drawing words over them, in a word list of
their own.

## The service

| Word | Stack | |
|---|---|---|
| `TUBE-INIT` | ( -- ior ) | ask for the service; 0 if granted |
| `TUBE-OPEN` | ( mode -- ior ) | open a mode, 1 for `vec` |
| `TUBE-CLOSE` | ( -- ior ) | close it |
| `TUBE-PRESENT` | ( addr u gen -- ior ) | show a display list of u cells |
| `TUBE-INFO` | ( -- u ) | the modes there are, and whether a viewer is attached |
| `TUBE-STATUS` | ( -- u ) | frames shown, in the low 24 bits; bit 31 a viewer attached |
| `TUBE-KEYS` | ( addr u -- n ) | up to u bytes of key events from the viewer, n events |

A program does not need a viewer: with none attached the mode opens
and pictures are taken all the same.  Run with `S32_TUBE_DUMP=dir`,
the emulator writes a hash of each picture there, and with
`S32_TUBE_DUMP_FULL=1` the picture itself as text, which is how a
program that draws is tested.

## Drawing

```
S" tube.fth" INCLUDED      \ from the forth directory, or the image's
TUBE-ON .                  \ -1: the service and vec are open
ALSO TUBE                  \ the drawing words
```

`TUBE-ON` ( -- flag ) asks for the service and opens `vec`, and if it
cannot says so and gives false; `TUBE-OFF` closes it.  `TUBE` puts
the drawing words first in the search order, in place of the first
word list there, as `FORTH` does; they are kept apart because `MOVE`
among them means the beam, not `MOVE` of chapter 5.

The screen is 4096 by 4096, its origin at the lower left, y going up.

| Word | Stack | |
|---|---|---|
| `WIPE` | ( -- ) | start a new list |
| `MOVE` | ( x y -- ) | the beam to x y, drawing nothing |
| `DRAW` | ( x y -- ) | a line from where the beam is to x y |
| `POINT` | ( x y -- ) | a dot at x y |
| `INTEN` | ( u -- ) | the brightness of what follows, 0 to 255 |
| `COLOR` | ( rgb -- ) | its colour, $RRGGBB |
| `PRESENT` | ( -- ) | show the list, and start a new one |

```{.forth}
: BOX ( x y size -- )
  {: x y s :}  x y MOVE  x s + y DRAW  x s + y s + DRAW
  x y s + DRAW  x y DRAW ;
: BOXES ( -- )  WIPE 255 INTEN
  10 0 DO  I 300 * 200 +  I 300 * 200 +  250 BOX  LOOP  PRESENT ;
BOXES
```

A list holds 65,536 cells, the service's limit, one for each `MOVE`,
`DRAW`, `POINT`, `INTEN` or `COLOR`, and one for the end `PRESENT`
puts on it.  A picture with more is drawn as far as the list goes.

## Keys

`GLASS-KEY` ( -- code | 0 ) gives the next key pressed on the viewer,
or 0 if there is none; it does not wait.  Letters and other printable
characters are their own codes, `ESC` 27 and `ENTER` 13, and the
arrows from 256: up 256, down 257, left 258, right 259.  The viewer's
keys are not the terminal's: `KEY` still reads the terminal.

## A ship

`forth/ship.fth` flies a ship on the screen from the viewer's arrow
keys, made of words small enough to change while it flies:

```
cat prelude.fth tube.fth ship.fth - |
  ../tools/emulator/slow32-fast kernel.s32x
FLY
```

and, in another terminal, `s32-crt`.  `ESC` on the viewer gives the
terminal back with the ship where it was; redefine its picture and
fly on:

```
:NONAME 3 0 DO HDG @ 21 I * + 63 AND SHAPE LOOP ; IS SHIP
FLY
```

forthc compiles the same ship (`forthc/demo`), and its pictures are
the kernel's, hash for hash; `forthc/tests/run-tube-frames.sh` holds
them to it.
