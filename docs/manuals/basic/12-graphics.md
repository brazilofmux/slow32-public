# Graphics and sound {#graphics}

In a graphics mode the screen is a grid of dots, or pixels, and a program
draws points, lines, circles and filled areas on it.

The picture is drawn on the tube, SLOW-32's own display.  The emulator
writes the tube's port in the file `tube.port`, in the directory it is
started in, and a viewer started there shows the picture: `s32-crt` in a
terminal, or `s32-crt-mac` in a window.  While a viewer is attached,
`INKEY$` also reads its keys.

```
slow32-fast sbasic.s32x picture.bas
```

A program runs the same with no viewer: it can draw, and read back what it
drew with `POINT`, as this chapter's examples do.  Where there is no tube,
as on QEMU or with the emulator's `--deny tube`, `SCREEN` says once that
graphics are unavailable, and the drawing statements do nothing.

Text that is printed is drawn in the picture (section \ref{graphics-text}), and
also goes to standard output, as in text mode.  So `INPUT`, whose answer is
typed at the terminal, shows its question in both places.

## The modes: SCREEN {#screen-modes}

```
SCREEN [mode] [, [burst] [, [active] [, visible]]]
```

| mode | pixels | colors | pages | text |
|---|---|---|---|---|
| 0 | none, text | 16 | 8 | 80 or 40 by 25, 43 or 50 |
| 1 | 320 by 200 | 4 | 1 | 40 by 25 |
| 2 | 640 by 200 | 2 | 1 | 80 by 25 |
| 7 | 320 by 200 | 16 | 8 | 40 by 25 |
| 8 | 640 by 200 | 16 | 4 | 80 by 25 |
| 9 | 640 by 350 | 16 of 64 | 2 | 80 by 25 or 43 |
| 11 | 640 by 480 | 2 of 262144 | 1 | 80 by 30 or 60 |
| 12 | 640 by 480 | 16 of 262144 | 1 | 80 by 30 or 60 |
| 13 | 320 by 200 | 256 of 262144 | 1 | 40 by 25 |

Modes 3, 4 and 10 need a Hercules, an Olivetti or a monochrome display.
Here, as every number not in the table, they are error 5, `Illegal
function call`.

A change of mode clears the screen and takes back every setting of this
chapter.  `SCREEN` with the mode already in force clears nothing.
*burst* is accepted and has no effect in a graphics mode.  *active* and
*visible* are for pages (section \ref{graphics-pages}).

`SCREEN 0` goes back to text.  It keeps the columns of the mode it leaves,
so a program that comes from mode 1, 7 or 13 follows it with `WIDTH 80`.

Drawing in text mode is error 5.

## Coordinates {#coordinates}

A pixel is named by its column *x* and its row *y*, both from 0, with
(0, 0) at the top left.  A value with a fraction is rounded, a half to the
even number.  What falls outside the screen is not drawn, and is no error.

The **last point** is the one a drawing statement named last, or the middle
of the screen at first.  With `STEP` before it, a pair of coordinates
counts from the last point: `STEP(10, 0)` is ten pixels to its right.

A pixel's coordinates are kept in 16 bits, so one beyond 32767 comes round
to a negative one.

## PSET and PRESET {#pset}

```
PSET [STEP](x, y) [, color]
PRESET [STEP](x, y) [, color]
```

Both set one pixel.  Without *color*, `PSET` uses the foreground color and
`PRESET` the background, 0.

`POINT(x, y)` is the color of a pixel, or -1 for one outside the screen.

```{.basic .run}
SCREEN 7
PSET (100, 50)
PSET STEP(1, 1), 4
PSET STEP(1, 1), 2
PRESET (100, 50)
a = POINT(100, 50): b = POINT(101, 51): c = POINT(102, 52)
d = POINT(-1, 0)
SCREEN 0: WIDTH 80
PRINT a; b; c; d
```

```{.output}
 0  4  2 -1 
```

### Colors {#colors}

A *color* is an attribute, a number from 0 to the mode's last.  What each
looks like is the palette's matter (section \ref{palette}).  These are the
sixteen that modes 7, 8, 9, 12 and 13 begin with:

| | | | |
|---|---|---|---|
| 0 black | 4 red | 8 gray | 12 light red |
| 1 blue | 5 magenta | 9 light blue | 13 light magenta |
| 2 green | 6 brown | 10 light green | 14 yellow |
| 3 cyan | 7 white | 11 light cyan | 15 bright white |

In mode 13, 16 to 31 are grays from black to white, and 32 to 247 are the
hues, from blue by way of red and green, at three brightnesses.

Only the low byte of a color counts, and one past the mode's last is the
last.

## Text in the picture {#graphics-text}

`PRINT`, `WRITE` and what `INPUT` echoes draw characters, 8 pixels wide, at
the cursor, which `LOCATE` moves as in text mode (section \ref{screen-modes}
has the rows and columns).  The characters are in the foreground color,
each on a block of color 0 that covers what was there.

| mode | height in pixels |
|---|---|
| 1, 2, 7, 8, 13 | 8 |
| 9 | 14, or 8 after `WIDTH 80, 43` |
| 11, 12 | 16, or 8 after `WIDTH 80, 60` |

A new line at the bottom of the text scrolls the rows of `VIEW PRINT`, and
the picture in them.  A semicolon at the end of the last `PRINT` avoids it.
Text is not bound by `VIEW` and `WINDOW`, and does not move the last point.

```{.basic .run}
SCREEN 12
COLOR 14
LOCATE 3, 5: PRINT "Sales"
LINE (28, 30)-(76, 49), 4, B            ' a box round it
a$ = CHR$(SCREEN(3, 5)): a = POINT(33, 34): b = POINT(28, 40)
SCREEN 0
PRINT a$; a; b
```

```{.output}
Sales
S 14  4 
```

The first line of the output is the text itself, on its way to standard
output.

`SCREEN(row, column)` finds which character the pixels of a place are, a
space if they are none.  It sees the shape alone, so a solid block reads
as 219; and `SCREEN(row, column, 1)` is 0.

`WIDTH` changes the mode when the mode does not have the size it asks for.
`WIDTH 80` in modes 1 and 7 goes to 2 and 8, and `WIDTH 40` in 2 to 1 and in 8
and 9 to 7.  A number of rows that only text has goes back to text, such as
`WIDTH , 43` in any mode but 9.

## LINE {#line}

```
LINE [[STEP](x1, y1)]-[STEP](x2, y2)
     [, [color] [, [B | BF] [, style]]]
```

`LINE` draws a line from the first point to the second, or with `B` the box
of which they are two corners, or with `BF` a filled box.  Without a first
point it starts from the last point, so a row of such lines draws a path.
A `STEP` in the second point counts from the first.

*style* is a number whose 16 bits are the line's pixels, the highest first
and then over again: 1 is drawn, 0 is left.  `&HFF00` is a dashed line,
`&HAAAA` a dotted one.  It has no effect with `BF`.

```{.basic .run}
SCREEN 7
LINE (10, 10)-(50, 30), 2, B
LINE (12, 12)-(48, 28), 4, BF
LINE (10, 40)-(41, 40), 15, , &HF0F0
LINE (60, 60)-(70, 60): LINE -(70, 70): LINE -(60, 60)
t$ = ""
FOR x = 10 TO 41
    IF POINT(x, 40) THEN t$ = t$ + "#" ELSE t$ = t$ + "."
NEXT
a = POINT(10, 20): b = POINT(11, 20): c = POINT(12, 20)
d = POINT(65, 65)
SCREEN 0: WIDTH 80
PRINT t$
PRINT a; b; c; d
```

```{.output}
####....####....####....####....
 2  0  4  15 
```

## CIRCLE {#circle}

```
CIRCLE [STEP](x, y), radius [, [color] [, [start] [, [end] [, aspect]]]]
```

`CIRCLE` draws a circle round a center.  *radius* is in pixels across, 0 to
32767.

*start* and *end* make it an arc.  They are angles in radians, from
$-2\pi$ to $2\pi$, counted counterclockwise from the right, and the arc goes
counterclockwise from *start* to *end*.  Without *start* it is 0, without
*end* $2\pi$.  A negative angle is taken as positive, and that end is joined
to the center with a line.  -0 is 0, so a slice that begins at 0 needs a
small negative number such as -.0001, or $-2\pi$.

*aspect* is the height of the ellipse over its width, in pixels.  Over 1,
*radius* is the height's and the width is smaller.  Without it, the circle
is round on a screen four wide and three high: 5/6 in modes 1, 7 and 13,
5/12 in 2 and 8, 35/48 in 9 and 1 in 11 and 12.

```{.basic .run}
CONST PI = 3.141593
SCREEN 12
CIRCLE (100, 100), 40, 4                        ' a circle
CIRCLE (200, 100), 40, 2, , , .5                ' an ellipse
CIRCLE (300, 100), 40, 3, -PI / 2, -PI          ' a slice
a = POINT(140, 100): b = POINT(100, 60)
c = POINT(240, 100): d = POINT(200, 80)
e = POINT(280, 100): f = POINT(300, 80): g = POINT(320, 100)
SCREEN 0
PRINT a; b; c; d; e; f; g
```

```{.output}
 4  4  2  2  3  3  0 
```

The last point is then the center.

## PAINT {#paint}

```
PAINT [STEP](x, y) [, [paint] [, [border] [, background$]]]
```

`PAINT` fills an area, from the point in it up to pixels of the color
*border*.  Without *border*, that is *paint*; without *paint*, the
foreground.  The border must be closed, or the paint runs out.  If the point
is itself of the border's color, nothing happens.

```{.basic .run}
SCREEN 7
CIRCLE (100, 100), 50, 4
PAINT (100, 100), 1, 4
a = POINT(100, 70): b = POINT(100, 20)
SCREEN 0: WIDTH 80
PRINT a; b
```

```{.output}
 1  0 
```

When *paint* is a string, of 1 to 255 characters, the area is filled with a
pattern, a tile that is 8 bits wide.  The bits of its bytes are pixels, from
left to right:

| mode | a row of the tile |
|---|---|
| 2, 11 | 1 byte: 8 pixels |
| 1 | 1 byte: 4 pixels of 2 bits |
| 7, 8, 9, 12 | 4 bytes: 8 pixels, a bit of the color in each byte, the lowest first |
| 13 | 1 byte: the color of the whole row |

```{.basic .run}
SCREEN 2
LINE (0, 0)-(31, 3), , B
PAINT (5, 1), CHR$(&HAA) + CHR$(&H55), 1
FOR y = 1 TO 2
    FOR x = 1 TO 16
        t$(y) = t$(y) + MID$(".#", POINT(x, y) + 1, 1)
    NEXT
NEXT
SCREEN 0
PRINT t$(1): PRINT t$(2)
```

```{.output}
#.#.#.#.#.#.#.#.
.#.#.#.#.#.#.#.#
```

A fill stops at a row that already looks like the tile.  *background$*, a
row of the tile's pattern, is for painting over another tile: rows of that
pattern are passed instead.

## DRAW {#draw}

`DRAW` *commands$* moves a pen from the last point, by a string of
commands.  Capitals and small letters are the same, and blanks do not
count.

| | |
|---|---|
| `U` *n* `D` *n* `L` *n* `R` *n* | draws up, down, left, right |
| `E` *n* `F` *n* `G` *n* `H` *n* | up right, down right, down left, up left |
| `M` *x*`,`*y* | to the point *x*, *y*; with a sign before *x*, that far from the pen |
| `B` | before one of these: moves without drawing |
| `N` | before one of these: draws, and then comes back |
| `C` *n* | the color |
| `S` *n* | the scale, 1 to 255: lengths are multiplied by *n* and divided by 4 |
| `A` *n* | turns what follows by *n* quarter turns, 0 to 3, counterclockwise |
| `TA` *n* | turns it by *n* degrees, -360 to 360 |
| `P` *paint*`,`*border* | `PAINT`, from the pen |
| `X` | and `VARPTR$(a$)`: the commands in that string |

Without *n*, a direction is drawn 1 long.  A number can also be `=` and
`VARPTR$` of a variable: `DRAW "U=" + VARPTR$(n%)`.  A `;` can follow a
number.  Color, scale and angle stay for the next `DRAW`.

```{.basic .run}
SCREEN 7
house$ = "R20 D16 L20 U16 E10 F10"
PSET (100, 100)
DRAW "C14 X" + VARPTR$(house$)
DRAW "BM105,110 P4,14"
a = POINT(100, 100): b = POINT(110, 90): c = POINT(110, 110)
x = POINT(0): y = POINT(1)
SCREEN 0: WIDTH 80
PRINT a; b; c; x; y
```

```{.output}
 14  14  4  105  110 
```

A command that `DRAW` does not have is error 5; what comes before it has
been drawn.

## GET and PUT {#image}

```
GET [STEP](x1, y1)-[STEP](x2, y2), array[(index)]
PUT [STEP](x, y), array[(index)] [, PSET | PRESET | AND | OR | XOR]
```

`GET` copies a rectangle of the screen to an array of numbers, and `PUT`
draws it with its top left corner at (*x*, *y*).  With *index* the picture
begins at that element, so one array can hold more than one.

| | what `PUT` does with each pixel |
|---|---|
| `XOR` | the screen's and the picture's, exclusive or; the action when none is given |
| `PSET` | the picture's |
| `PRESET` | the picture's, each bit reversed |
| `AND` `OR` | the two combined by that operator |

A second `PUT` with `XOR` at the same place takes the picture away and
leaves what was there, which is how figures are moved.

```{.basic .run}
DIM ball(200) AS INTEGER
SCREEN 7
CIRCLE (8, 8), 6, 14: PAINT (8, 8), 4, 14
GET (0, 0)-(16, 16), ball
LINE (100, 100)-(150, 130), 1, BF
PUT (110, 105), ball
a = POINT(118, 113)
PUT (110, 105), ball
b = POINT(118, 113)
PUT (110, 105), ball, PSET
c = POINT(118, 113)
SCREEN 0: WIDTH 80
PRINT a; b; c
```

```{.output}
 5  1  4 
```

A picture of *w* by *h* pixels takes this many bytes, and an element of
the array has 2 (`INTEGER`), 4 (`LONG`, `SINGLE`) or 8 (`DOUBLE`):

```
4 + INT((w * bits + 7) / 8) * planes * h
```

| mode | bits | planes |
|---|---|---|
| 1 | 2 | 1 |
| 2, 11 | 1 | 1 |
| 7, 8, 9, 12 | 1 | 4 |
| 13 | 8 | 1 |

The first 2 bytes are the width times *bits*, the next 2 the height.

An array too small is error 5.  So is a `PUT` that is not wholly on the
screen, or in the viewport.

## COLOR and PALETTE {#palette}

```
COLOR [foreground] [, background]
PALETTE [attribute, color]
PALETTE USING array[(index)]
```

In graphics `COLOR` means this:

| mode | |
|---|---|
| 1 | `COLOR background, palette`: the background is one of the 16 colors; with an even palette 1, 2 and 3 are green, red and yellow, with an odd one cyan, magenta and white |
| 7, 8 | the foreground, 0 to 15; the background, the color that 0 shows |
| 9 | the same, the background one of 64 |
| 12 | the foreground, 0 to 15 |
| 13 | the foreground, 0 to 255 |
| 2, 11 | none: error 5 |

The foreground is the color of drawings that name none.

`PALETTE` gives an attribute another color.  Pixels already drawn with
it change too.  `PALETTE` alone puts the first colors back.  *color* is:

- in modes 1, 2, 7 and 8, one of the sixteen, 0 to 15;
- in mode 9, 0 to 63: two bits each of red, green and blue, with 4, 2 and 1 for
  two thirds of them and 32, 16 and 8 for one third;
- in modes 11, 12 and 13, 65536 \* *blue* + 256 \* *green* + *red*, each from 0
  to 63.

A *color* of -1 leaves the attribute as it is.  `PALETTE USING` takes a
color for every attribute of the mode from an array, beginning at *index*.
The array must be of `INTEGER` or `LONG`, and `LONG` in modes 11, 12 and 13.
If one color is out of range, none is changed.

```{.basic .run}
SCREEN 13
DIM c(255) AS LONG
FOR i = 0 TO 255
    c(i) = 65536 * INT(i / 4)               ' shades of blue
NEXT
PALETTE USING c
PALETTE 1, 63                               ' bright red
OUT &H3C7, 1                                ' read the first two back
FOR i = 1 TO 6: t$ = t$ + STR$(INP(&H3C9)): NEXT
SCREEN 0: WIDTH 80
PRINT t$
```

```{.output}
 63 0 0 0 0 0
```

## VIEW and WINDOW {#view-window}

```
VIEW [[SCREEN] (x1, y1)-(x2, y2) [, [color] [, border]]]
WINDOW [[SCREEN] (x1, y1)-(x2, y2)]
```

`VIEW` makes a part of the screen the viewport: nothing is drawn outside
it.  It is filled with *color* and has a frame of color *border* round it,
if these are given.  Coordinates then count from its top left corner, or
with `VIEW SCREEN` still from the screen's.  `VIEW` alone makes the whole
screen the viewport.

`WINDOW` gives the viewport coordinates of the program's own, which can have
fractions.  (*x1*, *y1*) and (*x2*, *y2*) are two opposite corners, and *y*
grows upward, as in mathematics; with `WINDOW SCREEN` it grows downward.
`WINDOW` alone goes back to pixels.

```{.basic .run}
SCREEN 12
VIEW (20, 20)-(420, 220), 1, 15
WINDOW (0, -1.2)-(6.3, 1.2)
LINE (0, 0)-(6.3, 0), 7
PSET (0, 0), 14
FOR x = 0 TO 6.3 STEP .05
    LINE -(x, SIN(x)), 14
NEXT
a = POINT(1.55, 1): b = POINT(3, -.5)
px = PMAP(3.15, 0): py = PMAP(0, 1)
SCREEN 0
PRINT a; b; px; py
```

```{.output}
 14  1  200  100 
```

| | |
|---|---|
| `PMAP(v, 0)` `PMAP(v, 1)` | the viewport's pixel column, or row, for an *x*, or a *y*, of the window |
| `PMAP(v, 2)` `PMAP(v, 3)` | back: the window's *x*, or *y*, for a pixel's |
| `POINT(0)` `POINT(1)` | the last point's pixel column and row |
| `POINT(2)` `POINT(3)` | its window coordinates |

`CLS` clears the viewport, if there is one, and else the screen.  `CLS 1` does
the same.  `CLS 0` clears the whole screen, and `CLS 2` the rows of text
that `VIEW PRINT` set, which by default are all but the last.  All but
`CLS 2` put the last point back in the middle.

## Pages {#graphics-pages}

Modes 7, 8 and 9 have more than one page (section \ref{screen-modes}), each a
whole screen.  Drawing goes to the *active* page, and the *visible* one is
shown.  A program can draw a picture unseen and then show it at once:

```{.basic .compile}
p = 0
DO
    SCREEN 7, , 1 - p, p        ' draw on the page not shown
    CLS
    ' ... draw the next picture ...
    SCREEN 7, , 1 - p, 1 - p    ' show it
    p = 1 - p
LOOP
```

An *active* left out stays as it is, and a *visible* left out is the
active one.  `PCOPY` *from*`,` *to* copies a page to another.  A page the
mode does not have is error 5.  A change of page takes `COLOR`'s foreground
back to the mode's own.

```{.basic .run}
SCREEN 7, , 1, 0
PSET (5, 5), 4
SCREEN 7, , 0, 0
a = POINT(5, 5)
PCOPY 1, 0
b = POINT(5, 5)
SCREEN 0: WIDTH 80
PRINT a; b
```

```{.output}
 0  4 
```

## Sound {#sound}

```
BEEP
SOUND frequency, duration
PLAY commands$
```

SLOW-32 has no speaker, so none of these is heard.  They are checked, and
they take the time they take in QBasic, so that a program that keeps time by
its music keeps it here.

`SOUND` plays a tone of *frequency* 37 to 32767, or 0 for a silence, for
*duration* clock ticks, 18.2 to the second, up to 65535.  The program goes
on while it plays; the next `SOUND` waits for it.  A duration of 0 ends what
is playing.

`PLAY` plays notes.  As in `DRAW`, blanks do not count, and a `;` can follow
a number.

| | |
|---|---|
| `A` to `G` | a note, with `+` or `#` for a sharp and `-` for a flat; then, if given, its length as in `L` |
| `N` *n* | note *n*, 1 to 84; 0 is a rest |
| `O` *n* | the octave, 0 to 6; 4 at first |
| `>` `<` | an octave up, or down |
| `L` *n* | the length of the notes that follow, 1 to 64: 1 a whole note, 4 a quarter; 4 at first |
| `P` *n* | a rest of that length |
| `.` | after a note or a rest: half as long again |
| `T` *n* | the tempo, quarter notes in a minute, 32 to 255; 120 at first |
| `MN` `ML` `MS` | normal, legato, staccato |
| `MF` `MB` | in the foreground, the program waiting; in the background, the program going on |
| `X` | and `VARPTR$(a$)`: the commands in that string |

```{.basic .run}
PLAY "MB T180 O3 L8 C D E F G4 G4 A A A A G2"
IF PLAY(0) > 0 THEN PRINT "still playing"
```

```{.output}
still playing
```

`PLAY(0)` is how many notes of background music are still to be played.
`ON PLAY` (chapter 13) calls a subroutine when there are few.

## Differences from QBasic {#graphics-differences}

- Text printed in a graphics mode also goes to standard output.
- `SCREEN 10`, the monochrome mode, is refused.  QBasic takes it on a VGA.
- `BEEP`, `SOUND` and `PLAY` are silent.
- While a `WINDOW` is in force, `POINT(2)` and `POINT(3)` follow the pen of
  `DRAW`.  In QBasic they stay where they were.
