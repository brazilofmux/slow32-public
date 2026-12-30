*> A sign typed before the digits of a numeric field is the number's: the
*> first digit replaces the value the field held, not the sign just keyed.
*> Keys, a field each: -60.5 / 60.5- / -60 over -50 / 60 over -50 /
*> +60 over -50 / - alone over 50.  The keys come from scrsignfirst.keys.
*> No oracle: screens need a real tty.
identification division.
program-id. scrsignfirst.
data division.
working-storage section.
01  a pic s9(5)v99 comp-3 value 0.
01  b pic s9(5)v99 comp-3 value 0.
01  c pic s9(5)v99 value -50.
01  d pic s9(5)v99 value -50.
01  e pic s9(5)v99 comp value -50.
01  f pic s9(5)v99 value 50.
01  o pic -(5)9.99.
screen section.
01  s1.
    05  line 1 column 1 pic z(4)9.99- using a.
    05  line 2 column 1 pic z(4)9.99- using b.
    05  line 3 column 1 pic -(5)9.99 using c.
    05  line 4 column 1 pic -(5)9.99 using d.
    05  line 5 column 1 pic s9(5)v99 sign leading separate using e.
    05  line 6 column 1 pic z(4)9.99- using f.
procedure division.
    display s1
    accept s1
    move a to o display o at 0801
    move b to o display o at 0901
    move c to o display o at 1001
    move d to o display o at 1101
    move e to o display o at 1201
    move f to o display o at 1301
    stop run.
