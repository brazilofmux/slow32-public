program tpconst;
{ Turbo: hexadecimal, underscores in names, constant expressions in
  the const part, and and/or/xor/shl/shr folded in 32 bits }
const
   max_count = 10 * 4 + 2;
   mask = $FF shl 4;
   all_ones = $FFFFFFFF;
   big = $7FFF + 1;
   neg = -$10;
   flags = (1 shl 3) or (1 shl 0) xor $F;
   half = maxlongint shr 1;
   top = not 0 shl 31;
   ch = chr(ord('a') + 2);
   twice = big * 2 - max_count;
var my_var: integer;
begin
   my_var := max_count;
   writeln(my_var, ' ', mask, ' ', all_ones, ' ', big, ' ', neg);
   writeln(flags, ' ', half, ' ', top, ' ', ch, ' ', twice);
   writeln($ABCD, ' ', $abcd, ' ', $10 * $10, ' ', -$7FFFFFFF);
   writeln(5 and 3, ' ', 5 or 3, ' ', 5 xor 3, ' ', -1 shr 28,
           ' ', $80000000 shr 31, ' ', 1 shl 31, ' ', not $F0)
end.
