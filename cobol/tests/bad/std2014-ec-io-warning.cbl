identification division.
program-id. iowarn.
*> EC-I-O-WARNING is COBOL 2023 (14.6.13.1.2), refused below -std=2023
*> (ruling of 2026-12-14; std2014-2023-forms has the others).
procedure division.
>>TURN EC-I-O-WARNING CHECKING ON
    stop run.
