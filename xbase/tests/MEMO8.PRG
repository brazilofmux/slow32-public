* Chapter 8: memo fields past 255 characters, MEMOWIDTH in LIST
SET SAFETY OFF
CREATE struc
APPEND BLANK
REPLACE field_name WITH "TITLE", field_type WITH "C", field_len WITH 10
APPEND BLANK
REPLACE field_name WITH "BODY", field_type WITH "M", field_len WITH 10
CREATE notes FROM struc
APPEND BLANK
REPLACE title WITH "short", body WITH "hello memo"
APPEND BLANK
REPLACE title WITH "long", body WITH REPLICATE("abcdefghij", 60)
? LEN(body), RIGHT(body, 12), TYPE("body"), TYPE("notes->body")
LIST title, body
SET MEMOWIDTH TO 20
GO 1
REPLACE body WITH "The quick brown fox jumps over the lazy dog." + ;
   CHR(13) + CHR(10) + "Second paragraph."
DISPLAY title, body, LEN(title)
DISPLAY
COPY TO notes2
USE notes2
GO 2
? LEN(body), RIGHT(body, 12)
USE
