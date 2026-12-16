' a _ inside a name, SLOW BASIC's own: labels, variables, procedures
first_count = 2
add_one first_count
GOTO all_done
PRINT "not reached"
all_done: PRINT first_count
SUB add_one (the_count)
    the_count = the_count + 1
END SUB
