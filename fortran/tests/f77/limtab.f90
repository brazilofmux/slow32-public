! More than 16 alternate returns, more than 64 labels an assigned and a
! computed GO TO may reach, 300 FORMATs and 70 ENTRYs.
program limtab
  integer l
  k = 0
  do i = 1, 30, 29
    call alt(i, *101, *102, *103, *104, *105, *106, *107, *108, &
    *109, *110, *111, *112, *113, *114, *115, *116, &
    *117, *118, *119, *120, *121, *122, *123, *124, &
    *125, *126, *127, *128, *129, *130)
    print *, "none"
    go to 99
101 print *, "alt", 1
    go to 99
102 print *, "alt", 2
    go to 99
103 print *, "alt", 3
    go to 99
104 print *, "alt", 4
    go to 99
105 print *, "alt", 5
    go to 99
106 print *, "alt", 6
    go to 99
107 print *, "alt", 7
    go to 99
108 print *, "alt", 8
    go to 99
109 print *, "alt", 9
    go to 99
110 print *, "alt", 10
    go to 99
111 print *, "alt", 11
    go to 99
112 print *, "alt", 12
    go to 99
113 print *, "alt", 13
    go to 99
114 print *, "alt", 14
    go to 99
115 print *, "alt", 15
    go to 99
116 print *, "alt", 16
    go to 99
117 print *, "alt", 17
    go to 99
118 print *, "alt", 18
    go to 99
119 print *, "alt", 19
    go to 99
120 print *, "alt", 20
    go to 99
121 print *, "alt", 21
    go to 99
122 print *, "alt", 22
    go to 99
123 print *, "alt", 23
    go to 99
124 print *, "alt", 24
    go to 99
125 print *, "alt", 25
    go to 99
126 print *, "alt", 26
    go to 99
127 print *, "alt", 27
    go to 99
128 print *, "alt", 28
    go to 99
129 print *, "alt", 29
    go to 99
130 print *, "alt", 30
    go to 99
99  continue
  end do
  if (k == 1) assign 1001 to l
  if (k == 2) assign 1002 to l
  if (k == 3) assign 1003 to l
  if (k == 4) assign 1004 to l
  if (k == 5) assign 1005 to l
  if (k == 6) assign 1006 to l
  if (k == 7) assign 1007 to l
  if (k == 8) assign 1008 to l
  if (k == 9) assign 1009 to l
  if (k == 10) assign 1010 to l
  if (k == 11) assign 1011 to l
  if (k == 12) assign 1012 to l
  if (k == 13) assign 1013 to l
  if (k == 14) assign 1014 to l
  if (k == 15) assign 1015 to l
  if (k == 16) assign 1016 to l
  if (k == 17) assign 1017 to l
  if (k == 18) assign 1018 to l
  if (k == 19) assign 1019 to l
  if (k == 20) assign 1020 to l
  if (k == 21) assign 1021 to l
  if (k == 22) assign 1022 to l
  if (k == 23) assign 1023 to l
  if (k == 24) assign 1024 to l
  if (k == 25) assign 1025 to l
  if (k == 26) assign 1026 to l
  if (k == 27) assign 1027 to l
  if (k == 28) assign 1028 to l
  if (k == 29) assign 1029 to l
  if (k == 30) assign 1030 to l
  if (k == 31) assign 1031 to l
  if (k == 32) assign 1032 to l
  if (k == 33) assign 1033 to l
  if (k == 34) assign 1034 to l
  if (k == 35) assign 1035 to l
  if (k == 36) assign 1036 to l
  if (k == 37) assign 1037 to l
  if (k == 38) assign 1038 to l
  if (k == 39) assign 1039 to l
  if (k == 40) assign 1040 to l
  if (k == 41) assign 1041 to l
  if (k == 42) assign 1042 to l
  if (k == 43) assign 1043 to l
  if (k == 44) assign 1044 to l
  if (k == 45) assign 1045 to l
  if (k == 46) assign 1046 to l
  if (k == 47) assign 1047 to l
  if (k == 48) assign 1048 to l
  if (k == 49) assign 1049 to l
  if (k == 50) assign 1050 to l
  if (k == 51) assign 1051 to l
  if (k == 52) assign 1052 to l
  if (k == 53) assign 1053 to l
  if (k == 54) assign 1054 to l
  if (k == 55) assign 1055 to l
  if (k == 56) assign 1056 to l
  if (k == 57) assign 1057 to l
  if (k == 58) assign 1058 to l
  if (k == 59) assign 1059 to l
  if (k == 60) assign 1060 to l
  if (k == 61) assign 1061 to l
  if (k == 62) assign 1062 to l
  if (k == 63) assign 1063 to l
  if (k == 64) assign 1064 to l
  if (k == 65) assign 1065 to l
  if (k == 66) assign 1066 to l
  if (k == 67) assign 1067 to l
  if (k == 68) assign 1068 to l
  if (k == 69) assign 1069 to l
  if (k == 70) assign 1070 to l
  if (k == 71) assign 1071 to l
  if (k == 72) assign 1072 to l
  if (k == 73) assign 1073 to l
  if (k == 74) assign 1074 to l
  if (k == 75) assign 1075 to l
  if (k == 76) assign 1076 to l
  if (k == 77) assign 1077 to l
  if (k == 78) assign 1078 to l
  if (k == 79) assign 1079 to l
  if (k == 80) assign 1080 to l
  if (k == 81) assign 1081 to l
  if (k == 82) assign 1082 to l
  if (k == 83) assign 1083 to l
  if (k == 84) assign 1084 to l
  if (k == 85) assign 1085 to l
  if (k == 86) assign 1086 to l
  if (k == 87) assign 1087 to l
  if (k == 88) assign 1088 to l
  if (k == 89) assign 1089 to l
  assign 1090 to l
  if (k == 91) assign 1091 to l
  if (k == 92) assign 1092 to l
  if (k == 93) assign 1093 to l
  if (k == 94) assign 1094 to l
  if (k == 95) assign 1095 to l
  if (k == 96) assign 1096 to l
  if (k == 97) assign 1097 to l
  if (k == 98) assign 1098 to l
  if (k == 99) assign 1099 to l
  if (k == 100) assign 1100 to l
  go to l
1001 print *, "asg", 1
  go to 98
1002 print *, "asg", 2
  go to 98
1003 print *, "asg", 3
  go to 98
1004 print *, "asg", 4
  go to 98
1005 print *, "asg", 5
  go to 98
1006 print *, "asg", 6
  go to 98
1007 print *, "asg", 7
  go to 98
1008 print *, "asg", 8
  go to 98
1009 print *, "asg", 9
  go to 98
1010 print *, "asg", 10
  go to 98
1011 print *, "asg", 11
  go to 98
1012 print *, "asg", 12
  go to 98
1013 print *, "asg", 13
  go to 98
1014 print *, "asg", 14
  go to 98
1015 print *, "asg", 15
  go to 98
1016 print *, "asg", 16
  go to 98
1017 print *, "asg", 17
  go to 98
1018 print *, "asg", 18
  go to 98
1019 print *, "asg", 19
  go to 98
1020 print *, "asg", 20
  go to 98
1021 print *, "asg", 21
  go to 98
1022 print *, "asg", 22
  go to 98
1023 print *, "asg", 23
  go to 98
1024 print *, "asg", 24
  go to 98
1025 print *, "asg", 25
  go to 98
1026 print *, "asg", 26
  go to 98
1027 print *, "asg", 27
  go to 98
1028 print *, "asg", 28
  go to 98
1029 print *, "asg", 29
  go to 98
1030 print *, "asg", 30
  go to 98
1031 print *, "asg", 31
  go to 98
1032 print *, "asg", 32
  go to 98
1033 print *, "asg", 33
  go to 98
1034 print *, "asg", 34
  go to 98
1035 print *, "asg", 35
  go to 98
1036 print *, "asg", 36
  go to 98
1037 print *, "asg", 37
  go to 98
1038 print *, "asg", 38
  go to 98
1039 print *, "asg", 39
  go to 98
1040 print *, "asg", 40
  go to 98
1041 print *, "asg", 41
  go to 98
1042 print *, "asg", 42
  go to 98
1043 print *, "asg", 43
  go to 98
1044 print *, "asg", 44
  go to 98
1045 print *, "asg", 45
  go to 98
1046 print *, "asg", 46
  go to 98
1047 print *, "asg", 47
  go to 98
1048 print *, "asg", 48
  go to 98
1049 print *, "asg", 49
  go to 98
1050 print *, "asg", 50
  go to 98
1051 print *, "asg", 51
  go to 98
1052 print *, "asg", 52
  go to 98
1053 print *, "asg", 53
  go to 98
1054 print *, "asg", 54
  go to 98
1055 print *, "asg", 55
  go to 98
1056 print *, "asg", 56
  go to 98
1057 print *, "asg", 57
  go to 98
1058 print *, "asg", 58
  go to 98
1059 print *, "asg", 59
  go to 98
1060 print *, "asg", 60
  go to 98
1061 print *, "asg", 61
  go to 98
1062 print *, "asg", 62
  go to 98
1063 print *, "asg", 63
  go to 98
1064 print *, "asg", 64
  go to 98
1065 print *, "asg", 65
  go to 98
1066 print *, "asg", 66
  go to 98
1067 print *, "asg", 67
  go to 98
1068 print *, "asg", 68
  go to 98
1069 print *, "asg", 69
  go to 98
1070 print *, "asg", 70
  go to 98
1071 print *, "asg", 71
  go to 98
1072 print *, "asg", 72
  go to 98
1073 print *, "asg", 73
  go to 98
1074 print *, "asg", 74
  go to 98
1075 print *, "asg", 75
  go to 98
1076 print *, "asg", 76
  go to 98
1077 print *, "asg", 77
  go to 98
1078 print *, "asg", 78
  go to 98
1079 print *, "asg", 79
  go to 98
1080 print *, "asg", 80
  go to 98
1081 print *, "asg", 81
  go to 98
1082 print *, "asg", 82
  go to 98
1083 print *, "asg", 83
  go to 98
1084 print *, "asg", 84
  go to 98
1085 print *, "asg", 85
  go to 98
1086 print *, "asg", 86
  go to 98
1087 print *, "asg", 87
  go to 98
1088 print *, "asg", 88
  go to 98
1089 print *, "asg", 89
  go to 98
1090 print *, "asg", 90
  go to 98
1091 print *, "asg", 91
  go to 98
1092 print *, "asg", 92
  go to 98
1093 print *, "asg", 93
  go to 98
1094 print *, "asg", 94
  go to 98
1095 print *, "asg", 95
  go to 98
1096 print *, "asg", 96
  go to 98
1097 print *, "asg", 97
  go to 98
1098 print *, "asg", 98
  go to 98
1099 print *, "asg", 99
  go to 98
1100 print *, "asg", 100
  go to 98
98 i = 95
  go to (2001, 2002, 2003, 2004, 2005, 2006, 2007, 2008, &
    2009, 2010, 2011, 2012, 2013, 2014, 2015, 2016, &
    2017, 2018, 2019, 2020, 2021, 2022, 2023, 2024, &
    2025, 2026, 2027, 2028, 2029, 2030, 2031, 2032, &
    2033, 2034, 2035, 2036, 2037, 2038, 2039, 2040, &
    2041, 2042, 2043, 2044, 2045, 2046, 2047, 2048, &
    2049, 2050, 2051, 2052, 2053, 2054, 2055, 2056, &
    2057, 2058, 2059, 2060, 2061, 2062, 2063, 2064, &
    2065, 2066, 2067, 2068, 2069, 2070, 2071, 2072, &
    2073, 2074, 2075, 2076, 2077, 2078, 2079, 2080, &
    2081, 2082, 2083, 2084, 2085, 2086, 2087, 2088, &
    2089, 2090, 2091, 2092, 2093, 2094, 2095, 2096, &
    2097, 2098, 2099, 2100) i
2001 print *, "cmp", 1
  go to 97
2002 print *, "cmp", 2
  go to 97
2003 print *, "cmp", 3
  go to 97
2004 print *, "cmp", 4
  go to 97
2005 print *, "cmp", 5
  go to 97
2006 print *, "cmp", 6
  go to 97
2007 print *, "cmp", 7
  go to 97
2008 print *, "cmp", 8
  go to 97
2009 print *, "cmp", 9
  go to 97
2010 print *, "cmp", 10
  go to 97
2011 print *, "cmp", 11
  go to 97
2012 print *, "cmp", 12
  go to 97
2013 print *, "cmp", 13
  go to 97
2014 print *, "cmp", 14
  go to 97
2015 print *, "cmp", 15
  go to 97
2016 print *, "cmp", 16
  go to 97
2017 print *, "cmp", 17
  go to 97
2018 print *, "cmp", 18
  go to 97
2019 print *, "cmp", 19
  go to 97
2020 print *, "cmp", 20
  go to 97
2021 print *, "cmp", 21
  go to 97
2022 print *, "cmp", 22
  go to 97
2023 print *, "cmp", 23
  go to 97
2024 print *, "cmp", 24
  go to 97
2025 print *, "cmp", 25
  go to 97
2026 print *, "cmp", 26
  go to 97
2027 print *, "cmp", 27
  go to 97
2028 print *, "cmp", 28
  go to 97
2029 print *, "cmp", 29
  go to 97
2030 print *, "cmp", 30
  go to 97
2031 print *, "cmp", 31
  go to 97
2032 print *, "cmp", 32
  go to 97
2033 print *, "cmp", 33
  go to 97
2034 print *, "cmp", 34
  go to 97
2035 print *, "cmp", 35
  go to 97
2036 print *, "cmp", 36
  go to 97
2037 print *, "cmp", 37
  go to 97
2038 print *, "cmp", 38
  go to 97
2039 print *, "cmp", 39
  go to 97
2040 print *, "cmp", 40
  go to 97
2041 print *, "cmp", 41
  go to 97
2042 print *, "cmp", 42
  go to 97
2043 print *, "cmp", 43
  go to 97
2044 print *, "cmp", 44
  go to 97
2045 print *, "cmp", 45
  go to 97
2046 print *, "cmp", 46
  go to 97
2047 print *, "cmp", 47
  go to 97
2048 print *, "cmp", 48
  go to 97
2049 print *, "cmp", 49
  go to 97
2050 print *, "cmp", 50
  go to 97
2051 print *, "cmp", 51
  go to 97
2052 print *, "cmp", 52
  go to 97
2053 print *, "cmp", 53
  go to 97
2054 print *, "cmp", 54
  go to 97
2055 print *, "cmp", 55
  go to 97
2056 print *, "cmp", 56
  go to 97
2057 print *, "cmp", 57
  go to 97
2058 print *, "cmp", 58
  go to 97
2059 print *, "cmp", 59
  go to 97
2060 print *, "cmp", 60
  go to 97
2061 print *, "cmp", 61
  go to 97
2062 print *, "cmp", 62
  go to 97
2063 print *, "cmp", 63
  go to 97
2064 print *, "cmp", 64
  go to 97
2065 print *, "cmp", 65
  go to 97
2066 print *, "cmp", 66
  go to 97
2067 print *, "cmp", 67
  go to 97
2068 print *, "cmp", 68
  go to 97
2069 print *, "cmp", 69
  go to 97
2070 print *, "cmp", 70
  go to 97
2071 print *, "cmp", 71
  go to 97
2072 print *, "cmp", 72
  go to 97
2073 print *, "cmp", 73
  go to 97
2074 print *, "cmp", 74
  go to 97
2075 print *, "cmp", 75
  go to 97
2076 print *, "cmp", 76
  go to 97
2077 print *, "cmp", 77
  go to 97
2078 print *, "cmp", 78
  go to 97
2079 print *, "cmp", 79
  go to 97
2080 print *, "cmp", 80
  go to 97
2081 print *, "cmp", 81
  go to 97
2082 print *, "cmp", 82
  go to 97
2083 print *, "cmp", 83
  go to 97
2084 print *, "cmp", 84
  go to 97
2085 print *, "cmp", 85
  go to 97
2086 print *, "cmp", 86
  go to 97
2087 print *, "cmp", 87
  go to 97
2088 print *, "cmp", 88
  go to 97
2089 print *, "cmp", 89
  go to 97
2090 print *, "cmp", 90
  go to 97
2091 print *, "cmp", 91
  go to 97
2092 print *, "cmp", 92
  go to 97
2093 print *, "cmp", 93
  go to 97
2094 print *, "cmp", 94
  go to 97
2095 print *, "cmp", 95
  go to 97
2096 print *, "cmp", 96
  go to 97
2097 print *, "cmp", 97
  go to 97
2098 print *, "cmp", 98
  go to 97
2099 print *, "cmp", 99
  go to 97
2100 print *, "cmp", 100
  go to 97
97 write (*, 3299) 5
  call e70(k)
  print *, k
3001 format (1x, "fmt 1", i3)
3002 format (1x, "fmt 2", i3)
3003 format (1x, "fmt 3", i3)
3004 format (1x, "fmt 4", i3)
3005 format (1x, "fmt 5", i3)
3006 format (1x, "fmt 6", i3)
3007 format (1x, "fmt 7", i3)
3008 format (1x, "fmt 8", i3)
3009 format (1x, "fmt 9", i3)
3010 format (1x, "fmt 10", i3)
3011 format (1x, "fmt 11", i3)
3012 format (1x, "fmt 12", i3)
3013 format (1x, "fmt 13", i3)
3014 format (1x, "fmt 14", i3)
3015 format (1x, "fmt 15", i3)
3016 format (1x, "fmt 16", i3)
3017 format (1x, "fmt 17", i3)
3018 format (1x, "fmt 18", i3)
3019 format (1x, "fmt 19", i3)
3020 format (1x, "fmt 20", i3)
3021 format (1x, "fmt 21", i3)
3022 format (1x, "fmt 22", i3)
3023 format (1x, "fmt 23", i3)
3024 format (1x, "fmt 24", i3)
3025 format (1x, "fmt 25", i3)
3026 format (1x, "fmt 26", i3)
3027 format (1x, "fmt 27", i3)
3028 format (1x, "fmt 28", i3)
3029 format (1x, "fmt 29", i3)
3030 format (1x, "fmt 30", i3)
3031 format (1x, "fmt 31", i3)
3032 format (1x, "fmt 32", i3)
3033 format (1x, "fmt 33", i3)
3034 format (1x, "fmt 34", i3)
3035 format (1x, "fmt 35", i3)
3036 format (1x, "fmt 36", i3)
3037 format (1x, "fmt 37", i3)
3038 format (1x, "fmt 38", i3)
3039 format (1x, "fmt 39", i3)
3040 format (1x, "fmt 40", i3)
3041 format (1x, "fmt 41", i3)
3042 format (1x, "fmt 42", i3)
3043 format (1x, "fmt 43", i3)
3044 format (1x, "fmt 44", i3)
3045 format (1x, "fmt 45", i3)
3046 format (1x, "fmt 46", i3)
3047 format (1x, "fmt 47", i3)
3048 format (1x, "fmt 48", i3)
3049 format (1x, "fmt 49", i3)
3050 format (1x, "fmt 50", i3)
3051 format (1x, "fmt 51", i3)
3052 format (1x, "fmt 52", i3)
3053 format (1x, "fmt 53", i3)
3054 format (1x, "fmt 54", i3)
3055 format (1x, "fmt 55", i3)
3056 format (1x, "fmt 56", i3)
3057 format (1x, "fmt 57", i3)
3058 format (1x, "fmt 58", i3)
3059 format (1x, "fmt 59", i3)
3060 format (1x, "fmt 60", i3)
3061 format (1x, "fmt 61", i3)
3062 format (1x, "fmt 62", i3)
3063 format (1x, "fmt 63", i3)
3064 format (1x, "fmt 64", i3)
3065 format (1x, "fmt 65", i3)
3066 format (1x, "fmt 66", i3)
3067 format (1x, "fmt 67", i3)
3068 format (1x, "fmt 68", i3)
3069 format (1x, "fmt 69", i3)
3070 format (1x, "fmt 70", i3)
3071 format (1x, "fmt 71", i3)
3072 format (1x, "fmt 72", i3)
3073 format (1x, "fmt 73", i3)
3074 format (1x, "fmt 74", i3)
3075 format (1x, "fmt 75", i3)
3076 format (1x, "fmt 76", i3)
3077 format (1x, "fmt 77", i3)
3078 format (1x, "fmt 78", i3)
3079 format (1x, "fmt 79", i3)
3080 format (1x, "fmt 80", i3)
3081 format (1x, "fmt 81", i3)
3082 format (1x, "fmt 82", i3)
3083 format (1x, "fmt 83", i3)
3084 format (1x, "fmt 84", i3)
3085 format (1x, "fmt 85", i3)
3086 format (1x, "fmt 86", i3)
3087 format (1x, "fmt 87", i3)
3088 format (1x, "fmt 88", i3)
3089 format (1x, "fmt 89", i3)
3090 format (1x, "fmt 90", i3)
3091 format (1x, "fmt 91", i3)
3092 format (1x, "fmt 92", i3)
3093 format (1x, "fmt 93", i3)
3094 format (1x, "fmt 94", i3)
3095 format (1x, "fmt 95", i3)
3096 format (1x, "fmt 96", i3)
3097 format (1x, "fmt 97", i3)
3098 format (1x, "fmt 98", i3)
3099 format (1x, "fmt 99", i3)
3100 format (1x, "fmt 100", i3)
3101 format (1x, "fmt 101", i3)
3102 format (1x, "fmt 102", i3)
3103 format (1x, "fmt 103", i3)
3104 format (1x, "fmt 104", i3)
3105 format (1x, "fmt 105", i3)
3106 format (1x, "fmt 106", i3)
3107 format (1x, "fmt 107", i3)
3108 format (1x, "fmt 108", i3)
3109 format (1x, "fmt 109", i3)
3110 format (1x, "fmt 110", i3)
3111 format (1x, "fmt 111", i3)
3112 format (1x, "fmt 112", i3)
3113 format (1x, "fmt 113", i3)
3114 format (1x, "fmt 114", i3)
3115 format (1x, "fmt 115", i3)
3116 format (1x, "fmt 116", i3)
3117 format (1x, "fmt 117", i3)
3118 format (1x, "fmt 118", i3)
3119 format (1x, "fmt 119", i3)
3120 format (1x, "fmt 120", i3)
3121 format (1x, "fmt 121", i3)
3122 format (1x, "fmt 122", i3)
3123 format (1x, "fmt 123", i3)
3124 format (1x, "fmt 124", i3)
3125 format (1x, "fmt 125", i3)
3126 format (1x, "fmt 126", i3)
3127 format (1x, "fmt 127", i3)
3128 format (1x, "fmt 128", i3)
3129 format (1x, "fmt 129", i3)
3130 format (1x, "fmt 130", i3)
3131 format (1x, "fmt 131", i3)
3132 format (1x, "fmt 132", i3)
3133 format (1x, "fmt 133", i3)
3134 format (1x, "fmt 134", i3)
3135 format (1x, "fmt 135", i3)
3136 format (1x, "fmt 136", i3)
3137 format (1x, "fmt 137", i3)
3138 format (1x, "fmt 138", i3)
3139 format (1x, "fmt 139", i3)
3140 format (1x, "fmt 140", i3)
3141 format (1x, "fmt 141", i3)
3142 format (1x, "fmt 142", i3)
3143 format (1x, "fmt 143", i3)
3144 format (1x, "fmt 144", i3)
3145 format (1x, "fmt 145", i3)
3146 format (1x, "fmt 146", i3)
3147 format (1x, "fmt 147", i3)
3148 format (1x, "fmt 148", i3)
3149 format (1x, "fmt 149", i3)
3150 format (1x, "fmt 150", i3)
3151 format (1x, "fmt 151", i3)
3152 format (1x, "fmt 152", i3)
3153 format (1x, "fmt 153", i3)
3154 format (1x, "fmt 154", i3)
3155 format (1x, "fmt 155", i3)
3156 format (1x, "fmt 156", i3)
3157 format (1x, "fmt 157", i3)
3158 format (1x, "fmt 158", i3)
3159 format (1x, "fmt 159", i3)
3160 format (1x, "fmt 160", i3)
3161 format (1x, "fmt 161", i3)
3162 format (1x, "fmt 162", i3)
3163 format (1x, "fmt 163", i3)
3164 format (1x, "fmt 164", i3)
3165 format (1x, "fmt 165", i3)
3166 format (1x, "fmt 166", i3)
3167 format (1x, "fmt 167", i3)
3168 format (1x, "fmt 168", i3)
3169 format (1x, "fmt 169", i3)
3170 format (1x, "fmt 170", i3)
3171 format (1x, "fmt 171", i3)
3172 format (1x, "fmt 172", i3)
3173 format (1x, "fmt 173", i3)
3174 format (1x, "fmt 174", i3)
3175 format (1x, "fmt 175", i3)
3176 format (1x, "fmt 176", i3)
3177 format (1x, "fmt 177", i3)
3178 format (1x, "fmt 178", i3)
3179 format (1x, "fmt 179", i3)
3180 format (1x, "fmt 180", i3)
3181 format (1x, "fmt 181", i3)
3182 format (1x, "fmt 182", i3)
3183 format (1x, "fmt 183", i3)
3184 format (1x, "fmt 184", i3)
3185 format (1x, "fmt 185", i3)
3186 format (1x, "fmt 186", i3)
3187 format (1x, "fmt 187", i3)
3188 format (1x, "fmt 188", i3)
3189 format (1x, "fmt 189", i3)
3190 format (1x, "fmt 190", i3)
3191 format (1x, "fmt 191", i3)
3192 format (1x, "fmt 192", i3)
3193 format (1x, "fmt 193", i3)
3194 format (1x, "fmt 194", i3)
3195 format (1x, "fmt 195", i3)
3196 format (1x, "fmt 196", i3)
3197 format (1x, "fmt 197", i3)
3198 format (1x, "fmt 198", i3)
3199 format (1x, "fmt 199", i3)
3200 format (1x, "fmt 200", i3)
3201 format (1x, "fmt 201", i3)
3202 format (1x, "fmt 202", i3)
3203 format (1x, "fmt 203", i3)
3204 format (1x, "fmt 204", i3)
3205 format (1x, "fmt 205", i3)
3206 format (1x, "fmt 206", i3)
3207 format (1x, "fmt 207", i3)
3208 format (1x, "fmt 208", i3)
3209 format (1x, "fmt 209", i3)
3210 format (1x, "fmt 210", i3)
3211 format (1x, "fmt 211", i3)
3212 format (1x, "fmt 212", i3)
3213 format (1x, "fmt 213", i3)
3214 format (1x, "fmt 214", i3)
3215 format (1x, "fmt 215", i3)
3216 format (1x, "fmt 216", i3)
3217 format (1x, "fmt 217", i3)
3218 format (1x, "fmt 218", i3)
3219 format (1x, "fmt 219", i3)
3220 format (1x, "fmt 220", i3)
3221 format (1x, "fmt 221", i3)
3222 format (1x, "fmt 222", i3)
3223 format (1x, "fmt 223", i3)
3224 format (1x, "fmt 224", i3)
3225 format (1x, "fmt 225", i3)
3226 format (1x, "fmt 226", i3)
3227 format (1x, "fmt 227", i3)
3228 format (1x, "fmt 228", i3)
3229 format (1x, "fmt 229", i3)
3230 format (1x, "fmt 230", i3)
3231 format (1x, "fmt 231", i3)
3232 format (1x, "fmt 232", i3)
3233 format (1x, "fmt 233", i3)
3234 format (1x, "fmt 234", i3)
3235 format (1x, "fmt 235", i3)
3236 format (1x, "fmt 236", i3)
3237 format (1x, "fmt 237", i3)
3238 format (1x, "fmt 238", i3)
3239 format (1x, "fmt 239", i3)
3240 format (1x, "fmt 240", i3)
3241 format (1x, "fmt 241", i3)
3242 format (1x, "fmt 242", i3)
3243 format (1x, "fmt 243", i3)
3244 format (1x, "fmt 244", i3)
3245 format (1x, "fmt 245", i3)
3246 format (1x, "fmt 246", i3)
3247 format (1x, "fmt 247", i3)
3248 format (1x, "fmt 248", i3)
3249 format (1x, "fmt 249", i3)
3250 format (1x, "fmt 250", i3)
3251 format (1x, "fmt 251", i3)
3252 format (1x, "fmt 252", i3)
3253 format (1x, "fmt 253", i3)
3254 format (1x, "fmt 254", i3)
3255 format (1x, "fmt 255", i3)
3256 format (1x, "fmt 256", i3)
3257 format (1x, "fmt 257", i3)
3258 format (1x, "fmt 258", i3)
3259 format (1x, "fmt 259", i3)
3260 format (1x, "fmt 260", i3)
3261 format (1x, "fmt 261", i3)
3262 format (1x, "fmt 262", i3)
3263 format (1x, "fmt 263", i3)
3264 format (1x, "fmt 264", i3)
3265 format (1x, "fmt 265", i3)
3266 format (1x, "fmt 266", i3)
3267 format (1x, "fmt 267", i3)
3268 format (1x, "fmt 268", i3)
3269 format (1x, "fmt 269", i3)
3270 format (1x, "fmt 270", i3)
3271 format (1x, "fmt 271", i3)
3272 format (1x, "fmt 272", i3)
3273 format (1x, "fmt 273", i3)
3274 format (1x, "fmt 274", i3)
3275 format (1x, "fmt 275", i3)
3276 format (1x, "fmt 276", i3)
3277 format (1x, "fmt 277", i3)
3278 format (1x, "fmt 278", i3)
3279 format (1x, "fmt 279", i3)
3280 format (1x, "fmt 280", i3)
3281 format (1x, "fmt 281", i3)
3282 format (1x, "fmt 282", i3)
3283 format (1x, "fmt 283", i3)
3284 format (1x, "fmt 284", i3)
3285 format (1x, "fmt 285", i3)
3286 format (1x, "fmt 286", i3)
3287 format (1x, "fmt 287", i3)
3288 format (1x, "fmt 288", i3)
3289 format (1x, "fmt 289", i3)
3290 format (1x, "fmt 290", i3)
3291 format (1x, "fmt 291", i3)
3292 format (1x, "fmt 292", i3)
3293 format (1x, "fmt 293", i3)
3294 format (1x, "fmt 294", i3)
3295 format (1x, "fmt 295", i3)
3296 format (1x, "fmt 296", i3)
3297 format (1x, "fmt 297", i3)
3298 format (1x, "fmt 298", i3)
3299 format (1x, "fmt 299", i3)
3300 format (1x, "fmt 300", i3)
end program
subroutine alt(i, *, *, *, *, *, *, *, *, &
    *, *, *, *, *, *, *, *, &
    *, *, *, *, *, *, *, *, &
    *, *, *, *, *, *)
  return i
end subroutine
subroutine e0(k)
  k = 0
  return
  entry e1(k)
  k = 1
  return
  entry e2(k)
  k = 2
  return
  entry e3(k)
  k = 3
  return
  entry e4(k)
  k = 4
  return
  entry e5(k)
  k = 5
  return
  entry e6(k)
  k = 6
  return
  entry e7(k)
  k = 7
  return
  entry e8(k)
  k = 8
  return
  entry e9(k)
  k = 9
  return
  entry e10(k)
  k = 10
  return
  entry e11(k)
  k = 11
  return
  entry e12(k)
  k = 12
  return
  entry e13(k)
  k = 13
  return
  entry e14(k)
  k = 14
  return
  entry e15(k)
  k = 15
  return
  entry e16(k)
  k = 16
  return
  entry e17(k)
  k = 17
  return
  entry e18(k)
  k = 18
  return
  entry e19(k)
  k = 19
  return
  entry e20(k)
  k = 20
  return
  entry e21(k)
  k = 21
  return
  entry e22(k)
  k = 22
  return
  entry e23(k)
  k = 23
  return
  entry e24(k)
  k = 24
  return
  entry e25(k)
  k = 25
  return
  entry e26(k)
  k = 26
  return
  entry e27(k)
  k = 27
  return
  entry e28(k)
  k = 28
  return
  entry e29(k)
  k = 29
  return
  entry e30(k)
  k = 30
  return
  entry e31(k)
  k = 31
  return
  entry e32(k)
  k = 32
  return
  entry e33(k)
  k = 33
  return
  entry e34(k)
  k = 34
  return
  entry e35(k)
  k = 35
  return
  entry e36(k)
  k = 36
  return
  entry e37(k)
  k = 37
  return
  entry e38(k)
  k = 38
  return
  entry e39(k)
  k = 39
  return
  entry e40(k)
  k = 40
  return
  entry e41(k)
  k = 41
  return
  entry e42(k)
  k = 42
  return
  entry e43(k)
  k = 43
  return
  entry e44(k)
  k = 44
  return
  entry e45(k)
  k = 45
  return
  entry e46(k)
  k = 46
  return
  entry e47(k)
  k = 47
  return
  entry e48(k)
  k = 48
  return
  entry e49(k)
  k = 49
  return
  entry e50(k)
  k = 50
  return
  entry e51(k)
  k = 51
  return
  entry e52(k)
  k = 52
  return
  entry e53(k)
  k = 53
  return
  entry e54(k)
  k = 54
  return
  entry e55(k)
  k = 55
  return
  entry e56(k)
  k = 56
  return
  entry e57(k)
  k = 57
  return
  entry e58(k)
  k = 58
  return
  entry e59(k)
  k = 59
  return
  entry e60(k)
  k = 60
  return
  entry e61(k)
  k = 61
  return
  entry e62(k)
  k = 62
  return
  entry e63(k)
  k = 63
  return
  entry e64(k)
  k = 64
  return
  entry e65(k)
  k = 65
  return
  entry e66(k)
  k = 66
  return
  entry e67(k)
  k = 67
  return
  entry e68(k)
  k = 68
  return
  entry e69(k)
  k = 69
  return
  entry e70(k)
  k = 70
  return
end subroutine
