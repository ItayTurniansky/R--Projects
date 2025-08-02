#!/bin/csh
if ($#argv != 2) then
    echo "Wrong format"
    exit 1
endif

set input_path = "$argv[1]"
set output_path = "$argv[2]"

awk 'NR % 4 == 1' "$input_path" > tmp1.txt #seqID
awk 'NR % 4 == 2' "$input_path" > tmp2.txt #seq
awk 'NR % 4 == 0' "$input_path" > tmp3.txt #quality

paste tmp1.txt tmp2.txt tmp3.txt > "$output_path"

rm -f tmp1.txt tmp2.txt tmp3.txt
