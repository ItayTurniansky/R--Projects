#!/bin/csh
if ($#argv != 2) then
    echo "Wrong format"
    exit 1
endif

set input_path = "$argv[1]"
set output_path = "$argv[2]"

awk 'NR % 4 == 1' "$input_path" > tmp1.txt #seqID
awk 'NR % 4 == 2 { gc = gsub(/G/, "G", $0) + gsub(/C/, "C", $0); total = gsub(/[ACGT]/, "", $0); if (total > 0) printf("%.2f\n", 100 * (gc / total)); else print "0.00"; }' "$input_path" > tmp2.txt #gc percentage

paste tmp1.txt tmp2.txt > "$output_path"

rm -f tmp1.txt tmp2.txt
