#!/bin/bash
# combine.sh JOBID: merge the 72 day CSVs, save the array's Slurm timings, run the analysis.
echo "date,key,count" > all.csv
cat day_*.csv >> all.csv
echo "$(ls day_*.csv | wc -l) day files combined into all.csv"

# per-task elapsed seconds and start/end times, for the serial vs parallel comparison
sacct -j $1 -X -n -P --format=JobID,ElapsedRaw,Start,End,State > timing.txt

Rscript ../analysis.R
