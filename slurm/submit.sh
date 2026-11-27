#!/bin/bash
# 72 parallel jobs (one per day), then combine.sh once they all finish.
jobA=$(sbatch --parsable --partition short --array=1-72 getDay.sh)
sbatch --partition short --dependency=afterany:$jobA combine.sh $jobA
echo "submitted array $jobA"
