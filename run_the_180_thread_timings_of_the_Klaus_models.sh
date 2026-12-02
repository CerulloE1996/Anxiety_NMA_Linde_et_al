#!/bin/bash
## The 180-thread layout timings of the Klaus models, one cell and phase after another, on CPUs 0-179
## Usage: run_the_180_thread_timings_of_the_Klaus_models.sh <phase> <cell> [<cell> ...]
F=/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/code
L=/home/enzocerullo/Documents/Work/PhD_work/Klaus_collab_NMA_work/timings_of_the_180_thread_layouts
mkdir -p $L
phase=$1
shift
for cell in "$@"; do
      echo "$(date '+%d %b %H:%M:%S') $cell $phase starts" >> $L/events_of_the_timings.txt
      /home/enzocerullo/R/R-4.3.3/bin/Rscript $F/time_the_180_thread_layouts_of_the_Klaus_models.R $cell $phase \
            > $L/log_of_${cell}_${phase}.txt 2>&1
      echo "$(date '+%d %b %H:%M:%S') $cell $phase ends, exit $?" >> $L/events_of_the_timings.txt
done
