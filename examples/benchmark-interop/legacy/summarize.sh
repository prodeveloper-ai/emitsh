#!/bin/sh
# Writes how many lines each log file of a folder has: summarize.sh FOLDER REPORT

here=`dirname $0`
. $here/log.sh

from=$1
report=$2

log_info "reading $from"
total=0
: > $report
for file in $from/*.log
do
  lines=`count_lines $file`
  echo `basename $file .log` $lines >> $report
  total=`expr $total + $lines`
done
echo total $total >> $report
log_info "wrote $report"
