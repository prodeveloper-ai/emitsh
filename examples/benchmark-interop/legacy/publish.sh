#!/bin/sh
# Copies a report to the folder that others read: publish.sh TITLE REPORT FOLDER

here=`dirname "$0"`
. "$here/log.sh"
. "$here/names.sh"

name=`names_slug "$1"` || exit 1
cp "$2" "$3/$name.txt"
log_info "published $name.txt"
