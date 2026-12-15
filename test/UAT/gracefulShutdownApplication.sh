#!/bin/sh
# This is part of purebred's user acceptance test suite
pidfile=$1
# pidfile is gone... purebred most likely exited and took the pid with
# it or didn't even start
[ -f "$pidfile" ] || exit 0

# guard against pidfile disappearing between reading and assignment
pid=$(cat "$1") || {
    [ ! -f "$pidfile" ] && exit 0
    exit 1
}
# check if process still exists (could be reassigned to a different
# process though)
kill -0 "$pid" 2> /dev/null || exit 0

# kill process
kill -TERM "$pid" || {
    # It may have exited between the check and SIGTERM
    kill -0 "$pid" 2> /dev/null || exit 0
    exit 1
}
# wait for the process to exit
while kill -0 "$pid" 2>/dev/null; do
    sleep 0.05;
done
