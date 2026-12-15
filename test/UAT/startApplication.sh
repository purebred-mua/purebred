#!/bin/sh
# This is part of purebred's user acceptance test suite

pidfile="$PUREBRED_CONFIG_DIR/purebred.pid"
sh -c 'echo $$ > "$1" || exit; exec purebred' purebred-child "$pidfile"
# we're deliberately not cleaning up the pid file as we leave that up to
# the teardown
