#!/bin/bash

# ChrysaLisp network link loopback test: two sessions of ten nodes on this
# machine, each alone, -a, so neither joins the machine's mesh and the link
# between them is the one under test. Each session stops itself, the
# client's when its test is done and the server's when the client it served
# has gone, so neither is stopped from outside: stop.sh would stop every
# node of the machine, a desktop of the user's too.

# 1. The server, in the background, listening on :4567 once its nodes are up
./run_tui.sh -a -n 10 -s tests/net/srv_loopback.lisp > tests/net/server.log 2>&1 &
SRV_PID=$!

# 2. Wait for its port to open
for i in {1..300}; do
	if lsof -i :4567 > /dev/null 2>&1; then
		break
	fi
	sleep 0.1
done

# 3. The client, which links to it and says how the test went
./run_tui.sh -a -n 10 -s tests/net/cli_loopback.lisp
STATUS=$?

# 4. The server ends as the client's nodes go
wait $SRV_PID
exit $STATUS
