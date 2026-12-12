#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""A scripted ACP agent for tests. Stdlib only. No network.

Usage: fake-agent.py SCENARIO.jsonl

A scenario is JSONL. Each line is one step:

  {"expect": {"method": "initialize"}}
      Read messages until one matches. Every key in the pattern must be
      equal in the message, compared as nested dicts. The matched message
      is remembered as "last", so a later "reply" can answer it.
  {"reply": {"result": {...}}}       answer "last" with this result
  {"reply": {"error": {...}}}        answer "last" with this error
  {"send": {...}}                    write a raw message (no "jsonrpc" needed)
  {"request": {"method": "...", "params": {...}}, "as": "perm1"}
      send a request with a fresh id; "as" names it for "expect_reply"
  {"expect_reply": "perm1", "match": {...}}
      read until the reply to that request arrives; check "match"
  {"sleep": 0.1}
  {"raw": "text"}                    write raw text (for malformed tests)
  {"stderr": "text"}                 write a line to stderr
  {"stderr_raw": "text"}             write to stderr without a newline
  {"exit": 0}                        exit with this code

Strings in a step may contain "$SID" (replaced by the "sessionId" value of
the last session/new reply). At the end, the agent waits for EOF on stdin.
A failed expectation exits with status 3 and a message on stderr.
"""

import json
import sys
import time

SID = "sess_fake_1"


def out(msg):
    msg.setdefault("jsonrpc", "2.0")
    sys.stdout.write(json.dumps(msg, separators=(",", ":")) + "\n")
    sys.stdout.flush()


def subst(value):
    if isinstance(value, str):
        return value.replace("$SID", SID)
    if isinstance(value, list):
        return [subst(v) for v in value]
    if isinstance(value, dict):
        return {k: subst(v) for k, v in value.items()}
    return value


def matches(pattern, value):
    if isinstance(pattern, dict):
        return isinstance(value, dict) and all(
            k in value and matches(v, value[k]) for k, v in pattern.items())
    return pattern == value


def read():
    line = sys.stdin.readline()
    if not line:
        fail("unexpected EOF")
    if line.strip() == "":
        return read()
    return json.loads(line)


def fail(text):
    sys.stderr.write("fake-agent: " + text + "\n")
    sys.stderr.flush()
    sys.exit(3)


def main():
    steps = [json.loads(l) for l in open(sys.argv[1]) if l.strip()]
    last = None
    ids = {}
    next_id = 1000
    for step in steps:
        step = subst(step)
        if "expect" in step:
            while True:
                msg = read()
                if matches(step["expect"], msg):
                    last = msg
                    break
                if "method" in msg and "id" in msg and step.get("strict"):
                    fail("unexpected request: " + json.dumps(msg))
        elif "reply" in step:
            reply = {"id": last["id"]}
            reply.update(step["reply"])
            out(reply)
        elif "send" in step:
            out(step["send"])
        elif "request" in step:
            req = {"id": next_id, **step["request"]}
            ids[step.get("as", str(next_id))] = next_id
            next_id += 1
            out(req)
        elif "expect_reply" in step:
            want = ids[step["expect_reply"]]
            while True:
                msg = read()
                if msg.get("id") == want and "method" not in msg:
                    if not matches(step.get("match", {}), msg):
                        fail("reply mismatch: " + json.dumps(msg))
                    break
        elif "sleep" in step:
            time.sleep(step["sleep"])
        elif "raw" in step:
            sys.stdout.write(step["raw"])
            sys.stdout.flush()
        elif "stderr" in step:
            sys.stderr.write(step["stderr"] + "\n")
            sys.stderr.flush()
        elif "stderr_raw" in step:
            sys.stderr.write(step["stderr_raw"])
            sys.stderr.flush()
        elif "exit" in step:
            sys.exit(step["exit"])
        else:
            fail("unknown step: " + json.dumps(step))
    # Wait for the client to close stdin.
    for _ in sys.stdin:
        pass


if __name__ == "__main__":
    main()
