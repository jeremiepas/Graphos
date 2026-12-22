#!/usr/bin/env python3
"""A language server that advertises no capability (lsp-unusable-server).

It speaks JSON-RPC over stdio with Content-Length framing, answers
`initialize` with `{"capabilities": {}}` and a `serverInfo`, answers
`shutdown` with null, exits on `exit` or end of input, and ignores every
other message. It reproduces typescript-language-server running without a
5.x/6.x `typescript` package: the session starts, nothing is advertised.
"""
import json
import sys


def read_message(stream):
    length = None
    while True:
        line = stream.readline()
        if not line:
            return None
        line = line.strip()
        if not line:
            break
        name, _, value = line.decode("ascii").partition(":")
        if name.lower() == "content-length":
            length = int(value.strip())
    if length is None:
        return None
    return json.loads(stream.read(length))


def send(stream, payload):
    body = json.dumps(payload).encode("utf-8")
    stream.write(b"Content-Length: %d\r\n\r\n" % len(body))
    stream.write(body)
    stream.flush()


def main():
    stdin, stdout = sys.stdin.buffer, sys.stdout.buffer
    while True:
        msg = read_message(stdin)
        if msg is None:
            return
        method = msg.get("method")
        if method == "initialize":
            send(stdout, {"jsonrpc": "2.0", "id": msg["id"], "result": {
                "capabilities": {},
                "serverInfo": {"name": "capless-fake-server", "version": "0.0.1"}}})
        elif method == "shutdown":
            send(stdout, {"jsonrpc": "2.0", "id": msg["id"], "result": None})
        elif method == "exit":
            return
        elif "id" in msg and method is not None:
            send(stdout, {"jsonrpc": "2.0", "id": msg["id"], "error": {
                "code": -32601, "message": "method not found: " + method}})


if __name__ == "__main__":
    main()
