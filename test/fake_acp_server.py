#!/usr/bin/env python3
"""Deterministic fake ACP (Agent Client Protocol) stdio server for ERT tests."""

import json
import sys


def send(obj):
    sys.stdout.write(json.dumps(obj, separators=(",", ":")) + "\n")
    sys.stdout.flush()


def read_msg():
    line = sys.stdin.readline()
    if not line:
        return None
    line = line.strip()
    if not line:
        return None
    return json.loads(line)


def send_text(sid, text):
    send({
        "jsonrpc": "2.0",
        "method": "session/update",
        "params": {
            "sessionId": sid,
            "update": {
                "sessionUpdate": "agent_message_chunk",
                "content": {"type": "text", "text": text},
            },
        },
    })


def main():
    next_server_id = 1000
    session_counter = 0
    last_mcp_servers = []
    authenticated_method = None
    client_caps = {}
    recorded_sessions = []

    while True:
        msg = read_msg()
        if msg is None:
            break
        method = msg.get("method")
        req_id = msg.get("id")
        params = msg.get("params") or {}

        if method == "initialize":
            client_caps = params.get("clientCapabilities") or {}
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "result": {
                    "protocolVersion": 1,
                    "agentCapabilities": {
                        "loadSession": True,
                        "sessionCapabilities": {"list": {}},
                    },
                    "agentInfo": {"name": "fake-acp", "version": "1.0.0"},
                    "authMethods": [
                        {"id": "api-key", "name": "API Key"},
                    ],
                },
            })
        elif method == "authenticate":
            authenticated_method = params.get("methodId")
            if authenticated_method == "bad-method":
                send({
                    "jsonrpc": "2.0",
                    "id": req_id,
                    "error": {"code": -32002, "message": "Invalid auth method"},
                })
            else:
                send({"jsonrpc": "2.0", "id": req_id, "result": {}})
        elif method == "session/new":
            session_counter += 1
            sid = f"acp-sess-{session_counter}"
            last_mcp_servers = params.get("mcpServers") or []
            recorded_sessions.append({
                "sessionId": sid,
                "cwd": params.get("cwd", ""),
                "title": f"Session {session_counter}",
            })
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "result": {
                    "sessionId": sid,
                    "modes": {
                        "currentModeId": "code",
                        "availableModes": [
                            {"id": "code", "name": "Code"},
                            {"id": "architect", "name": "Architect"},
                        ],
                    },
                    "models": {
                        "currentModelId": "model-a",
                        "availableModels": [
                            {"modelId": "model-a", "name": "Model A"},
                            {"modelId": "model-b", "name": "Model B"},
                        ],
                    },
                },
            })
        elif method == "session/load":
            sid = params.get("sessionId", "acp-loaded")
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "result": {"sessionId": sid},
            })
        elif method == "session/list":
            cwd = params.get("cwd")
            items = [s for s in recorded_sessions if not cwd or s["cwd"] == cwd]
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "result": {"sessions": items},
            })
        elif method == "session/set_mode":
            sid = params.get("sessionId")
            mode_id = params.get("modeId")
            send({
                "jsonrpc": "2.0",
                "method": "session/update",
                "params": {
                    "sessionId": sid,
                    "update": {
                        "sessionUpdate": "current_mode_update",
                        "currentModeId": mode_id,
                    },
                },
            })
            send({"jsonrpc": "2.0", "id": req_id, "result": {}})
        elif method == "session/set_model":
            send({"jsonrpc": "2.0", "id": req_id, "result": {}})
        elif method == "session/prompt":
            sid = params.get("sessionId", "acp-sess-1")
            prompt_blocks = params.get("prompt") or []
            text = "".join(b.get("text", "") for b in prompt_blocks if isinstance(b, dict))

            if text == "AUTH_INFO":
                send_text(sid, json.dumps({
                    "auth": authenticated_method,
                    "terminalCap": bool(client_caps.get("terminal")),
                }))
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text == "MCP_INFO":
                names = [s.get("name") for s in last_mcp_servers]
                urls = [s.get("url") for s in last_mcp_servers]
                send_text(sid, json.dumps({"names": names, "urls": urls}))
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text == "RAW_OUTPUT_QUIRK":
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "tool_call_update",
                            "toolCallId": "tc-raw",
                            "title": "Vendor shell",
                            "status": "completed",
                            "rawOutput": {"stdout": "vendor-stdout", "exitCode": 0},
                        },
                    },
                })
                send_text(sid, "raw-done")
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text.startswith("TERM:"):
                cmd = text[5:]
                next_server_id += 1
                send({
                    "jsonrpc": "2.0",
                    "id": next_server_id,
                    "method": "terminal/create",
                    "params": {"sessionId": sid, "command": cmd},
                })
                create_resp = read_msg() or {}
                if "error" in create_resp:
                    send_text(sid, f"term-err:{create_resp['error'].get('message', '')}")
                else:
                    tid = create_resp["result"]["terminalId"]
                    next_server_id += 1
                    send({
                        "jsonrpc": "2.0",
                        "id": next_server_id,
                        "method": "terminal/wait_for_exit",
                        "params": {"sessionId": sid, "terminalId": tid},
                    })
                    exit_resp = read_msg() or {}
                    next_server_id += 1
                    send({
                        "jsonrpc": "2.0",
                        "id": next_server_id,
                        "method": "terminal/output",
                        "params": {"sessionId": sid, "terminalId": tid},
                    })
                    out_resp = read_msg() or {}
                    next_server_id += 1
                    send({
                        "jsonrpc": "2.0",
                        "id": next_server_id,
                        "method": "terminal/release",
                        "params": {"sessionId": sid, "terminalId": tid},
                    })
                    read_msg()
                    code = (exit_resp.get("result") or {}).get("exitCode")
                    out = (out_resp.get("result") or {}).get("output", "").strip()
                    send_text(sid, f"term:{code}:{out}")
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text.startswith("TERM_BAD_CWD:"):
                bad_cwd = text[13:]
                next_server_id += 1
                send({
                    "jsonrpc": "2.0",
                    "id": next_server_id,
                    "method": "terminal/create",
                    "params": {"sessionId": sid, "command": "echo hi", "cwd": bad_cwd},
                })
                resp = read_msg() or {}
                if "error" in resp:
                    send_text(sid, f"term-err:{resp['error'].get('message', '')}")
                else:
                    send_text(sid, "unexpected-ok")
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text.startswith("PERM:"):
                next_server_id += 1
                send({
                    "jsonrpc": "2.0",
                    "id": next_server_id,
                    "method": "session/request_permission",
                    "params": {
                        "sessionId": sid,
                        "toolCall": {
                            "toolCallId": "tc-perm",
                            "title": "Run shell command",
                            "kind": "execute",
                            "rawInput": {"command": text[5:]},
                        },
                        "options": [
                            {"optionId": "allow-once", "name": "Allow once", "kind": "allow_once"},
                            {"optionId": "reject-once", "name": "Reject", "kind": "reject_once"},
                        ],
                    },
                })
                resp = read_msg()
                outcome = (resp or {}).get("result", {}).get("outcome", {})
                chosen = outcome.get("optionId", outcome.get("outcome", "unknown"))
                send_text(sid, f"perm:{chosen}")
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text.startswith("READ:"):
                path = text[5:]
                next_server_id += 1
                send({
                    "jsonrpc": "2.0",
                    "id": next_server_id,
                    "method": "fs/read_text_file",
                    "params": {"sessionId": sid, "path": path},
                })
                resp = read_msg() or {}
                reply = (
                    f"err:{resp['error'].get('message', '')}"
                    if "error" in resp
                    else f"read:{resp.get('result', {}).get('content', '')}"
                )
                send_text(sid, reply)
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text.startswith("WRITE:"):
                path, content = text[6:].split("::", 1)
                next_server_id += 1
                send({
                    "jsonrpc": "2.0",
                    "id": next_server_id,
                    "method": "fs/write_text_file",
                    "params": {"sessionId": sid, "path": path, "content": content},
                })
                resp = read_msg() or {}
                reply = "err" if "error" in resp else "wrote:ok"
                send_text(sid, reply)
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
            elif text == "HANG":
                pass
            elif text == "SLOW_CANCEL":
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "tool_call",
                            "toolCallId": "tc-slow",
                            "title": "Waiting",
                            "status": "in_progress",
                        },
                    },
                })
                next_msg = read_msg()
                if next_msg and next_msg.get("method") == "session/cancel":
                    send_text(sid, "cancelled-ok")
                    send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "cancelled"}})
            else:
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "agent_thought_chunk",
                            "content": {"type": "text", "text": "thinking..."},
                        },
                    },
                })
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "tool_call",
                            "toolCallId": "tc-1",
                            "title": "Inspect file",
                            "kind": "read",
                            "status": "in_progress",
                            "rawInput": {"path": "README.org"},
                        },
                    },
                })
                send({
                    "jsonrpc": "2.0",
                    "method": "session/update",
                    "params": {
                        "sessionId": sid,
                        "update": {
                            "sessionUpdate": "tool_call_update",
                            "toolCallId": "tc-1",
                            "title": "Inspect file",
                            "status": "completed",
                        },
                    },
                })
                send_text(sid, "echo:")
                send_text(sid, text)
                send({"jsonrpc": "2.0", "id": req_id, "result": {"stopReason": "end_turn"}})
        elif method == "session/cancel":
            pass
        elif req_id is not None:
            send({
                "jsonrpc": "2.0",
                "id": req_id,
                "error": {"code": -32601, "message": f"Unknown method {method}"},
            })


if __name__ == "__main__":
    main()
