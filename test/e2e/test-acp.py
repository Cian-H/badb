#!/usr/bin/env python3
"""End-to-end tests for badb's ACP server, client, transports, and subagents."""

import json
import os
import re
import socket
import subprocess
import sys
import tempfile
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

ROOT_DIR = os.path.abspath(os.path.join(os.path.dirname(__file__), "../.."))
BADB_BIN = os.path.join(ROOT_DIR, "scripts/badb")


class SmartMockEndpoint:
    def __init__(self):
        self.requests = []
        self.lock = threading.Lock()
        self.server = None
        self.thread = None
        self.port = None

    def start(self):
        parent = self

        class Handler(BaseHTTPRequestHandler):
            def log_message(self, format, *args):
                pass

            def do_GET(self):
                if self.path.endswith("/models"):
                    body = json.dumps({
                        "object": "list",
                        "data": [{"id": "fake-model", "object": "model", "created": 0, "owned_by": "test"}],
                    }).encode()
                    self.send_response(200)
                    self.send_header("Content-Type", "application/json")
                    self.send_header("Content-Length", str(len(body)))
                    self.end_headers()
                    self.wfile.write(body)
                else:
                    self.send_response(404)
                    self.end_headers()

            def do_POST(self):
                length = int(self.headers.get("Content-Length", 0))
                raw = self.rfile.read(length)
                req = json.loads(raw.decode())
                with parent.lock:
                    parent.requests.append(req)
                resp = parent._handle_chat(req)
                body = json.dumps(resp).encode()
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

        self.server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        self.port = self.server.server_address[1]
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()
        return f"http://127.0.0.1:{self.port}/v1"

    def stop(self):
        if self.server:
            self.server.shutdown()
            self.server.server_close()

    def _msg(self, content=None, tool_calls=None):
        msg = {"role": "assistant"}
        if content is not None:
            msg["content"] = content
        if tool_calls is not None:
            msg["tool_calls"] = tool_calls
        return {
            "id": "mock-1",
            "object": "chat.completion",
            "created": 0,
            "model": "fake-model",
            "choices": [{
                "index": 0,
                "message": msg,
                "finish_reason": "tool_calls" if tool_calls else "stop",
            }],
            "usage": {"prompt_tokens": 10, "completion_tokens": 5, "total_tokens": 15},
        }

    def _tc(self, call_id, name, args):
        return {
            "id": call_id,
            "type": "function",
            "function": {"name": name, "arguments": json.dumps(args)},
        }

    def _handle_chat(self, req):
        msgs = req.get("messages", [])
        last_user_idx = -1
        for i, m in enumerate(msgs):
            if m.get("role") == "user":
                last_user_idx = i
        if last_user_idx == -1:
            return self._msg("no user message")

        user_text = msgs[last_user_idx].get("content", "")
        if isinstance(user_text, list):
            user_text = " ".join(b.get("text", "") for b in user_text if isinstance(b, dict))
        after_user = msgs[last_user_idx + 1:]
        tool_msgs = [m for m in after_user if m.get("role") == "tool"]

        if user_text.startswith("STEERED:"):
            return self._msg(f"SAW_STEER:{user_text}")

        if user_text.startswith("ECHO:"):
            return self._msg(user_text[5:].strip())

        if user_text == "MULTI_TURN_CHECK":
            count = sum(1 for m in msgs if m.get("role") == "user")
            return self._msg(f"USER_TURNS={count}")

        if user_text.startswith("USE_TOOL_READ:"):
            path = user_text.split(":", 1)[1].strip()
            if not tool_msgs:
                return self._msg(tool_calls=[self._tc("tc_1", "read_file", {"path": path})])
            return self._msg(f"TOOL_RESULT:{tool_msgs[-1].get('content', '')}")

        if user_text.startswith("USE_TOOL_WRITE:"):
            path, data = user_text.split(":", 1)[1].strip().split("|", 1)
            if not tool_msgs:
                return self._msg(tool_calls=[self._tc("tc_w1", "write_file", {"path": path.strip(), "content": data})])
            return self._msg(f"WRITE_RESULT:{tool_msgs[-1].get('content', '')}")

        if user_text.startswith("USE_SUBAGENT_INVESTIGATE:"):
            sub_prompt = user_text.split(":", 1)[1].strip()
            if not tool_msgs:
                return self._msg(tool_calls=[self._tc("tc_inv", "investigate", {"prompt": sub_prompt})])
            return self._msg(f"INVESTIGATE_DONE:{tool_msgs[-1].get('content', '')}")

        if user_text.startswith("USE_SUBAGENT_PARALLEL:"):
            p1, p2 = [x.strip() for x in user_text.split(":", 1)[1].split("|", 1)]
            if not tool_msgs:
                return self._msg(tool_calls=[self._tc("tc_par", "investigate_parallel", {"queries": [p1, p2]})])
            return self._msg(f"PARALLEL_DONE:{tool_msgs[-1].get('content', '')}")

        if user_text.startswith("USE_REMOTE_SPAWN:"):
            rest = user_text.split(":", 1)[1].strip()
            cmd_json, sub_prompt = rest.split("|", 1)
            cmd = json.loads(cmd_json.strip())
            if not tool_msgs:
                return self._msg(tool_calls=[self._tc("tc_rspawn", "remote_subagent", {
                    "transport": "spawn",
                    "command": cmd,
                    "prompt": sub_prompt.strip(),
                })])
            return self._msg(f"REMOTE_SPAWN_DONE:{tool_msgs[-1].get('content', '')}")

        if user_text.startswith("USE_REMOTE_TCP:"):
            rest = user_text.split(":", 1)[1].strip()
            host, port_s, sub_prompt = rest.split("|", 2)
            if not tool_msgs:
                return self._msg(tool_calls=[self._tc("tc_rtcp", "remote_subagent", {
                    "transport": "tcp",
                    "host": host.strip(),
                    "port": int(port_s.strip()),
                    "prompt": sub_prompt.strip(),
                })])
            return self._msg(f"REMOTE_TCP_DONE:{tool_msgs[-1].get('content', '')}")

        if user_text.startswith("USE_REMOTE_UNIX:"):
            rest = user_text.split(":", 1)[1].strip()
            sock_path, sub_prompt = rest.split("|", 1)
            if not tool_msgs:
                return self._msg(tool_calls=[self._tc("tc_runix", "remote_subagent", {
                    "transport": "unix",
                    "socket_path": sock_path.strip(),
                    "prompt": sub_prompt.strip(),
                })])
            return self._msg(f"REMOTE_UNIX_DONE:{tool_msgs[-1].get('content', '')}")

        if user_text == "SLOW_LOOP":
            time.sleep(0.3)
            if len(tool_msgs) >= 10:
                return self._msg("SLOW_LOOP_FINISHED")
            return self._msg(tool_calls=[self._tc(f"tc_slow_{len(tool_msgs)}", "read_file", {"path": "nonexistent_slow.txt"})])

        return self._msg(f"DEFAULT:{user_text}")


class AcpConnection:
    def __init__(self, rfile, wfile, proc=None, sock=None):
        self.rfile = rfile
        self.wfile = wfile
        self.proc = proc
        self.sock = sock
        self.next_id = 1
        self.notifications = []
        self.permission_requests = []
        self.permission_decision = "allow"

    @classmethod
    def spawn(cls, args, env=None, cwd=None):
        merged_env = os.environ.copy()
        if env:
            merged_env.update(env)
        proc = subprocess.Popen(
            args,
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            bufsize=1,
            env=merged_env,
            cwd=cwd or ROOT_DIR,
        )
        return cls(proc.stdout, proc.stdin, proc=proc)

    @classmethod
    def connect_tcp(cls, host, port):
        s = socket.create_connection((host, port), timeout=30)
        return cls(s.makefile("r", encoding="utf-8"), s.makefile("w", encoding="utf-8", buffering=1), sock=s)

    @classmethod
    def connect_unix(cls, path):
        s = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
        s.settimeout(30)
        s.connect(path)
        return cls(s.makefile("r", encoding="utf-8"), s.makefile("w", encoding="utf-8", buffering=1), sock=s)

    def send_raw(self, text):
        self.wfile.write(text + "\n")
        self.wfile.flush()

    def notify(self, method, params=None):
        frame = {"jsonrpc": "2.0", "method": method, "params": params or {}}
        self.send_raw(json.dumps(frame))

    def send_request(self, method, params=None):
        req_id = self.next_id
        self.next_id += 1
        frame = {"jsonrpc": "2.0", "id": req_id, "method": method, "params": params or {}}
        self.send_raw(json.dumps(frame))
        return req_id

    def read_next_frame(self, timeout=30):
        deadline = time.time() + timeout
        while time.time() < deadline:
            line = self.rfile.readline()
            if not line:
                raise EOFError("ACP connection closed while reading frame")
            line = line.strip()
            if not line:
                continue
            return json.loads(line)
        raise TimeoutError("Timed out reading frame")

    def wait_response(self, req_id, timeout=60):
        deadline = time.time() + timeout
        while time.time() < deadline:
            msg = self.read_next_frame(timeout=max(1, deadline - time.time()))
            if "id" in msg and "method" not in msg and msg["id"] == req_id:
                return msg
            if "id" in msg and "method" in msg:
                if msg["method"] == "session/request_permission":
                    self.permission_requests.append(msg)
                    opt = "allow" if self.permission_decision == "allow" else "reject"
                    resp = {
                        "jsonrpc": "2.0",
                        "id": msg["id"],
                        "result": {"outcome": {"outcome": "selected", "optionId": opt}},
                    }
                    self.send_raw(json.dumps(resp))
                else:
                    resp = {
                        "jsonrpc": "2.0",
                        "id": msg["id"],
                        "error": {"code": -32601, "message": f"unknown method: {msg['method']}"},
                    }
                    self.send_raw(json.dumps(resp))
            elif "method" in msg:
                self.notifications.append(msg)
        raise TimeoutError(f"Timed out waiting for response id={req_id}")

    def request(self, method, params=None, timeout=60):
        req_id = self.send_request(method, params)
        return self.wait_response(req_id, timeout=timeout)

    def initialize(self):
        return self.request("initialize", {
            "protocolVersion": 1,
            "clientCapabilities": {},
            "clientInfo": {"name": "acp-test", "version": "1.0"},
        })

    def new_session(self, cwd=ROOT_DIR, **extra):
        params = {"cwd": cwd, "mcpServers": []}
        params.update(extra)
        resp = self.request("session/new", params)
        assert "result" in resp, f"session/new failed: {resp}"
        return resp["result"]["sessionId"]

    def prompt(self, session_id, text, timeout=60):
        self.notifications.clear()
        self.permission_requests.clear()
        return self.request("session/prompt", {
            "sessionId": session_id,
            "prompt": [{"type": "text", "text": text}],
        }, timeout=timeout)

    def collected_text(self):
        chunks = []
        for n in self.notifications:
            if n.get("method") == "session/update":
                upd = n.get("params", {}).get("update", {})
                if upd.get("sessionUpdate") == "agent_message_chunk":
                    chunks.append(upd.get("content", {}).get("text", ""))
        return "".join(chunks)

    def tool_calls(self):
        return [
            n["params"]["update"]
            for n in self.notifications
            if n.get("method") == "session/update"
            and n.get("params", {}).get("update", {}).get("sessionUpdate") in ("tool_call", "tool_call_update")
        ]

    def close(self):
        for stream in (self.wfile, self.rfile, self.sock):
            if stream:
                try:
                    stream.close()
                except Exception:
                    pass
        if self.proc:
            try:
                self.proc.terminate()
                self.proc.wait(timeout=5)
            except Exception:
                try:
                    self.proc.kill()
                except Exception:
                    pass


def run_tests():
    mock = SmartMockEndpoint()
    endpoint = mock.start()
    env = {"BADB_MODEL_ENDPOINT": endpoint, "BADB_MODEL_NAME": "fake-model"}
    results = []

    def check(name, fn):
        t0 = time.time()
        try:
            fn()
            dt = time.time() - t0
            print(f"  PASS [{dt:.2f}s] {name}", flush=True)
            results.append((name, True, None))
        except Exception as e:
            dt = time.time() - t0
            print(f"  FAIL [{dt:.2f}s] {name}: {e}", flush=True)
            results.append((name, False, str(e)))

    with tempfile.TemporaryDirectory(prefix="badb-acp-e2e-") as tmpdir:
        sample_file = os.path.join(tmpdir, "hello.txt")
        with open(sample_file, "w") as f:
            f.write("SECRET_FILE_CONTENT_42\n")

        def test_stdio_basic():
            c = AcpConnection.spawn([BADB_BIN, "acp"], env=env, cwd=tmpdir)
            try:
                uninit = c.request("session/prompt", {"sessionId": "sess_nope", "prompt": []})
                assert uninit["error"]["code"] == -32600, f"expected -32600, got {uninit}"
                init = c.initialize()
                assert init["result"]["protocolVersion"] == 1
                assert init["result"]["agentInfo"]["name"] == "badb"
                auth = c.request("authenticate", {})
                assert "result" in auth
                sid = c.new_session(cwd=tmpdir)
                mode = c.request("session/set_mode", {"sessionId": sid, "modeId": "default"})
                assert "result" in mode
                bad_mode = c.request("session/set_mode", {"sessionId": sid, "modeId": "invalid"})
                assert bad_mode["error"]["code"] == -32602
                unk_prompt = c.request("session/prompt", {"sessionId": "sess_nope", "prompt": []})
                assert unk_prompt["error"]["code"] == -32002
                assert unk_prompt["error"]["data"]["sessionId"] == "sess_nope"
                res = c.prompt(sid, "ECHO: hello acp stdio")
                assert res["result"]["stopReason"] == "end_turn"
                assert "hello acp stdio" in c.collected_text()
            finally:
                c.close()

        def test_tcp_ephemeral():
            merged_env = os.environ.copy()
            merged_env.update(env)
            srv = subprocess.Popen(
                [BADB_BIN, "acp", "--listen=tcp://127.0.0.1:0"],
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.PIPE,
                text=True,
                env=merged_env,
                cwd=tmpdir,
            )
            try:
                line = srv.stderr.readline()
                m = re.search(r"tcp://127\.0\.0\.1:(\d+)", line)
                assert m, f"expected listening port on stderr, got: {line!r}"
                port = int(m.group(1))
                c = AcpConnection.connect_tcp("127.0.0.1", port)
                try:
                    c.initialize()
                    sid = c.new_session(cwd=tmpdir)
                    res = c.prompt(sid, "ECHO: hello tcp")
                    assert res["result"]["stopReason"] == "end_turn"
                    assert "hello tcp" in c.collected_text()
                finally:
                    c.close()
            finally:
                srv.terminate()
                srv.wait(timeout=5)

        def test_unix_transport():
            sock_path = os.path.join(tmpdir, "badb-acp.sock")
            merged_env = os.environ.copy()
            merged_env.update(env)
            srv = subprocess.Popen(
                [BADB_BIN, "acp", f"--listen=unix://{sock_path}"],
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.PIPE,
                text=True,
                env=merged_env,
                cwd=tmpdir,
            )
            try:
                line = srv.stderr.readline()
                assert "listening on unix://" in line, f"expected unix path on stderr, got: {line!r}"
                c = AcpConnection.connect_unix(sock_path)
                try:
                    c.initialize()
                    sid = c.new_session(cwd=tmpdir)
                    res = c.prompt(sid, "ECHO: hello unix")
                    assert res["result"]["stopReason"] == "end_turn"
                    assert "hello unix" in c.collected_text()
                finally:
                    c.close()
            finally:
                srv.terminate()
                srv.wait(timeout=5)

        def test_tool_allow():
            c = AcpConnection.spawn([BADB_BIN, "acp", "--permission=allow"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                sid = c.new_session(cwd=tmpdir)
                res = c.prompt(sid, f"USE_TOOL_READ: {sample_file}")
                assert res["result"]["stopReason"] == "end_turn"
                assert "SECRET_FILE_CONTENT_42" in c.collected_text()
                tcs = c.tool_calls()
                assert any(t.get("sessionUpdate") == "tool_call" for t in tcs)
                assert any(t.get("sessionUpdate") == "tool_call_update" and t.get("status") == "completed" for t in tcs)
            finally:
                c.close()

        def test_permission_ask():
            c = AcpConnection.spawn([BADB_BIN, "acp", "--permission=ask"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                sid = c.new_session(cwd=tmpdir)
                c.permission_decision = "allow"
                res1 = c.prompt(sid, f"USE_TOOL_READ: {sample_file}")
                assert res1["result"]["stopReason"] == "end_turn"
                assert len(c.permission_requests) >= 1
                assert "SECRET_FILE_CONTENT_42" in c.collected_text()

                denied_file = os.path.join(tmpdir, "should_not_exist.txt")
                c.permission_decision = "reject"
                res2 = c.prompt(sid, f"USE_TOOL_WRITE: {denied_file} | nope")
                assert res2["result"]["stopReason"] == "end_turn"
                assert len(c.permission_requests) >= 1
                assert not os.path.exists(denied_file)
                assert "denied" in c.collected_text().lower()
            finally:
                c.close()

        def test_cancel():
            c = AcpConnection.spawn([BADB_BIN, "acp"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                sid = c.new_session(cwd=tmpdir)
                req_id = c.send_request("session/prompt", {
                    "sessionId": sid,
                    "prompt": [{"type": "text", "text": "SLOW_LOOP"}],
                })
                time.sleep(0.6)
                c.notify("session/cancel", {"sessionId": sid})
                resp = c.wait_response(req_id, timeout=30)
                assert resp["result"]["stopReason"] == "cancelled"
            finally:
                c.close()

        def test_steer():
            c = AcpConnection.spawn([BADB_BIN, "acp"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                sid = c.new_session(cwd=tmpdir)
                req_id = c.send_request("session/prompt", {
                    "sessionId": sid,
                    "prompt": [{"type": "text", "text": "SLOW_LOOP"}],
                })
                time.sleep(0.5)
                c.notify("session/steer", {"sessionId": sid, "message": "STEERED: stop now"})
                resp = c.wait_response(req_id, timeout=30)
                assert resp["result"]["stopReason"] == "end_turn"
                assert "SAW_STEER:STEERED: stop now" in c.collected_text()
            finally:
                c.close()

        def test_multi_session():
            c = AcpConnection.spawn([BADB_BIN, "acp"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                s1 = c.new_session(cwd=tmpdir)
                s2 = c.new_session(cwd=tmpdir)
                c.prompt(s1, "MULTI_TURN_CHECK")
                assert "USER_TURNS=1" in c.collected_text()
                c.prompt(s1, "MULTI_TURN_CHECK")
                assert "USER_TURNS=2" in c.collected_text()
                c.prompt(s2, "MULTI_TURN_CHECK")
                assert "USER_TURNS=1" in c.collected_text()
            finally:
                c.close()

        def test_local_subagent():
            c = AcpConnection.spawn([BADB_BIN, "acp", "--permission=allow"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                sid = c.new_session(cwd=tmpdir)
                res = c.prompt(sid, f"USE_SUBAGENT_INVESTIGATE: USE_TOOL_READ: {sample_file}", timeout=90)
                assert res["result"]["stopReason"] == "end_turn"
                txt = c.collected_text()
                assert "INVESTIGATE_DONE:" in txt and "SECRET_FILE_CONTENT_42" in txt
            finally:
                c.close()

        def test_parallel_subagents():
            c = AcpConnection.spawn([BADB_BIN, "acp", "--permission=allow"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                sid = c.new_session(cwd=tmpdir)
                res = c.prompt(sid, "USE_SUBAGENT_PARALLEL: ECHO: alpha | ECHO: beta", timeout=90)
                assert res["result"]["stopReason"] == "end_turn"
                txt = c.collected_text()
                assert "PARALLEL_DONE:" in txt and "alpha" in txt and "beta" in txt
            finally:
                c.close()

        def test_remote_subagent_spawn():
            c = AcpConnection.spawn([BADB_BIN, "acp", "--permission=allow"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                sid = c.new_session(cwd=tmpdir)
                cmd_json = json.dumps([BADB_BIN, "acp", "--permission=allow"])
                res = c.prompt(sid, f"USE_REMOTE_SPAWN: {cmd_json} | USE_TOOL_READ: {sample_file}", timeout=120)
                assert res["result"]["stopReason"] == "end_turn"
                txt = c.collected_text()
                assert "REMOTE_SPAWN_DONE:" in txt and "SECRET_FILE_CONTENT_42" in txt
            finally:
                c.close()

        def test_remote_subagent_tcp():
            merged_env = os.environ.copy()
            merged_env.update(env)
            remote_srv = subprocess.Popen(
                [BADB_BIN, "acp", "--listen=tcp://127.0.0.1:0", "--permission=allow"],
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.PIPE,
                text=True,
                env=merged_env,
                cwd=tmpdir,
            )
            try:
                line = remote_srv.stderr.readline()
                m = re.search(r"tcp://127\.0\.0\.1:(\d+)", line)
                assert m, f"expected TCP port on stderr, got: {line!r}"
                port = int(m.group(1))
                c = AcpConnection.spawn([BADB_BIN, "acp", "--permission=allow"], env=env, cwd=tmpdir)
                try:
                    c.initialize()
                    sid = c.new_session(cwd=tmpdir)
                    res = c.prompt(sid, f"USE_REMOTE_TCP: 127.0.0.1 | {port} | USE_TOOL_READ: {sample_file}", timeout=90)
                    assert res["result"]["stopReason"] == "end_turn"
                    txt = c.collected_text()
                    assert "REMOTE_TCP_DONE:" in txt and "SECRET_FILE_CONTENT_42" in txt
                finally:
                    c.close()
            finally:
                remote_srv.terminate()
                remote_srv.wait(timeout=5)

        def test_remote_subagent_unix():
            sock_path = os.path.join(tmpdir, "remote-sub.sock")
            merged_env = os.environ.copy()
            merged_env.update(env)
            remote_srv = subprocess.Popen(
                [BADB_BIN, "acp", f"--listen=unix://{sock_path}", "--permission=allow"],
                stdin=subprocess.DEVNULL,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.PIPE,
                text=True,
                env=merged_env,
                cwd=tmpdir,
            )
            try:
                line = remote_srv.stderr.readline()
                assert "listening on unix://" in line, f"expected unix path on stderr, got: {line!r}"
                c = AcpConnection.spawn([BADB_BIN, "acp", "--permission=allow"], env=env, cwd=tmpdir)
                try:
                    c.initialize()
                    sid = c.new_session(cwd=tmpdir)
                    res = c.prompt(sid, f"USE_REMOTE_UNIX: {sock_path} | USE_TOOL_READ: {sample_file}", timeout=90)
                    assert res["result"]["stopReason"] == "end_turn"
                    txt = c.collected_text()
                    assert "REMOTE_UNIX_DONE:" in txt and "SECRET_FILE_CONTENT_42" in txt
                finally:
                    c.close()
            finally:
                remote_srv.terminate()
                remote_srv.wait(timeout=5)

        def test_nested_2hop_subagent():
            c = AcpConnection.spawn([BADB_BIN, "acp", "--permission=allow"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                sid = c.new_session(cwd=tmpdir)
                cmd_json = json.dumps([BADB_BIN, "acp", "--permission=allow"])
                res = c.prompt(sid, f"USE_REMOTE_SPAWN: {cmd_json} | USE_SUBAGENT_INVESTIGATE: USE_TOOL_READ: {sample_file}", timeout=120)
                assert res["result"]["stopReason"] == "end_turn"
                txt = c.collected_text()
                assert "REMOTE_SPAWN_DONE:" in txt and "INVESTIGATE_DONE:" in txt and "SECRET_FILE_CONTENT_42" in txt
            finally:
                c.close()

        def test_malformed_json_resilience():
            c = AcpConnection.spawn([BADB_BIN, "acp"], env=env, cwd=tmpdir)
            try:
                c.initialize()
                c.send_raw("")
                c.send_raw("{not valid json")
                err = c.read_next_frame(timeout=10)
                assert err["error"]["code"] == -32700, f"expected -32700 parse error, got {err}"
                sid = c.new_session(cwd=tmpdir)
                res = c.prompt(sid, "ECHO: survived")
                assert res["result"]["stopReason"] == "end_turn"
                assert "survived" in c.collected_text()
            finally:
                c.close()

        print("=== E2E Test Suite: ACP & Subagents ===", flush=True)
        check("1. Stdio transport & ACP lifecycle/errors", test_stdio_basic)
        check("2. TCP transport with ephemeral port discovery", test_tcp_ephemeral)
        check("3. Unix socket transport with stderr discovery", test_unix_transport)
        check("4. Tool execution over ACP (--permission=allow)", test_tool_allow)
        check("5. Permission ask flow (--permission=ask allow & reject)", test_permission_ask)
        check("6. Mid-turn cancellation (session/cancel)", test_cancel)
        check("7. Mid-turn steering (session/steer)", test_steer)
        check("8. Multi-turn & multi-session isolation", test_multi_session)
        check("9. Local ACP subagent (investigate -> tool_call)", test_local_subagent)
        check("10. Parallel local ACP subagents (investigate_parallel)", test_parallel_subagents)
        check("11. Remote ACP subagent via spawn (badb -> badb acp)", test_remote_subagent_spawn)
        check("12. Remote ACP subagent via TCP (badb -> badb acp --listen=tcp)", test_remote_subagent_tcp)
        check("13. Remote ACP subagent via Unix (badb -> badb acp --listen=unix)", test_remote_subagent_unix)
        check("14. 2-hop nested ACP subagent (badb -> badb -> badb)", test_nested_2hop_subagent)
        check("15. Blank line & malformed JSON resilience (-32700)", test_malformed_json_resilience)

    mock.stop()
    passed = sum(1 for _, ok, _ in results if ok)
    failed = sum(1 for _, ok, _ in results if not ok)
    print(f"ACP E2E Summary: {passed} passed, {failed} failed", flush=True)
    return 0 if failed == 0 else 1


if __name__ == "__main__":
    sys.exit(run_tests())
