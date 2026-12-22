"""Integration tests for RPC steering and follow-up delivery.

The fake curl process saves each request as request-N.json and creates
call-N.ready, then waits for a non-empty release-N file before writing its
response. Tests use that ready/release handshake to pause model calls, inspect
queued requests, and release turns deterministically.
"""

import base64
import json
import os
from pathlib import Path
import queue
import shlex
import signal
import subprocess
import tempfile
import threading
import time
import unittest


ROOT = Path(__file__).resolve().parents[1]
BINARY = ROOT / "_build" / "default" / "bin" / "main.exe"


class SteeringRpcTest(unittest.TestCase):
    def setUp(self):
        self.temp = tempfile.TemporaryDirectory(prefix="ocaml-agent-steering-")
        self.directory = Path(self.temp.name)
        self.session_dir = self.directory / "sessions"
        self.session_dir.mkdir()
        self.models = self.directory / "models.json"
        self.models.write_text(json.dumps({
            "providers": {
                "ninfer-jupiter": {
                    "baseUrl": "http://127.0.0.1:9/v1",
                    "apiKey": "local",
                    "models": [{
                        "id": "nemochonk-nano",
                        "input": ["text", "image"],
                    }],
                }
            }
        }))
        self.curl = self.directory / "fake-curl"
        self.curl.write_text(self.fake_curl_script())
        self.curl.chmod(0o755)
        self.env = os.environ.copy()
        self.env["CURL"] = str(self.curl)
        self.env["OCAML_AGENT_CONFIG"] = ""
        self.process = None
        self.output = queue.Queue()
        self.stderr_lines = []
        self.transcript = []
        self.reader = None
        self.error_reader = None

    def tearDown(self):
        for number in (1, 2, 3):
            (self.directory / f"release-{number}").write_text("release")
        if self.process is not None:
            if self.process.stdin and not self.process.stdin.closed:
                self.process.stdin.close()
            try:
                self.process.wait(timeout=3)
            except subprocess.TimeoutExpired:
                try:
                    os.killpg(self.process.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                self.process.wait(timeout=3)
        if self.reader is not None:
            self.reader.join(timeout=1)
        if self.error_reader is not None:
            self.error_reader.join(timeout=1)
        for stream in (
            self.process.stdout if self.process is not None else None,
            self.process.stderr if self.process is not None else None,
        ):
            if stream is not None and not stream.closed:
                stream.close()
        self.temp.cleanup()

    def fake_curl_script(self):
        directory = shlex.quote(str(self.directory))
        tool_response = (
            '{"choices":[{"message":{"role":"assistant","content":"",'
            '"tool_calls":[{"id":"call-1","function":{"name":"nope",'
            '"arguments":{}}}]}}]}'
        )
        return f"""#!/bin/sh
out=
request=
while [ $# -gt 0 ]; do
  case "$1" in
    --output) out=$2; shift 2 ;;
    --data-binary) request=${{2#@}}; shift 2 ;;
    *) shift ;;
  esac
done
dir={directory}
count=0
if [ -f "$dir/count" ]; then count=$(cat "$dir/count"); fi
count=$((count + 1))
printf '%s' "$count" > "$dir/count"
if [ -n "$request" ]; then
  cat "$request" > "$dir/request-$count.json"
else
  cat > "$dir/request-$count.json"
fi
printf 'ready' > "$dir/call-$count.ready"
while [ ! -s "$dir/release-$count" ]; do
  sleep 0.02
done
if [ "${{FAKE_CURL_NO_TOOL:-0}}" = "1" ]; then
  printf '%s' '{{"choices":[{{"message":{{"role":"assistant","content":"final"}}}}]}}' > "$out"
elif [ "$count" -eq 1 ]; then
  printf '%s' '{tool_response}' > "$out"
elif [ "$count" -eq 2 ]; then
  printf '%s' '{{"choices":[{{"message":{{"role":"assistant","content":"interim"}}}}]}}' > "$out"
else
  printf '%s' '{{"choices":[{{"message":{{"role":"assistant","content":"final"}}}}]}}' > "$out"
fi
"""

    def start_server(self):
        self.process = subprocess.Popen(
            [
                str(BINARY), "rpc", "--session-dir", str(self.session_dir),
                "--id", "steering", "--provider-model",
                "ninfer-jupiter/nemochonk-nano", "--models-path", str(self.models),
            ],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            env=self.env,
            text=True,
            bufsize=1,
            start_new_session=True,
        )

        def read_output():
            for line in self.process.stdout:
                self.output.put(line)

        def read_errors():
            for line in self.process.stderr:
                self.stderr_lines.append(line)

        self.reader = threading.Thread(target=read_output, daemon=True)
        self.error_reader = threading.Thread(target=read_errors, daemon=True)
        self.reader.start()
        self.error_reader.start()

    def send(self, record):
        self.process.stdin.write(json.dumps(record, separators=(",", ":")) + "\n")
        self.process.stdin.flush()

    def read_record(self, timeout=10):
        try:
            line = self.output.get(timeout=timeout)
        except queue.Empty as error:
            raise AssertionError("timed out waiting for RPC output") from error
        self.transcript.append(line)
        return json.loads(line)

    def response(self, identifier):
        while True:
            record = self.read_record()
            if record.get("type") == "response" and record.get("id") == identifier:
                return record

    def wait_for_file(self, name):
        path = self.directory / name
        deadline = time.monotonic() + 10
        while not path.exists() or path.stat().st_size == 0:
            if time.monotonic() >= deadline:
                self.fail(f"timed out waiting for {path}")
            time.sleep(0.02)
        return path

    def release(self, number):
        (self.directory / f"release-{number}").write_text("release")

    def test_active_queues_images_validation_and_eof(self):
        self.start_server()
        self.send({"id": "p1", "type": "prompt", "message": "start"})
        started = self.response("p1")
        self.assertEqual(started["data"], {"disposition": "started"})
        self.wait_for_file("call-1.ready")
        image = {
            "type": "image", "mimeType": "image/png",
            "data": base64.b64encode(b"\x89PNG\r\n\x1a\n").decode("ascii"),
        }

        self.send({
            "id": "s1", "type": "steer", "message": "discard me",
            "images": [image],
        })
        self.assertEqual(self.response("s1")["data"], {"disposition": "queued"})
        self.send({"id": "f1", "type": "follow_up", "message": "discard follow"})
        followed = self.response("f1")
        self.assertEqual(followed["command"], "follow_up")
        self.assertEqual(followed["data"], {"disposition": "queued"})

        self.send({"id": "state1", "type": "get_state"})
        state = self.response("state1")["data"]
        self.assertTrue(state["isStreaming"])
        self.assertEqual(state["pendingQueue"], {"steer": 1, "followUp": 1})
        self.send({"id": "active-messages", "type": "get_messages"})
        active_messages = self.response("active-messages")
        self.assertTrue(active_messages["success"])
        self.assertIsInstance(active_messages["data"]["messages"], list)

        self.send({"id": "p2", "type": "prompt", "message": "missing behavior"})
        missing = self.response("p2")
        self.assertFalse(missing["success"])
        self.assertIn("streamingBehavior", missing["error"])
        self.send({
            "id": "p3", "type": "prompt", "message": "bad behavior",
            "streamingBehavior": "bad",
        })
        self.assertIn("streamingBehavior", self.response("p3")["error"])
        self.send({"id": "compact1", "type": "compact"})
        self.assertIn("active", self.response("compact1")["error"])
        before_mutations = (self.session_dir / "steering.jsonl").read_text()
        self.send({
            "id": "rollback1", "type": "rollback", "targetId": "missing",
        })
        self.assertIn("active", self.response("rollback1")["error"])
        self.send({
            "id": "edit1", "type": "context_edit", "targetId": "missing",
            "replacement": {"content": "changed"},
        })
        self.assertIn("active", self.response("edit1")["error"])
        self.assertEqual((self.session_dir / "steering.jsonl").read_text(), before_mutations)

        self.send({
            "id": "bad-image", "type": "steer", "message": "bad",
            "images": [{"type": "image", "data": "!!!", "mimeType": "image/png"}],
        })
        self.assertFalse(self.response("bad-image")["success"])

        self.send({"id": "clear1", "type": "clear_queue"})
        cleared = self.response("clear1")["data"]
        self.assertEqual(cleared, {
            "steering": ["discard me"], "followUp": ["discard follow"],
        })
        self.assertNotIn(image["data"], json.dumps(cleared))
        self.assertNotIn(image["data"], (self.session_dir / "steering.jsonl").read_text())

        for index in range(32):
            identifier = f"overflow-{index}"
            self.send({"id": identifier, "type": "steer", "message": f"message-{index}"})
            self.assertTrue(self.response(identifier)["success"])
        self.send({"id": "overflow-32", "type": "steer", "message": "too many"})
        overflow = self.response("overflow-32")
        self.assertFalse(overflow["success"])
        self.assertIn("32", overflow["error"])
        self.send({"id": "clear2", "type": "clear_queue"})
        self.assertEqual(len(self.response("clear2")["data"]["steering"]), 32)

        self.send({
            "id": "prompt-steer", "type": "prompt", "message": "prompt steer",
            "streamingBehavior": "steer",
        })
        prompt_steer = self.response("prompt-steer")
        self.assertEqual(prompt_steer["command"], "prompt")
        self.assertEqual(prompt_steer["data"], {"disposition": "queued"})
        self.send({
            "id": "prompt-follow", "type": "prompt", "message": "prompt follow",
            "streamingBehavior": "followUp",
        })
        self.assertEqual(self.response("prompt-follow")["data"], {"disposition": "queued"})
        self.send({"id": "clear3", "type": "clear_queue"})
        self.assertEqual(self.response("clear3")["data"], {
            "steering": ["prompt steer"], "followUp": ["prompt follow"],
        })

        self.send({
            "id": "image-steer", "type": "steer", "message": "steer image",
            "images": [image],
        })
        self.assertTrue(self.response("image-steer")["success"])
        self.send({"id": "final-follow", "type": "follow_up", "message": "follow final"})
        self.assertTrue(self.response("final-follow")["success"])

        self.release(1)
        self.wait_for_file("call-2.ready")
        second_request = (self.directory / "request-2.json").read_text()
        self.assertIn("steer image", second_request)
        self.assertIn("image_url", second_request)
        self.release(2)
        self.wait_for_file("call-3.ready")
        third_request = (self.directory / "request-3.json").read_text()
        self.assertLess(third_request.index("steer image"), third_request.index("follow final"))
        self.release(3)
        while True:
            settled = self.read_record()
            if settled.get("type") == "agent_settled":
                break
        self.assertFalse(settled["aborted"])
        self.assertEqual(
            sum('"type":"agent_settled"' in line for line in self.transcript), 1,
        )

        self.send({"id": "state2", "type": "get_state"})
        state = self.response("state2")["data"]
        self.assertFalse(state["isStreaming"])
        self.assertEqual(state["pendingQueue"], {"steer": 0, "followUp": 0})
        self.send({"id": "messages", "type": "get_messages"})
        messages = json.dumps(self.response("messages")["data"])
        self.assertIn("[image: image/png", messages)
        self.assertNotIn(image["data"], messages)
        durable = (self.session_dir / "steering.jsonl").read_text()
        self.assertIn(image["data"], durable)
        self.send({"id": "idle-steer", "type": "steer", "message": "idle"})
        idle = self.response("idle-steer")
        self.assertFalse(idle["success"])
        self.assertIn("no active prompt", idle["error"])
        self.send({"id": "idle-follow", "type": "follow_up", "message": "idle"})
        idle_follow = self.response("idle-follow")
        self.assertFalse(idle_follow["success"])
        self.assertIn("no active prompt", idle_follow["error"])
        self.send({"id": "idle-clear", "type": "clear_queue"})
        self.assertEqual(self.response("idle-clear")["data"], {
            "steering": [], "followUp": [],
        })

        self.process.stdin.close()
        self.assertEqual(self.process.wait(timeout=10), 0)
        self.reader.join(timeout=2)
        self.error_reader.join(timeout=2)
        self.assertEqual(self.stderr_lines, [])

    def test_idle_streaming_behavior_starts_normal_prompt(self):
        for number in (1, 2, 3):
            self.release(number)
        self.start_server()
        self.send({
            "id": "idle-behavior", "type": "prompt", "message": "start",
            "streamingBehavior": "followUp",
        })
        started = self.response("idle-behavior")
        self.assertEqual(started["data"], {"disposition": "started"})
        while True:
            settled = self.read_record()
            if settled.get("type") == "agent_settled":
                break
        self.assertFalse(settled["aborted"])
        self.process.stdin.close()
        self.assertEqual(self.process.wait(timeout=10), 0)

    def test_eof_waits_for_active_prompt(self):
        self.start_server()
        self.send({"id": "eof-prompt", "type": "prompt", "message": "start"})
        self.response("eof-prompt")
        self.wait_for_file("call-1.ready")
        self.process.stdin.close()
        for number in (1, 2, 3):
            self.release(number)
        self.assertEqual(self.process.wait(timeout=10), 0)
        self.reader.join(timeout=2)
        settled = []
        while not self.output.empty():
            line = self.output.get_nowait()
            self.transcript.append(line)
            record = json.loads(line)
            if record.get("type") == "agent_settled":
                settled.append(record)
        self.assertEqual(len(settled), 1)
        self.assertFalse(settled[0]["aborted"])

    def test_final_turn_with_steering_is_explicit_max_turn_error(self):
        self.env["OCAML_AGENT_MAX_TURNS"] = "1"
        self.env["FAKE_CURL_NO_TOOL"] = "1"
        self.start_server()
        self.send({"id": "max-prompt", "type": "prompt", "message": "start"})
        self.response("max-prompt")
        self.wait_for_file("call-1.ready")
        self.send({"id": "max-steer", "type": "steer", "message": "redirect"})
        self.assertTrue(self.response("max-steer")["success"])
        self.release(1)
        while True:
            settled = self.read_record()
            if settled.get("type") == "agent_settled":
                break
        self.assertTrue(settled["aborted"])
        self.assertEqual(settled["error"], "tool loop exceeded 1 model turns")
        durable = (self.session_dir / "steering.jsonl").read_text()
        self.assertNotIn("final", durable)
        self.assertNotIn("redirect", durable)
        self.send({"id": "max-state", "type": "get_state"})
        state = self.response("max-state")["data"]
        self.assertFalse(state["isStreaming"])
        self.assertEqual(state["pendingQueue"], {"steer": 0, "followUp": 0})
        self.process.stdin.close()
        self.assertEqual(self.process.wait(timeout=10), 0)

    def test_text_only_model_rejects_queued_image(self):
        self.models.write_text(json.dumps({
            "providers": {
                "ninfer-jupiter": {
                    "baseUrl": "http://127.0.0.1:9/v1",
                    "apiKey": "local",
                    "models": [{"id": "nemochonk-nano", "input": ["text"]}],
                }
            }
        }))
        self.start_server()
        self.send({"id": "text-prompt", "type": "prompt", "message": "start"})
        self.response("text-prompt")
        self.wait_for_file("call-1.ready")
        image = {
            "type": "image", "mimeType": "image/png",
            "data": base64.b64encode(b"\x89PNG\r\n\x1a\n").decode("ascii"),
        }
        self.send({
            "id": "text-image", "type": "steer", "message": "image",
            "images": [image],
        })
        rejected = self.response("text-image")
        self.assertFalse(rejected["success"])
        self.assertIn("does not support image input", rejected["error"])
        self.send({"id": "text-clear", "type": "clear_queue"})
        self.assertEqual(self.response("text-clear")["data"], {
            "steering": [], "followUp": [],
        })
        for number in (1, 2, 3):
            self.release(number)
        while True:
            settled = self.read_record()
            if settled.get("type") == "agent_settled":
                break
        self.process.stdin.close()
        self.assertEqual(self.process.wait(timeout=10), 0)

    def test_cancellation_clears_queue_and_settles_once(self):
        self.start_server()
        self.send({"id": "cancel-prompt", "type": "prompt", "message": "start"})
        self.response("cancel-prompt")
        self.wait_for_file("call-1.ready")
        self.send({"id": "stale", "type": "steer", "message": "stale"})
        self.assertTrue(self.response("stale")["success"])
        self.process.send_signal(signal.SIGINT)
        while True:
            settled = self.read_record()
            if settled.get("type") == "agent_settled":
                break
        self.assertTrue(settled["aborted"])
        self.assertEqual(settled["error"], "generation cancelled")
        self.assertEqual(
            sum('"type":"agent_settled"' in line for line in self.transcript), 1,
        )
        self.send({"id": "cancel-state", "type": "get_state"})
        state = self.response("cancel-state")["data"]
        self.assertFalse(state["isStreaming"])
        self.assertEqual(state["pendingQueue"], {"steer": 0, "followUp": 0})
        self.process.stdin.close()
        self.assertEqual(self.process.wait(timeout=10), 0)


if __name__ == "__main__":
    unittest.main()
