import json
import re
import shutil
import struct
import subprocess
import sys


FRAME = struct.Struct("<IBI")
DATA, CLOSE = 0, 2


def paste(core, address, text):
    def send_frame(channel, kind, body=b""):
        core.stdin.write(FRAME.pack(channel, kind, len(body)) + body)
        core.stdin.flush()

    def read_frame():
        header = core.stdout.read(FRAME.size)
        if len(header) != FRAME.size:
            raise ValueError("Herdr Core closed the input stream")
        channel, kind, length = FRAME.unpack(header)
        return channel, kind, core.stdout.read(length)

    def result(reply):
        if "error" in reply:
            raise ValueError(reply["error"]["message"])
        return reply["result"]

    def call(request_id, method, params):
        message = json.dumps({"jsonrpc": "2.0", "id": request_id, "method": method, "params": params})
        send_frame(0, DATA, message.encode())
        while True:
            channel, kind, body = read_frame()
            if channel == 0 and kind == DATA:
                reply = json.loads(body)
                if reply.get("id") == request_id:
                    return result(reply)

    core.stdin.write(b'{"jsonrpc":"2.0","id":1,"method":"hello","params":{"framed":true}}\n')
    core.stdin.flush()
    if not result(json.loads(core.stdout.readline())).get("framed"):
        raise ValueError("Herdr Core does not support framed terminal input")

    terminal = call(2, "terminal.get", {"terminal": address})
    attached = call(3, "terminal.attach", {"terminal": address, "cols": terminal["cols"], "rows": terminal["rows"]})
    status = (attached["terminal"].get("status") or {}).get("state")
    if status not in {"idle", "working", "done"}:
        raise ValueError("The agent is not ready for prompt input")

    stream = attached["channel"]
    paint = bytearray()
    while not re.search(rb"\x1b\[\?9001[hl]", paint):
        channel, kind, body = read_frame()
        if channel == stream and kind == CLOSE:
            raise ValueError("The agent terminal closed")
        if channel == stream and kind == DATA:
            paint.extend(body)
    if paint.rfind(b"\x1b[?2004h") <= paint.rfind(b"\x1b[?2004l"):
        raise ValueError("The agent prompt does not have bracketed paste enabled")

    # Keep line breaks inside the paste so they cannot act as Enter keystrokes.
    send_frame(stream, DATA, b"\x1b[200~" + text.encode() + b"\x1b[201~")
    send_frame(stream, CLOSE)
    while True:
        channel, kind, body = read_frame()
        if channel == stream and kind == CLOSE:
            if body:
                raise ValueError("The agent terminal closed during paste")
            return


if __name__ == "__main__":
    address, text = sys.argv[1:]
    try:
        text = text.replace("\r\n", "\n")
        if re.search(r"[\x00-\x08\x0b-\x1f\x7f-\x9f]", text):
            raise ValueError("The text contains terminal control characters")
        binary = shutil.which("herdr-core") or "hc"
        with subprocess.Popen([binary, "connect"], stdin=subprocess.PIPE, stdout=subprocess.PIPE) as core:
            try:
                paste(core, address, text)
            finally:
                core.stdin.close()
    except (OSError, ValueError) as error:
        sys.exit(str(error))
