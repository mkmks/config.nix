"""Filter agent requests; OpenSSH enforces the key's destination constraint."""

import base64
import os
from pathlib import Path
import socket
import sys


FAILURE = b"\x05"
SUCCESS = b"\x06"
REQUEST_IDENTITIES = b"\x0b"
ONE_IDENTITY = b"\x0c\x00\x00\x00\x01"
NO_IDENTITIES = b"\x0c\x00\x00\x00\x00"
SIGN_REQUEST = b"\x0d"
SESSION_BIND = b"\x1b"
MAX_MESSAGE_SIZE = 256 * 1024


def ssh_string(value):
    return len(value).to_bytes(4, "big") + value


def read_message(stream):
    header = stream.read(4)
    if not header:
        return None
    size = int.from_bytes(header, "big")
    if len(header) != 4 or not 0 < size <= MAX_MESSAGE_SIZE:
        raise ValueError("invalid agent message length")
    message = stream.read(size)
    if len(message) != size:
        raise ValueError("truncated agent message")
    return message


def exchange(agent, request):
    agent.write(ssh_string(request))
    agent.flush()
    return read_message(agent) or FAILURE


def main():
    github_key = base64.b64decode(Path(sys.argv[1]).read_text().split()[2], validate=True)
    github_bind = SESSION_BIND + ssh_string(b"session-bind@openssh.com") + ssh_string(github_key)
    identity_file = Path.home() / ".ssh/agent-sandbox-github.pub"
    key_type, key, *_ = identity_file.read_text().split()
    if key_type != "ssh-ed25519":
        raise ValueError("expected an Ed25519 sandbox key")
    identity = ssh_string(base64.b64decode(key, validate=True))
    runtime = Path(os.environ.get("XDG_RUNTIME_DIR") or f"/run/user/{os.getuid()}")

    with socket.socket(socket.AF_UNIX) as connection:
        connection.connect(str(runtime / "agent-sandbox-github/agent.sock"))
        with connection.makefile("rwb") as agent:
            bound = False
            while (request := read_message(sys.stdin.buffer)) is not None:
                reply = FAILURE
                if request == REQUEST_IDENTITIES:
                    reply = exchange(agent, request)
                    if not reply.startswith(ONE_IDENTITY + identity):
                        reply = NO_IDENTITIES
                elif not bound and request.startswith(github_bind) and request.endswith(b"\x00"):
                    reply = exchange(agent, request)
                    bound = reply == SUCCESS
                elif bound and request.startswith(SIGN_REQUEST + identity):
                    # The key must be loaded with ssh-add -h git@github.com.
                    # ssh-agent checks the user and bound session in the signed data.
                    reply = exchange(agent, request)
                sys.stdout.buffer.write(ssh_string(reply))
                sys.stdout.buffer.flush()


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, IndexError):
        sys.exit(1)
