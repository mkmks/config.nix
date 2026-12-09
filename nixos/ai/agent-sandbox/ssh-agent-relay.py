"""Relay one destination-constrained SSH key without exposing other agent keys."""

import base64
from io import BytesIO
from pathlib import Path
import socket
import sys


FAILURE = b"\x05"
SUCCESS = b"\x06"
REQUEST_IDENTITIES = b"\x0b"
IDENTITIES_ANSWER = b"\x0c"
ONE_IDENTITY = IDENTITIES_ANSWER + b"\x00\x00\x00\x01"
NO_IDENTITIES = IDENTITIES_ANSWER + b"\x00\x00\x00\x00"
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


def read_string(stream):
    header = stream.read(4)
    if len(header) != 4:
        raise ValueError("truncated SSH string length")
    size = int.from_bytes(header, "big")
    value = stream.read(size)
    if len(value) != size:
        raise ValueError("truncated SSH string")
    return value


def select_identity(reply, identity):
    if len(reply) < 5 or reply[:1] != IDENTITIES_ANSWER:
        return NO_IDENTITIES
    identities = BytesIO(reply[5:])
    count = int.from_bytes(reply[1:5], "big")
    for _ in range(count):
        key = read_string(identities)
        comment = read_string(identities)
        if key == identity:
            return ONE_IDENTITY + ssh_string(key) + ssh_string(comment)
    return NO_IDENTITIES


def main():
    agent_socket, known_hosts, identity_file = sys.argv[1:]
    host_key = base64.b64decode(Path(known_hosts).read_text().split()[2], validate=True)
    session_bind = SESSION_BIND + ssh_string(b"session-bind@openssh.com") + ssh_string(host_key)
    key_type, key, *_ = Path(identity_file).read_text().split()
    if key_type != "ssh-ed25519":
        raise ValueError("expected an Ed25519 sandbox key")
    identity = base64.b64decode(key, validate=True)
    sign_request = SIGN_REQUEST + ssh_string(identity)

    with socket.socket(socket.AF_UNIX) as connection:
        connection.connect(agent_socket)
        with connection.makefile("rwb") as agent:
            bound = False
            while (request := read_message(sys.stdin.buffer)) is not None:
                reply = FAILURE
                if request == REQUEST_IDENTITIES:
                    reply = select_identity(exchange(agent, request), identity)
                elif not bound and request.startswith(session_bind) and request.endswith(b"\x00"):
                    reply = exchange(agent, request)
                    bound = reply == SUCCESS
                elif bound and request.startswith(sign_request):
                    # The key must be loaded with ssh-add -h for this destination.
                    # ssh-agent checks the user and bound session in the signed data.
                    reply = exchange(agent, request)
                sys.stdout.buffer.write(ssh_string(reply))
                sys.stdout.buffer.flush()


if __name__ == "__main__":
    try:
        main()
    except (OSError, ValueError, IndexError):
        sys.exit(1)
