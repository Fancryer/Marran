#!/usr/bin/env python3
"""Generate deterministic inputs for the 0.2.8.5 standard-library benchmarks.

The data is deliberately realistic in shape: access logs with quoted fields,
JSON events with nested tags, CSV sales rows, a prose corpus with addresses and
error codes, and UTF-8 text that mixes scripts.  Everything is derived from a
fixed seed, so a run is reproducible on another machine.

Usage:
    python3 bench/gen.py --profile small
    python3 bench/gen.py --profile default --out bench/data
"""

from __future__ import annotations

import argparse
import base64
import json
import math
import os
import random
import shutil
import sys

ROUTES = [
    "/", "/index.html", "/about", "/pricing", "/docs", "/docs/install",
    "/docs/stdlib", "/api/health", "/api/items", "/api/items/1",
    "/api/items/2", "/api/items/3", "/api/users", "/api/users/1",
    "/api/users/2", "/login", "/logout", "/search", "/static/app.js",
    "/static/style.css", "/images/logo.png", "/images/hero.jpg",
    "/blog/2026/12/hello", "/blog/2026/12/bytes", "/blog/2026/12/http",
] + [f"/api/items/{i}" for i in range(4, 68)]

METHODS = ["GET"] * 12 + ["POST"] * 3 + ["HEAD"]
STATUSES = [200] * 70 + [201, 204, 301, 304, 400, 401, 403, 404, 404, 429, 500, 502, 503]
AGENTS = [
    "Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 Chrome/133 Safari/537.36",
    "Mozilla/5.0 (Macintosh; Intel Mac OS X 14_5) AppleWebKit/605.1.15 Version/18.1 Safari/605.1.15",
    "curl/8.9.1",
    "python-requests/2.32.3",
    "Mozilla/5.0 (compatible; Googlebot/2.1; +http://www.google.com/bot.html)",
]
REGIONS = ["north", "south", "east", "west", "central", "coastal", "north-east", "south-west"]
PRODUCTS = [
    "notebook", "keyboard", "mouse", "monitor", "dock", "cable", "lamp",
    "chair", "desk", "shelf", "camera", "headset", "speaker", "router",
    "tablet", "phone", "watch", "printer", "scanner", "projector",
]
ACTIONS = ["view", "click", "buy"]
TAGS = ["new", "sale", "beta", "mobile", "desktop", "returning", "trial", "vip"]
WORDS = [
    "the", "quick", "brown", "fox", "jumps", "over", "lazy", "dog", "bytes",
    "string", "signal", "handler", "effect", "record", "array", "stream",
    "network", "server", "client", "request", "response", "header", "body",
    "compile", "parse", "runtime", "memory", "budget", "benchmark", "corpus",
    "Mårran", "функция", "память", "строка", "данные", "текст", "сервер",
]
EMAIL_DOMAINS = ["example.com", "example.org", "mail.test", "corp.local"]


def write_text(path: str, text: str) -> None:
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8", newline="\n") as handle:
        handle.write(text)


def write_json(path: str, value: object) -> None:
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "w", encoding="utf-8", newline="\n") as handle:
        json.dump(value, handle, ensure_ascii=False, indent=2, sort_keys=True)
        handle.write("\n")


def gen_weblog(out: str, n: int, rng: random.Random) -> dict:
    lines: list[str] = []
    total_bytes = 0
    status_counts = {2: 0, 3: 0, 4: 0, 5: 0}
    path_counts: dict[str, int] = {}
    status_sum = 0
    for i in range(n):
        ip = f"10.{rng.randrange(0, 32)}.{rng.randrange(0, 256)}.{rng.randrange(1, 255)}"
        day = 1 + (i // 4000) % 28
        hour = (i // 60) % 24
        minute = i % 60
        second = (i * 7) % 60
        stamp = f"{day:02d}/Dec/2026:{hour:02d}:{minute:02d}:{second:02d} +0000"
        route = rng.choice(ROUTES)
        method = rng.choice(METHODS)
        status = rng.choice(STATUSES)
        size = rng.randrange(120, 48000)
        agent = rng.choice(AGENTS)
        line = f'{ip} - - [{stamp}] "{method} {route} HTTP/1.1" {status} {size} "-" "{agent}"'
        lines.append(line)
        total_bytes += size
        status_counts[status // 100] += 1
        path_counts[route] = path_counts.get(route, 0) + 1
        status_sum += status
    write_text(os.path.join(out, "weblog.log"), "\n".join(lines) + "\n")
    top = sorted(path_counts.items(), key=lambda item: (-item[1], item[0]))[:5]
    top_text = ",".join(f"{path}:{count}" for path, count in top)
    return {
        "weblog": (
            f"RESULT lines={n} bytes={total_bytes} s2={status_counts[2]} "
            f"s3={status_counts[3]} s4={status_counts[4]} s5={status_counts[5]} "
            f"unique={len(path_counts)} sum={status_sum} top={top_text}"
        )
    }


def gen_events(out: str, n: int, rng: random.Random) -> dict:
    events = []
    actions = {action: 0 for action in ACTIONS}
    users: set[str] = set()
    tags: set[str] = set()
    value_sum = 0
    id_sum = 0
    for i in range(n):
        user = f"u{rng.randrange(1, 1200):04d}"
        action = rng.choice(ACTIONS)
        value = rng.randrange(0, 500)
        event_tags = rng.sample(TAGS, rng.randrange(0, 4))
        events.append({
            "id": i,
            "user": user,
            "action": action,
            "value": value,
            "tags": event_tags,
            "meta": {
                "country": rng.choice(["DE", "FR", "GB", "NL", "PL", "US"]),
                "mobile": rng.choice([True, False]),
            },
        })
        actions[action] += 1
        users.add(user)
        tags.update(event_tags)
        value_sum += value
        id_sum += i
    write_text(os.path.join(out, "events.json"), json.dumps(events, ensure_ascii=False, separators=(",", ":")) + "\n")
    return {
        "events": (
            f"RESULT events={n} users={len(users)} tags={len(tags)} "
            f"view={actions['view']} click={actions['click']} buy={actions['buy']} "
            f"value={value_sum} idsum={id_sum}"
        )
    }


def gen_sales(out: str, n: int, rng: random.Random) -> dict:
    rows = ["date,region,product,quantity,price"]
    region_revenue: dict[str, int] = {}
    product_revenue: dict[str, int] = {}
    total = 0
    for i in range(n):
        region = rng.choice(REGIONS)
        product = rng.choice(PRODUCTS)
        quantity = rng.randrange(1, 11)
        price = rng.randrange(100, 20001)
        revenue = quantity * price
        day = 1 + (i // 500) % 28
        rows.append(f"2026-12-{day:02d},{region},{product},{quantity},{price}")
        region_revenue[region] = region_revenue.get(region, 0) + revenue
        product_revenue[product] = product_revenue.get(product, 0) + revenue
        total += revenue
    write_text(os.path.join(out, "sales.csv"), "\n".join(rows) + "\n")
    top_region = max(region_revenue.items(), key=lambda item: (item[1], item[0]))
    top_product = max(product_revenue.items(), key=lambda item: (item[1], item[0]))
    return {
        "sales": (
            f"RESULT rows={n} revenue={total} regions={len(region_revenue)} "
            f"products={len(product_revenue)} top_region={top_region[0]}:{top_region[1]} "
            f"top_product={top_product[0]}:{top_product[1]}"
        )
    }


def gen_ledger(out: str, n: int, rng: random.Random) -> dict:
    rows = ["date,account,kind,amount"]
    balances: dict[str, int] = {}
    debit = 0
    credit = 0
    net = 0
    for i in range(n):
        day = 1 + (i // 500) % 28
        account = rng.choice(REGIONS)
        is_credit = rng.random() < 0.4
        amount = rng.randrange(1, 100_001)
        kind = "credit" if is_credit else "debit"
        rows.append(f"2026-12-{day:02d},{account},{kind},{amount}")
        delta = amount if is_credit else -amount
        balances[account] = balances.get(account, 0) + delta
        net += delta
        if is_credit:
            credit += amount
        else:
            debit += amount
    write_text(os.path.join(out, "ledger.csv"), "\n".join(rows) + "\n")
    top_account, top_value = max(balances.items(), key=lambda item: (abs(item[1]), item[0]))
    return {
        "ledger": (
            f"RESULT rows={n} net={net} accounts={len(balances)} "
            f"top={top_account}:{top_value} debit={debit} credit={credit} "
            f"stamp=7 cell=41 fees=1000:1:7"
        )
    }


def gen_snapshot(out: str, n: int, rng: random.Random) -> dict:
    values = [rng.randrange(-5000, 5001) for _ in range(n)]
    write_text(os.path.join(out, "snapshot.txt"),
               "\n".join(str(value) for value in values) + "\n")
    part = sum(values[: n // 2])
    total = sum(values)
    return {
        "snapshot": (
            f"RESULT rows={n} part={part} total={total} steps={n} "
            f"book={part} snap={part} snap2={part}"
        )
    }


def pipeline_score(lines: list[str]) -> tuple[int, int, int]:
    words = 0
    chars = 0
    long_words = 0
    for line in lines:
        step = line.strip().lower().replace("error", "ERROR")
        step = "> " + step + "!"
        pieces = step.split()
        words += len(pieces)
        chars += len(step)
        long_words += sum(1 for piece in pieces if len(piece) > 3)
    return words, chars, long_words


def gen_pipeline(out: str, n: int, rng: random.Random) -> dict:
    pool = [word for word in WORDS if word.isascii()]
    lines: list[str] = []
    for _ in range(n):
        pieces = [rng.choice(pool) for _ in range(rng.randrange(8, 18))]
        if rng.random() < 0.2:
            pieces.insert(rng.randrange(len(pieces)), "error")
        lines.append(" ".join(pieces))
    write_text(os.path.join(out, "pipeline.txt"), "\n".join(lines) + "\n")
    words, chars, long_words = pipeline_score(lines)
    return {
        "pipeline": (
            f"RESULT lines={n} words={words} chars={chars} long={long_words}"
        )
    }


CITY_REGIONS = [
    ("harbor", "coastal"),
    ("ridge", "north"),
    ("delta", "east"),
    ("meadow", "central"),
    ("pine", "north"),
    ("shore", "coastal"),
    ("spring", "south"),
    ("stone", "west"),
]

PERSON_NAMES = [
    "alice", "bob", "carol", "dave", "erin", "frank", "grace", "heidi",
    "ivan", "judy", "mallory", "niaj", "olivia", "peggy", "rupert", "sybil",
]


def gen_typed(out: str, n: int, rng: random.Random) -> dict:
    rows: list[str] = []
    total = 0
    heavy = 0
    namechars = 0
    cities: dict[str, int] = {}
    regions: dict[str, int] = {}
    first = ""
    last = ""
    for i in range(n):
        name = f"{rng.choice(PERSON_NAMES)}{i + 1}"
        city, region = rng.choice(CITY_REGIONS)
        amount = rng.randrange(1, 100_001)
        rows.append(f"{i + 1}|{name}|{city}|{region}|{amount}")
        total += amount
        heavy += 1 if amount > 50_000 else 0
        namechars += len(name)
        cities[city] = cities.get(city, 0) + 1
        regions[region] = regions.get(region, 0) + 1
        if i == 0:
            first = name
        last = name
    write_text(os.path.join(out, "typed.txt"), "\n".join(rows) + "\n")
    return {
        "typed": (
            f"RESULT rows={n} total={total} heavy={heavy} "
            f"cities={len(cities)} regions={len(regions)} "
            f"namechars={namechars} first={first} last={last}"
        )
    }


def queens_solutions(n: int) -> int:
    full = (1 << n) - 1

    def scan(cols: int, falling: int, rising: int) -> int:
        if cols == full:
            return 1
        total = 0
        free = full & ~(cols | falling | rising)
        while free:
            bit = free & -free
            free -= bit
            total += scan(cols | bit, (falling | bit) << 1, (rising | bit) >> 1)
        return total

    return scan(0, 0, 0)


def gen_queens(out: str, n: int, rng: random.Random) -> dict:
    write_text(os.path.join(out, "queens.txt"), f"{n}\n")
    return {"queens": f"RESULT queens={n} solutions={queens_solutions(n)}"}


def gen_corpus(out: str, n: int, rng: random.Random) -> dict:
    lines: list[str] = []
    email_count = 0
    error_lines = 0
    error_matches = 0
    for i in range(n):
        words = [rng.choice(WORDS) for _ in range(rng.randrange(8, 18))]
        if rng.random() < 0.22:
            user = rng.choice(["alice", "bob", "carol", "dave", "erin", "frank", "grace", "heidi"])
            domain = rng.choice(EMAIL_DOMAINS)
            words.insert(rng.randrange(0, len(words)), f"{user}{rng.randrange(1, 100)}@{domain}.")
            email_count += 1
        if rng.random() < 0.10:
            code = rng.choice([400, 401, 403, 404, 409, 429, 500, 502, 503])
            words.insert(rng.randrange(0, len(words)), f"ERROR {code}")
            error_lines += 1
            error_matches += 1
        lines.append(" ".join(words))
    write_text(os.path.join(out, "corpus.txt"), "\n".join(lines) + "\n")
    return {
        "grep": (
            f"RESULT lines={n} emails={email_count} error_lines={error_lines} "
            f"error_matches={error_matches}"
        )
    }


def gen_encoding(out: str, n: int, rng: random.Random) -> dict:
    chunks: list[str] = []
    alphabets = [
        "abcdefghijklmnopqrstuvwxyz",
        "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
        "0123456789",
        "абвгдежзийклмнопрстуфхцчшщыэюя",
        "αβγδεζηθικλμνξοπρστυφχψω",
        "こんにちは世界",
        "Привет, мир",
        "🙂🚀",
    ]
    written = 0
    while written < n:
        alphabet = rng.choice(alphabets)
        length = rng.randrange(20, 80)
        chunk = "".join(rng.choice(alphabet) for _ in range(length))
        if rng.random() < 0.2:
            chunk += "\n"
        chunks.append(chunk)
        written += len(chunk.encode("utf-8"))
    text = "".join(chunks)
    data = text.encode("utf-8")
    write_text(os.path.join(out, "utf8.txt"), text)
    return {
        "encoding": (
            f"RESULT bytes={len(data)} chars={len(text)} hex={len(data) * 2} "
            f"b64={4 * math.ceil(len(data) / 3)} roundtrip=true"
        )
    }


def gen_tree(out: str, n: int, rng: random.Random) -> dict:
    root = os.path.join(out, "tree")
    if os.path.isdir(root):
        shutil.rmtree(root)
    os.makedirs(root)
    extensions = [".marr", ".txt", ".json", ".csv", ".log", ".md", ".bin"]
    ext_counts: dict[str, int] = {}
    total_bytes = 0
    dirs = 0
    for i in range(n):
        group = f"d{i // 40:03d}"
        directory = os.path.join(root, group)
        if not os.path.isdir(directory):
            os.makedirs(directory)
            dirs += 1
        ext = rng.choice(extensions)
        size = rng.randrange(0, 4096)
        path = os.path.join(directory, f"file{i:05d}{ext}")
        with open(path, "wb") as handle:
            handle.write(rng.randbytes(size))
        total_bytes += size
        ext_counts[ext] = ext_counts.get(ext, 0) + 1
    top_ext = max(ext_counts.items(), key=lambda item: (item[1], item[0]))
    return {
        "walk": (
            f"RESULT files={n} dirs={dirs} bytes={total_bytes} "
            f"top_ext={top_ext[0]}:{top_ext[1]}"
        )
    }


PROFILES = {
    "tiny": {
        "weblog": 200,
        "events": 100,
        "sales": 200,
        "corpus": 100,
        "encoding": 8 * 1024,
        "tree": 40,
        "ledger": 6,
        "snapshot": 40,
        "pipeline": 40,
        "typed": 40,
        "queens": 6,
    },
    "small": {
        "weblog": 2_000,
        "events": 1_000,
        "sales": 2_000,
        "corpus": 1_000,
        "encoding": 128 * 1024,
        "tree": 200,
        "ledger": 2_000,
        "snapshot": 400,
        "pipeline": 400,
        "typed": 400,
        "queens": 7,
    },
    "default": {
        "weblog": 20_000,
        "events": 10_000,
        "sales": 20_000,
        "corpus": 10_000,
        "encoding": 1024 * 1024,
        "tree": 1_000,
        "ledger": 20_000,
        "snapshot": 4_000,
        "pipeline": 4_000,
        "typed": 4_000,
        "queens": 9,
    },
    "large": {
        "weblog": 100_000,
        "events": 50_000,
        "sales": 100_000,
        "corpus": 50_000,
        "encoding": 5 * 1024 * 1024,
        "tree": 5_000,
        "ledger": 100_000,
        "snapshot": 20_000,
        "pipeline": 20_000,
        "typed": 20_000,
        "queens": 10,
    },
}


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--profile", choices=sorted(PROFILES), default="default")
    parser.add_argument("--out", default=os.path.join(os.path.dirname(__file__), "data"))
    parser.add_argument("--seed", type=int, default=20261205)
    args = parser.parse_args()

    out = os.path.abspath(args.out)
    os.makedirs(out, exist_ok=True)
    sizes = PROFILES[args.profile]
    rng = random.Random(args.seed)

    expected: dict[str, str] = {}
    expected.update(gen_weblog(out, sizes["weblog"], rng))
    expected.update(gen_events(out, sizes["events"], rng))
    expected.update(gen_sales(out, sizes["sales"], rng))
    expected.update(gen_corpus(out, sizes["corpus"], rng))
    expected.update(gen_encoding(out, sizes["encoding"], rng))
    expected.update(gen_tree(out, sizes["tree"], rng))
    expected.update(gen_ledger(out, sizes["ledger"], rng))
    expected.update(gen_snapshot(out, sizes["snapshot"], rng))
    expected.update(gen_pipeline(out, sizes["pipeline"], rng))
    expected.update(gen_typed(out, sizes["typed"], rng))
    expected.update(gen_queens(out, sizes["queens"], rng))
    write_json(os.path.join(out, "expected.json"), expected)
    print(f"generated {args.profile} inputs in {out}")
    for key in sorted(expected):
        print(f"  {key}: {expected[key]}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
