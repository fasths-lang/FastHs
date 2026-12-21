"""Materialize explicit UTC transitions from local, versioned tzdata."""
from datetime import datetime, timezone
import os
from pathlib import Path
import re
import subprocess
from zoneinfo import ZoneInfo

ROOT = Path("/usr/share/zoneinfo")


def table(name, start_year, end_year):
    if not re.fullmatch("[A-Za-z0-9_+-]+(/[A-Za-z0-9_+-]+)*", name) or not 2 <= start_year < end_year <= 9999:
        raise ValueError("invalid name or interval")
    version = (ROOT / "tzdata.zi").read_text().splitlines()[0].split()[-1]
    with (ROOT / name).open("rb") as src:
        zone = ZoneInfo.from_file(src)
    start = datetime(start_year, 1, 1, tzinfo=timezone.utc)
    end = datetime(end_year, 1, 1, tzinfo=timezone.utc)
    rows = [(int(start.timestamp()), int(start.astimezone(zone).utcoffset().total_seconds()))]
    text = subprocess.check_output(["zdump", "-V", "-c", f"{start_year},{end_year}", str(ROOT / name)],
                                   env=dict(os.environ, LC_ALL="C"), text=True)
    for line in text.splitlines():
        stamp, rest = line.split(" UT = ")
        at = datetime.strptime(stamp.split(None, 1)[1], "%a %b %d %H:%M:%S %Y").replace(tzinfo=timezone.utc)
        offset = int(rest.split("gmtoff=")[1])
        if start < at < end and rows[-1][1] != offset:
            rows.append((int(at.timestamp()), offset))
    return f'zone "{name}" "{version}" ({rows[0][0]}) ({int(end.timestamp())}) {rows}'


if __name__ == "__main__":
    import argparse
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("zone")
    p.add_argument("first", type=int)
    p.add_argument("until", type=int)
    args = p.parse_args()
    print(table(args.zone, args.first, args.until))
