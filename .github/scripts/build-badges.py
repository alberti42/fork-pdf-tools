#!/usr/bin/env python3
"""Write the live build badges of the README from a run's jobs.

Usage: build-badges.py JOBS.json OUTDIR

JOBS.json is GitHub's list of the jobs of a run of server-build.yml
(GET /repos/OWNER/REPO/actions/runs/RUN/jobs).  For each system, OUTDIR
gets SLUG.json, which shields.io's endpoint badge reads, and SLUG.html,
which forwards to the job: the one that failed, if any, else the first.
A system passes if all its jobs succeeded.  The jobs of the static
programs ("static / ...") and this one are not counted.
"""

import html
import json
import os
import sys

# Slug, label, logo of shields.io (None for none), and the prefixes of
# the names of the system's jobs in server-build.yml.
SYSTEMS = [
    ("debian", "Debian", "debian", ["Debian"]),
    ("ubuntu", "Ubuntu", "ubuntu", ["Ubuntu"]),
    ("fedora", "Fedora", "fedora", ["Fedora"]),
    ("centos", "CentOS Stream", "centos", ["CentOS Stream"]),
    ("arch", "Arch", "archlinux", ["Arch"]),
    ("opensuse", "openSUSE", "opensuse", ["openSUSE"]),
    ("alpine", "Alpine", "alpinelinux", ["Alpine"]),
    ("void", "Void", "voidlinux", ["Void"]),
    ("nixos", "NixOS", "nixos", ["NixOS"]),
    ("macos", "macOS", "apple", ["macOS"]),
    ("windows", "Windows (MSYS2)", None, ["Windows"]),
    ("freebsd", "FreeBSD", "freebsd", ["FreeBSD"]),
    ("netbsd", "NetBSD", "netbsd", ["NetBSD"]),
    ("openbsd", "OpenBSD", "openbsd", ["OpenBSD"]),
]


def main(jobs_file, outdir):
    with open(jobs_file) as f:
        jobs = json.load(f)["jobs"]
    os.makedirs(outdir, exist_ok=True)
    for slug, label, logo, prefixes in SYSTEMS:
        own = [j for j in jobs
               if any(j["name"].startswith(p) for p in prefixes)]
        if not own:
            continue
        failed = [j for j in own if j["conclusion"] != "success"]
        badge = {
            "schemaVersion": 1,
            "label": label,
            "message": "failing" if failed else "passing",
            "color": "red" if failed else "brightgreen",
        }
        if logo:
            badge.update(namedLogo=logo, logoColor="white")
        with open(os.path.join(outdir, slug + ".json"), "w") as f:
            json.dump(badge, f)
        url = html.escape((failed or own)[0]["html_url"], quote=True)
        with open(os.path.join(outdir, slug + ".html"), "w") as f:
            f.write(f"""<!doctype html>
<meta charset="utf-8">
<meta http-equiv="refresh" content="0; url={url}">
<title>{html.escape(label)}: the latest build of epdfinfo</title>
<p>The latest build of epdfinfo on {html.escape(label)}:
<a href="{url}">{url}</a></p>
""")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
