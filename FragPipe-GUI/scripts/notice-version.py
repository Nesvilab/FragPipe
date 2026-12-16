#!/usr/bin/env python3
#
# This file is part of FragPipe.
#
# FragPipe is free software: you can redistribute it and/or modify
# it under the terms of the GNU General Public License as published by
# the Free Software Foundation, either version 3 of the License, or
# (at your option) any later version.
#
# FragPipe is distributed in the hope that it will be useful,
# but WITHOUT ANY WARRANTY; without even the implied warranty of
# MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
# GNU General Public License for more details.
#
# You should have received a copy of the GNU General Public License
# along with FragPipe. If not, see <https://www.gnu.org/licenses/>.

"""Moves the first line of the NOTICE kept for a tool of components.json (FragPipe-GUI/licenses/<tool>/NOTICE,
lib/licenses/<tool>/NOTICE for a Java library) to the version components.json pins, when the release changes nothing
the NOTICE covers.

The first line of such a NOTICE names the version it was checked against, as "GlycoReporter 0.2.3: third-party data in
its jar, glycoreporter-0.2.3.jar", and the package build fails while components.json pins another (Licenses.java). The
script compares the release zips of the two versions entry by entry, by the rules of NOTICES in
third_party_licenses/notices.py, and reads the diff of the tool's source between their commits. When what the NOTICE
covers is byte for byte the same, nothing else that is not the tool's own work is new or changed, and the diff adds no
line that looks like a license, a copyright or code from elsewhere, it changes the version in the first line (and in
the file names of the jar or zip in the others) and prints what it compared. Otherwise it prints every reason, leaves
the NOTICE as it is and exits with 1: a person checks the NOTICE against the release, changes what it must say, and
changes its first line. Tool updates (.github/workflows/tool-updates.yml) runs it in the commit of its pull request; by
hand:

    python FragPipe-GUI/scripts/notice-version.py <tool>
    python FragPipe-GUI/scripts/notice-version.py <tool> --dry-run
    python FragPipe-GUI/scripts/notice-version.py <tool> --since 0.2.2 [--to 0.2.3]

--since compares release 0.2.2 with --to's or the pinned version, whatever the NOTICE names; it changes the NOTICE only
when that names 0.2.2 and --to and --dry-run are not given.
Needs Python 3.11 or later, gh (logged in; most Nesvilab repositories are private) and git.
"""

import argparse
import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from third_party_licenses import common, notices  # noqa: E402


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("tool", help="the name of a components.json entry")
    parser.add_argument("--repo", type=Path, default=Path(__file__).resolve().parents[2],
                        help="the FragPipe repository (default: the one holding this script)")
    parser.add_argument("--since", metavar="VERSION", help="compare this release instead of the one the NOTICE names")
    parser.add_argument("--to", metavar="VERSION", help="with --since: compare with this release instead of the "
                                                        "pinned one; changes nothing")
    parser.add_argument("--dry-run", action="store_true", help="check, but change nothing")
    args = parser.parse_args(argv)
    if args.to and not args.since:
        parser.error("--to goes with --since")
    manifest = json.loads((args.repo / "components.json").read_text(encoding="utf-8"))
    tool = common.Tool.of(manifest, args.tool, args.repo)
    pinned = tool.version
    path = notices.rel(tool, notices.notice_path(tool))
    try:
        notice = notices.read_notice(tool)
    except notices.NeedsPerson as e:
        print(f"Needs a person: {e}")
        return 1
    if notice is None or notice.version is None:
        what = f"has no {path}" if notice is None else f"keeps {path}, whose first line names no version"
        print(f"{tool.name} {what}, so the package build checks no NOTICE of it against a version.")
        if not args.since:
            return 0
    if args.since:
        old, new = args.since, args.to or pinned
        write = not args.to and not args.dry_run and notice is not None and notice.version == old
        print(f"{tool.name}: comparing {old} with {new}" + ("" if args.to else " (pinned)")
              + (f"; {path} names {notice.version}" if notice is not None and notice.version else "") + ".",
              flush=True)
    else:
        if notice.version == pinned:
            print(f"{path} already names {tool.name} {pinned}, the version components.json pins.")
            return 0
        old, new = notice.version, pinned
        write = not args.dry_run
        print(f"{tool.name}: {path} names {old}, and components.json pins {new}.", flush=True)
    with common.workspace(f"notice-{tool.name}") as work:
        try:
            evidence = notices.check(tool, old, new, work)
            if write:
                data, names = notices.move(notice.data, old, new)
        except notices.NeedsPerson as e:
            print(f"Needs a person: {path} must be checked against {tool.name} {new}, as the script cannot confirm "
                  f"that nothing it covers changed since {old}:")
            for reason in e.reasons:
                print(f"  - {reason}")
            if write:
                print(f"{path} stays as it is.")
            return 1
    if not write:
        print(f"Nothing the NOTICE covers changed from {old} to {new}: {evidence}")
        return 0
    notices.write_atomically(notice.path, data)
    print(f"Moved the first line of {path} from {old} to {new}"
          + (f", and {notices.plural(names, 'file name')} of the jar or zip in the others" if names else "") + ".")
    print(f"Evidence: {evidence}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
