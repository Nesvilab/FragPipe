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

"""Writes FragPipe-GUI/licenses/<tool>/THIRD-PARTY-LICENSES.txt for a tool of components.json: the list of the
third-party software it bundles, which its release zips do not carry; and lib/THIRD-PARTY-LICENSES.txt, the list of
the GUI's Java libraries, the jars of lib/ (see third_party_licenses/gui.py).

A list holds what one package of FragPipe holds: a package is listed for a platform (and edition) only when the files
of that platform's release zips hold it, linked into a program, in a jar or as a file; build- and dev-only dependencies
are left out. When every package of FragPipe holds the same, the list is at the top of the tool's folder; else there is
one in windows/ and linux/, or in windows-academic/ and the like where a platform's editions differ. The build takes the
files at the top of the folder and those of the package's own folder (Licenses.keptFiles).

The file names every bundled package with its version and license, then gives the license texts. A text that is a
standard text of the repository's license-texts/ (which every package holds at its top) is given by its id, with the
copyright lines of each package it covers where the package's license asks a binary copy to carry them; a package whose
license gives a choice of one that does not (Apache-2.0 of "MIT OR Apache-2.0") is taken under it, as its group's
heading says, and listed without them. The build puts these texts in the package (Licenses.standardTexts). Every
other text, such as a NOTICE, is given verbatim, once. Its first line names the tool and the
version it was made for; writeLicenses<Platform> fails when components.json pins another version, so the file is
made again after each bump of the tool. Tool updates (.github/workflows/tool-updates.yml) does that in the commit of
its pull request; by hand:

    python FragPipe-GUI/scripts/third-party-licenses.py <tool> [<tool> ...]
    python FragPipe-GUI/scripts/third-party-licenses.py --all

A tool that is also downloaded outside FragPipe (standalone in TOOLS) gets a list for those downloads too, in
FragPipe-GUI/licenses-standalone/<tool>/THIRD-PARTY-LICENSES.txt: everything any of its packages holds, with every
license text in full, as no license-texts/ comes with such a download. publish_release.py of FragPipe-upgrader puts it
into the downloads it publishes.

How a tool's packages are found is set in TOOLS below; the code for each kind is in third_party_licenses/.
Needs Python 3.11 or later, gh (logged in; most Nesvilab repositories are private), git, for Rust tools cargo and
cargo-about (0.9.3, the version Tool updates installs), and pdftotext (of xpdf or poppler) when a Rust tool links
printpdf (none since fragdia 0.5.0).
"""

import argparse
import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

from third_party_licenses import common  # noqa: E402

# How each tool's bundled packages are found: "kind" picks the module of third_party_licenses/, "standalone" marks a
# tool also downloaded outside FragPipe (see above), the other keys are the kind's options. A tool not named here gets
# no list.
TOOLS = {
    # Rust programs: cargo-about over the Cargo.lock of the tool's repository at its pinned commit.
    "ptmprophet-rs": {"kind": "rust"},
    "fragcast": {"kind": "rust"},
    "fragnovo": {"kind": "rust"},
    "fragviz": {"kind": "rust"},
    "fragdia": {"kind": "rust"},
    "diatracer": {"kind": "rust", "standalone": True},
    "fragspeclib": {"kind": "rust"},
    "fragmeta": {"kind": "rust"},
    # Go program: the modules of vendor/ at the pinned commit, with the license files vendor/ keeps.
    "philosopher": {"kind": "go"},
    # Java programs whose jar bundles libraries (a fat or shaded jar).
    "msfragger": {"kind": "jar", "standalone": True},
    "ionquant": {"kind": "jar", "standalone": True},
    "fragnovo-client": {"kind": "jar"},
    "fragreporter": {"kind": "jar"},
    "dia-umpire": {"kind": "jar"},
    "msbooster": {"kind": "jar"},
    # The GUI's Java libraries, the jars of lib/ (batmass-io's among them, with what it bundles): one list,
    # lib/THIRD-PARTY-LICENSES.txt. batmass-io names it too, as Tool updates makes the lists of the tool it bumps.
    "fragpipe-gui": {"kind": "gui"},
    "batmass-io": {"kind": "gui"},
    # .NET program: the packages its *.deps.json names, with their NuGet licenses.
    "opair": {"kind": "dotnet"},
    # Third-party program that bundles native libraries without their notices.
    "percolator": {"kind": "native"},
    # Third-party program whose source archive holds the libraries compiled into it and the binaries built.
    "saintexpress": {"kind": "archive"},
}


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.split("\n\n")[0])
    parser.add_argument("tools", nargs="*", help="names of components.json entries")
    parser.add_argument("--all", action="store_true", help="every tool in TOOLS")
    parser.add_argument("--repo", type=Path, default=Path(__file__).resolve().parents[2],
                        help="the FragPipe repository (default: the one holding this script)")
    args = parser.parse_args(argv)
    names = list(TOOLS) if args.all else args.tools
    if not names:
        parser.error("name a tool, or pass --all")
    unknown = [n for n in names if n not in TOOLS]
    if unknown:
        parser.error("no list is made for " + ", ".join(unknown) + "; TOOLS names " + ", ".join(TOOLS))
    manifest = json.loads((args.repo / "components.json").read_text(encoding="utf-8"))
    made = set()
    for name in names:
        options = TOOLS[name]
        module = common.kind_module(options["kind"])
        gui = options["kind"] == "gui"
        if gui and "gui" in made:
            continue
        made.add(options["kind"] if gui else name)
        tool = module.tool(manifest, args.repo) if gui else common.Tool.of(manifest, name, args.repo)
        print(f"{tool.name} {tool.version}: {options['kind']}".replace(" :", ":"), flush=True)
        with common.workspace(tool.name) as work:
            result = module.collect(tool, options, work)
            if not gui:
                result.files = common.shipped_files(tool, work)
        written = module.write(tool, result) if gui else common.write(tool, result)
        if options.get("standalone"):
            written.append(common.write_standalone(tool, result))
        for out, count in written:
            print(f"  wrote {out.relative_to(args.repo)} ({count} packages)", flush=True)


if __name__ == "__main__":
    main()
