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

"""Rust programs: the crates linked into the shipped binary, from the tool's repository at its pinned commit.

cargo tree gives, for each target the release is built for, the crates the binary's package links: those its normal
dependencies reach, without build- and dev-dependencies and without proc-macro crates (which run in the compiler and
are not linked). cargo-about over the same manifest, features and
targets gives each crate's license expression and the license files it recognized; when it recognized none, the license
files at the top of the crate are taken as they are, but for a file that holds no text (only the path of another file
or an SPDX expression). The workspace's own crates are left out. What is linked but is no crate (the Rust standard
library, native libraries the build links, files the binary embeds) is added by hand below, from the build workflows of
Nesvilab/FragPipe-tools and from the binaries themselves."""

import gzip
import hashlib
import io
import json
import os
import re
import shutil
import struct
import subprocess
import tarfile
import tomllib
import zipfile
from pathlib import Path

from . import common, upstream

MSVC = "x86_64-pc-windows-msvc"
LINUX = "x86_64-unknown-linux-gnu"
PLATFORM_OF = {MSVC: "windows", LINUX: "linux"}

# cargo-about picks, of a crate offered under a choice of licenses, the first of these it allows: the permissive
# licenses that the Rust tools of Nesvilab allow, in the order their CLAUDE.md lists them, then other licenses crates
# use. cargo-about leaves out a crate
# none of whose choices is listed, which collect() reports.
ACCEPTED = ["MIT", "Apache-2.0", "BSD-2-Clause", "BSD-3-Clause", "ISC", "Zlib", "MPL-2.0", "Unlicense", "CC0-1.0",
            "0BSD", "MIT-0", "BSL-1.0", "Apache-2.0 WITH LLVM-exception", "Unicode-3.0", "Unicode-DFS-2016",
            "CDLA-Permissive-2.0", "NCSA", "OpenSSL", "bzip2-1.0.6", "BSD-1-Clause", "OFL-1.1", "Ubuntu-font-1.0",
            "WTFPL", "LGPL-2.1-or-later", "LGPL-2.1-only", "LGPL-2.1", "LGPL-2.0-or-later", "LGPL-2.0-only",
            "LGPL-3.0-or-later", "LGPL-3.0-only", "MPL-1.1", "GPL-2.0-or-later", "GPL-3.0-or-later",
            "AGPL-3.0-or-later", "IJG", "libpng-2.0"]

# File names that hold license terms. Other files cargo-about matched a license in (source files whose header
# carries one, data tables) are not taken as license texts.
# (not an SPDX document, such as the LICENSE.spdx of the tauri crates, which is metadata, not a license text)
LICENSE_NAME = re.compile(r"^(?!.*\.spdx$)(licen[cs]e|copying|copyright|unlicense|notice|patents|third[-_]party)"
                          r"([-._ ].*)?$", re.I)
NOTICE_NAME = re.compile(r"^notice([-._ ].*)?$", re.I)
# Folders of a crate whose license files cover no code the binary links.
SKIP_DIRS = {"tests", "test", "testdata", "test-data", "test_data", "benches", "bench", "examples", "example",
             "fuzz", "docs", "doc", ".github", "target", "ci", "scripts", "tools", "xtask"}

# License files below a crate's top folder that cover code it does not build in by default, or code listed as a
# package of its own (left out), and license files that are not otherwise taken: files whose names do not say they are
# license texts, and files at the top that cargo-about did not recognize beside those it did (added), by crate name.
NESTED_SKIP = {"libsqlite3-sys": ["sqlcipher"],  # SQLCipher is built only with the bundled-sqlcipher features
               "zstd-sys": ["zstd"],  # the Zstandard library, listed as Zstandard (collect)
               "rquickjs-sys": ["vendor/wasi-libc"],  # build.rs links it only for wasm32-unknown-unknown
               "libdbus-sys": ["vendor"]}  # its vendored dbus is built only with the vendored feature
NESTED_ADD = {"freetype-sys": ["freetype2/docs/FTL.TXT"],  # the FreeType License its LICENSE.TXT refers to
              "zstd-sys": ["LICENSE.BSD-3-Clause"]}  # the license of its generated bindings (LICENSE_OVERRIDE)

# Crates listed under another license than the one their Cargo.toml names, by name: (the license Cargo.toml names, as
# checked when this was set; the license listed, which covers what the crate compiles into the programs; why; the
# Cargo features the build must turn on for the crate for this to hold).
LICENSE_OVERRIDE = {
    "zstd-sys": ("MIT OR Apache-2.0", "(MIT OR Apache-2.0) AND BSD-3-Clause",
                 "its bindings to the Zstandard library are generated, and its LICENSE.BSD-3-Clause puts them under "
                 "the BSD-3-Clause license; the Zstandard library it compiles in is listed as Zstandard", ()),
    "rquickjs-sys": ("MIT", "MIT AND Unicode-3.0",
                     "the QuickJS it compiles in includes quickjs/libunicode-table.h, Unicode data under the Unicode "
                     "License v3, whose notice is given below", ()),
    "dpi": ("Apache-2.0 AND MIT", "Apache-2.0",
            "its MIT part, src/libm.rs under LICENSE-LIBM-MIT, is compiled only without its std feature, which the "
            "build turns on", ("std",)),
    "image": ("MIT OR Apache-2.0", "(MIT OR Apache-2.0) AND IJG",
              "the forward DCT of its JPEG encoder (src/codecs/jpeg/transform.rs, compiled with its jpeg feature) is "
              "translated from the Independent JPEG Group's libjpeg, under the IJG terms, whose notice is given below",
              ("jpeg",)),
}

# Crates whose files a build reaches only through a dependency edge the program does not use (see "prune" of TOOLS):
# the messages of the C code such a crate compiles in, which no program may hold (their Rust code shows by the source
# paths of its panics).
PRUNED_MARKERS = {"onig_sys": [b"too big number for repeat range"]}  # Oniguruma's regerror.c

# Source files a crate compiles in whose header carries a notice of its own, which no license file of the crate gives:
# the notice (the first comment of the file that holds a copyright line) is added to the crate's texts.
SOURCE_NOTICES = {"rquickjs-sys": ["quickjs/quickjs-c-atomics.h",  # included by quickjs.c (MIT, Marcin Kolny)
                                   "quickjs/libunicode-table.h"],  # included by libunicode.c (Unicode License v3)
                  "image": ["src/codecs/jpeg/transform.rs"]}  # translated from libjpeg's jfdctint.c (IJG terms)

# Texts a crate's files leave out, by crate name: (GitHub repository, commit, file, what it is). The commit must be
# one the crate's README names. unsafe-libyaml is libyaml translated to Rust "under the MIT license, same as
# libyaml", and its LICENSE-MIT has no copyright line; libyaml's License has it.
CLARIFY = {"unsafe-libyaml": [("yaml/libyaml", "2c891fc7a770e8ba2fec34fc6b545c672beb37e6", "License",
                               "the License of libyaml, which the crate translates to Rust")]}

# Crates without a license file whose .cargo_vcs_info.json names a commit their repository does not have, by (name,
# version): the commit whose folder of the crate holds the crate's files byte for byte (checked when this was set),
# and that folder; their texts are the license files at the root of the repository at that commit.
VCS_PINNED = {("pathfinder_geometry", "0.5.1"): ("1cd5966d3d7c3d395b6886d1ed63eb7b306f9be3", "geometry")}

# SPDX texts that FragPipe's license-texts/ does not hold come from this release of the SPDX License List.
SPDX_REPO, SPDX_TAG = "spdx/license-list-data", "v3.29.0"

# How each tool is built (the build-<tool>.yml workflow of Nesvilab/FragPipe-tools):
#   manifest: the manifest whose package makes the shipped binary, in the repository
#   package: that package
#   targets: the targets of the release builds
#   editions: edition -> Cargo features of its build (one build without features when absent)
#   members: workspace crates that are listed, as they come under licenses of their own
#   member_licenses: member -> (license, why) for a member whose Cargo.toml names no license: the license it is
#     listed under, and why
#   extra: the name in EXTRAS of a function giving the packages of what the binary holds that is no crate
#   embeds: (file of the repository, name, license, URL) of a table made from data under terms of their own that the
#     programs hold: a file they hold byte for byte, or a .rs file whose string literals they all hold
#   prune: crates that a dependency of the build pulls in but the program does not use, with all that only they reach
#     (cargo tree --prune); a program that holds a source path of one of these crates, or a message of PRUNED_MARKERS,
#     stops the run
TOOLS = {
    "ptmprophet-rs": {"manifest": "Cargo.toml", "package": "ptmprophet-rs", "targets": [MSVC, LINUX]},
    "fragcast": {"manifest": "Cargo.toml", "package": "fragcast_rust", "targets": [MSVC, LINUX],
                 "editions": {"academic": [], "commercial": ["commercial"]},
                 "embeds": [("src/unimod.tsv", "Unimod", "LicenseRef-Design-Science-License",
                             "https://www.unimod.org/")]},
    # candle-core 0.11 depends on tokenizers (with Oniguruma) for its GGUF tokenizer alone; fragnovo uses only its
    # pickle reader (src/ckpt.rs; src/gpu.rs is compiled only with the cuda feature, which the release builds leave off)
    "fragnovo": {"manifest": "Cargo.toml", "package": "fragnovo_rust", "targets": [MSVC, LINUX],
                 "editions": {"academic": [], "commercial": ["commercial"]}, "prune": ["tokenizers"]},
    "fragviz": {"manifest": "src-tauri/Cargo.toml", "package": "fragviz", "targets": [MSVC, LINUX],
                "extra": "fragviz_extra"},
    # fragprotinfer, a workspace member, is Nesvilab's closed-source protein inference (Nesvilab/FragProtInfer), part of
    # FragDIA itself, so it is not listed
    "fragdia": {"manifest": "Cargo.toml", "package": "fd-cli", "targets": [MSVC, LINUX],
                "editions": {"academic": [], "commercial": ["fd-cli/commercial"]},
                "extra": "fragdia_extra",
                "embeds": [("crates/fd-core/src/library/unimod.rs", "Unimod", "LicenseRef-Design-Science-License",
                            "https://www.unimod.org/")]},
    "diatracer": {"manifest": "crates/diatracer/Cargo.toml", "package": "diatracer", "targets": [MSVC, LINUX],
                  "editions": {"academic": [], "commercial": ["commercial"]}, "extra": "mzml_cv_extra"},
    "fragspeclib": {"manifest": "Cargo.toml", "package": "fragspeclib", "targets": [MSVC, LINUX]},
    # the Linux program holds the OpenSSL that openssl-src, a build dependency, compiles (openssl_c)
    "fragmeta": {"manifest": "Cargo.toml", "package": "fragmeta", "targets": [MSVC, LINUX]},
}

# The notices of the data that "embeds" of TOOLS name, by name: Unimod's, as unimod.obo and resources/unimod/NOTICE of
# FragPipe give it.
EMBED_NOTICES = {"Unimod": "Copyright (C) 2002-2006 Unimod; this information may be copied, distributed and/or "
                           "modified under certain conditions, but it comes WITHOUT ANY WARRANTY; see the accompanying "
                           "Design Science License for more details"}


def collect(tool, options, work):
    spec = TOOLS[tool.name]
    src = tool.checkout(work)
    manifest = src / spec["manifest"]
    targets = spec["targets"]
    editions = spec.get("editions") or {None: []}
    crates = {}  # (name, version) -> dict(package, about, keys: the packages of FragPipe whose programs link it,
    # features: the Cargo features the builds turn on for it)
    members = set()
    resolved = {}  # (name, version) -> package of cargo metadata, of every edition's build, build dependencies included
    for edition, features in editions.items():
        meta, unlocked = metadata(manifest, features)
        if unlocked:
            common.warn(f"{tool.name}: {spec['manifest']} at {tool.commit} has no Cargo.lock, or one out of date; the "
                        f"list names the crates cargo resolves today, which may not be those the release was built "
                        f"from (FragSpecLib's releases up to 0.7.2 have none)")
        by_key = {(p["name"], p["version"]): p for p in meta["packages"]}
        resolved.update(by_key)
        by_id = {p["id"]: (p["name"], p["version"]) for p in meta["packages"]}
        turned_on = {by_id[n["id"]]: set(n.get("features", ())) for n in (meta.get("resolve") or {}).get("nodes", ())}
        members |= {p["name"] for p in meta["packages"] if p["id"] in meta["workspace_members"]}
        about, _ = cargo_about(manifest, targets, features, work)
        for target in targets:
            linked = linked_crates(manifest, target, features, spec["package"], spec.get("prune", ()))[0]
            if spec.get("prune"):
                pruned = linked_crates(manifest, target, features, spec["package"])[0] - linked
                check_pruned(tool, work, PLATFORM_OF[target], edition, pruned)
            for key in linked:
                entry = crates.setdefault(key, {"package": by_key[key], "keys": set(), "about": None,
                                                "features": set()})
                entry["keys"].add((PLATFORM_OF[target], edition))
                entry["features"] |= turned_on.get(key, set())
                if key in about and entry["about"] is None:
                    entry["about"] = about[key]

    packages = []
    for (name, version), entry in sorted(crates.items()):
        if name in members and name not in spec.get("members", ()):
            continue
        pkg = entry["package"]
        root = Path(pkg["manifest_path"]).parent
        found = entry["about"] or {"license": None, "paths": []}
        license = spdx_or(found["license"] or pkg.get("license") or None)
        assumed = spec.get("member_licenses", {}).get(name) if name in spec.get("members", ()) else None
        if assumed and license in (None, "", "Unknown"):  # cargo-about says Unknown for a crate that names none
            license = assumed[0]
        if not license and pkg.get("license_file"):
            license = None  # a license-file license: none named, the file is its text
        if name in LICENSE_OVERRIDE:
            declared, listed_as, _, needs = LICENSE_OVERRIDE[name]
            if license != declared or not set(needs) <= entry["features"]:
                raise SystemExit(f"{name} {version}: its Cargo.toml names {license!r} and the build turns on its "
                                 f"features {', '.join(sorted(entry['features'])) or 'none'}; check LICENSE_OVERRIDE")
            license = listed_as
        paths = [Path(p) for p in found["paths"] if LICENSE_NAME.match(Path(p).name) and holds_text(Path(p))]
        reuse = []  # copyright lines of the REUSE layout, for its texts
        if not paths:
            paths = sorted(p for p in root.iterdir() if LICENSE_NAME.match(p.name) and holds_text(p))
            if pkg.get("license_file") and holds_text(root / pkg["license_file"]):
                paths.append(root / pkg["license_file"])
            if not paths and (root / "LICENSES").is_dir():  # the REUSE layout: LICENSES/<SPDX id>.txt
                paths = sorted(p for p in (root / "LICENSES").iterdir() if p.is_file())
                reuse = reuse_copyright(root)
        paths += sorted(p for p in root.iterdir() if p.is_file() and NOTICE_NAME.match(p.name))
        inner = nested_license_files(root, NESTED_SKIP.get(name, ()))
        inner += [root / f for f in NESTED_ADD.get(name, ()) if (root / f).is_file()]
        paths += inner
        texts = []
        seen = set()
        for p in paths:
            key = os.path.normcase(str(p.resolve()))
            if key in seen or not p.is_file():
                continue
            seen.add(key)
            text = upstream.decode(p.read_bytes())
            added = [r for r in reuse if r not in text]
            if added and p.parent.name == "LICENSES":  # REUSE keeps the copyright lines apart from the texts
                text = "\n".join(added) + "\n\n" + text
            texts.append(text)
        crate = (f"https://static.crates.io/crates/{name}/{name}-{version}.crate"
                 if (pkg.get("source") or "").startswith("registry+") else "")
        if not texts and (name, version) in VCS_PINNED:
            texts = pinned_license_texts(pkg.get("repository"), name, version)[0]
        elif not texts and name in spec.get("members", ()):
            texts, crate = member_license(tool, src, root, pkg, license)
        elif not texts:
            texts = vcs_license_texts(root, pkg.get("repository"), name, version)[0]
        texts += [source_notice(root, rel, name) for rel in SOURCE_NOTICES.get(name, ())]
        for repo, commit, path, _ in CLARIFY.get(name, ()):
            texts.append(clarify_text(root, name, version, repo, commit, path))
        url = pkg.get("repository") or (f"https://crates.io/crates/{name}/{version}"
                                        if (pkg.get("source") or "").startswith("registry+") else "")
        if not url and name in spec.get("members", ()):  # the crate's folder in the tool's repository
            url = f"{tool.source_url}/tree/{tool.commit}/{root.relative_to(src).as_posix()}"
        packages += common.ship([upstream.package(name, version, license, url, texts, crate)], entry["keys"])

    sqlite = next((e for (n, _), e in crates.items() if n == "libsqlite3-sys"), None)
    header = Path(sqlite["package"]["manifest_path"]).parent / "sqlite3" / "sqlite3.h" if sqlite else None
    if header and header.is_file():
        text = upstream.decode(header.read_bytes())
        version = re.search(r'#define SQLITE_VERSION\s+"([^"]+)"', text)
        packages += common.ship([upstream.package("SQLite", version.group(1) if version else "", "blessing",
                                                  "https://www.sqlite.org/", [sqlite_blessing(text)])],
                                sqlite["keys"])

    zstd = next((e for (n, _), e in crates.items() if n == "zstd-sys"), None)
    if zstd:
        packages += zstandard(tool, work, zstd)

    openssl_src = [p for (n, _), p in resolved.items() if n == "openssl-src"]
    if openssl_src:
        packages += openssl_c(tool, work, openssl_src)

    packages += rust_std(tool, rust_toolchain(tool, src, work), work)
    packages += native_runtimes(tool, src, work)
    packages += crate_data(tool, work, [(e["package"], e["keys"]) for e in crates.values()])
    if spec.get("extra"):
        packages += EXTRAS[spec["extra"]](tool, src, work)
    for path, name, license, url in spec.get("embeds", ()):
        packages += embedded_table(tool, src, work, path, name, license, url)
    return common.Result(f"the Cargo.lock of {tool.source_url} at {tool.commit} (cargo tree and cargo-about)",
                         packages)


# The texts a stub license file may name instead of holding one: SPDX ids and the words that join them.
STUB_WORDS = {w for a in ACCEPTED for w in a.split()} | {"AND", "OR", "WITH", "and", "or", "with"}


def holds_text(path):
    """Whether the license file {path} holds a text: not when it holds only the relative path of another file (a
    symbolic link as a .crate packs it, "../LICENSE") or only an SPDX expression ("MIT OR Apache-2.0")."""
    if not path.is_file():
        return False
    text = upstream.decode(path.read_bytes()).strip()
    if "\n" in text or len(text) > 200:
        return True
    if re.fullmatch(r"(\.{1,2}/)+\S+", text):
        return False
    words = [w for w in re.split(r"[\s()/]+", text) if w]
    return not words or not all(w in STUB_WORDS for w in words)


def reuse_copyright(root):
    """The copyright lines that the REUSE files of the crate at {root} give all of its files: the Copyright fields of
    the "Files: *" paragraphs of .reuse/dep5, or the SPDX-FileCopyrightText of the annotations of REUSE.toml for "**".
    Each line starts with "Copyright"."""
    found = []
    dep5 = root / ".reuse" / "dep5"
    if dep5.is_file():
        for paragraph in re.split(r"\n\s*\n", upstream.decode(dep5.read_bytes())):
            fields = dict(re.findall(r"^([A-Za-z-]+):[ \t]*(.*(?:\n[ \t]+.*)*)", paragraph, re.M))
            if "*" in fields.get("Files", "").split():
                found += [line.strip() for line in fields.get("Copyright", "").split("\n") if line.strip()]
    toml = root / "REUSE.toml"
    if toml.is_file():
        for a in tomllib.loads(upstream.decode(toml.read_bytes())).get("annotations", []):
            paths = [a.get("path")] if isinstance(a.get("path"), str) else a.get("path") or []
            if "**" in paths:
                text = a.get("SPDX-FileCopyrightText") or []
                found += [text] if isinstance(text, str) else text
    return [f if re.match(r"(?i)copyright\b|\(c\)|©", f) else f"Copyright {f}" for f in dict.fromkeys(found)]


def sqlite_blessing(header):
    """The blessing that the header comment of sqlite3.h {header} gives in place of a license, without the comment
    marks and the date above it."""
    m = re.match(r"/\*\n(.*?\n)\*{20,}", header, re.S)
    lines = [re.sub(r"^\*\*( |$)", "", line) for line in (m.group(1) if m else "").split("\n")]
    start = next((i for i, line in enumerate(lines) if line.startswith("The author disclaims copyright")), None)
    if start is None:
        raise SystemExit("sqlite3.h does not start with the blessing; find out how SQLite gives its terms now")
    return "\n".join(lines[start:]).strip()


ZSTD_MESSAGE = b"Unknown frame descriptor"  # an error message of zstd's lib/common/error_private.c


def zstandard(tool, work, entry):
    """The packages of the Zstandard library that zstd-sys compiles in (its folder zstd/; NESTED_SKIP leaves its
    texts out of zstd-sys's), listed for the packages of FragPipe whose programs hold its messages."""
    root = Path(entry["package"]["manifest_path"]).parent
    h = upstream.decode((root / "zstd" / "lib" / "zstd.h").read_bytes())
    version = ".".join(re.search(rf"#define ZSTD_VERSION_{p}\s+(\d+)", h).group(1)
                       for p in ("MAJOR", "MINOR", "RELEASE"))
    held = [k for k, d in release_programs(tool, work).items() if ZSTD_MESSAGE in d]
    on = set(entry["keys"]) & holders(tool, held)
    if not on:
        raise SystemExit(f"{tool.name}: no program that links zstd-sys holds zstd's messages; find out whether it "
                         "compiles the Zstandard library in")
    texts = [upstream.decode((root / "zstd" / f).read_bytes()) for f in ("LICENSE", "COPYING")]
    return common.ship([upstream.package("Zstandard", version, "BSD-3-Clause OR GPL-2.0-only",
                                         f"https://github.com/facebook/zstd/tree/v{version}", texts)], on)


def openssl_c(tool, work, packages):
    """The packages of OpenSSL that openssl-src compiles into a program (the vendored feature of openssl-sys): a build
    dependency, which cargo tree and cargo-about leave out of the crates a program links. Listed for the packages of
    FragPipe whose programs hold OpenSSL's version text ("OpenSSL <version>"), with its license from the sources the
    crate compiles (openssl/LICENSE.txt)."""
    found = []
    programs = release_programs(tool, work)
    for pkg in packages:
        root = Path(pkg["manifest_path"]).parent
        version = pkg["version"].split("+", 1)[-1]  # openssl-src 300.6.1+3.6.3 compiles OpenSSL 3.6.3
        held = [k for k, d in programs.items() if f"OpenSSL {version} ".encode() in d]
        if not held:
            continue  # a build that does not turn on the vendored feature, or a target that does not link OpenSSL
        text = upstream.decode((root / "openssl" / "LICENSE.txt").read_bytes())
        found += common.ship([upstream.package("OpenSSL", version, "Apache-2.0",
                                               f"https://github.com/openssl/openssl/tree/openssl-{version}", [text])],
                             holders(tool, held))
    if not found:
        raise SystemExit(f"{tool.name}: openssl-src is in its build, but no program holds OpenSSL's version text as "
                         "openssl_c looks for it; find out whether a program compiles OpenSSL in")
    return found


def embedded_table(tool, src, work, path, name, license, url):
    """The packages of the table {path} of the repository that the programs hold ("embeds" of TOOLS): a .rs
    file whose string literals a program holds, each, else a file it holds byte for byte."""
    file = src / path
    if not file.is_file():
        raise SystemExit(f"{tool.name}: {path} is not in the repository; check embeds of TOOLS")
    data = file.read_bytes().replace(b"\r\n", b"\n")
    if file.suffix == ".rs":
        literals = set(re.findall(rb'"([^"\\\n]+)"', data))
        held = [k for k, d in release_programs(tool, work).items() if literals and all(s in d for s in literals)]
    else:
        held = [k for k, d in release_programs(tool, work).items() if data in d]
    if not held:
        raise SystemExit(f"{tool.name}: no program holds {path} as rust.py looks for it; check embeds of TOOLS")
    text = upstream.repo_license_text(tool, license)
    notice = EMBED_NOTICES.get(name)
    return common.ship([upstream.package(name, "", license, url, [f"{notice}\n\n{text}" if notice else text])],
                       holders(tool, held))


CRATE_SOURCE_PATH = re.compile(rb"[/\\]([A-Za-z0-9_-]+?)-(\d+\.\d+\.\d+(?:[-+][0-9A-Za-z.+-]+)?)[/\\]src[/\\]")


def check_pruned(tool, work, platform, edition, pruned):
    """Stops the run when a program of the package of FragPipe ({platform}, {edition}) holds a source path of a crate
    of {pruned} ((name, version) pairs that "prune" of TOOLS drops) or a message of its PRUNED_MARKERS."""
    for key, data in release_programs(tool, work).items():
        if (platform, edition) not in tool.keys_of_member(key):
            continue
        shown = {(n.decode(), v.decode()) for n, v in CRATE_SOURCE_PATH.findall(data)} & pruned
        shown |= {(n, v) for n, v in pruned for m in PRUNED_MARKERS.get(n, ()) if m in data}
        if shown:
            raise SystemExit(f"{tool.name}: {key} holds {', '.join(sorted(f'{n} {v}' for n, v in shown))}, which "
                             "prune of TOOLS drops; list them again")


DEPRECATED = {"LGPL-2.1": "LGPL-2.1-only", "LGPL-2.0": "LGPL-2.0-only", "LGPL-3.0": "LGPL-3.0-only",
              "GPL-2.0": "GPL-2.0-only", "GPL-3.0": "GPL-3.0-only", "AGPL-3.0": "AGPL-3.0-only"}


def spdx_or(license):
    """{license} with the old "A/B" form of Cargo.toml written as the SPDX "A OR B", and deprecated GNU ids as the
    ids that replace them."""
    if license and "/" in license and " " not in license.strip():
        license = " OR ".join(license.split("/"))
    if license:
        license = " ".join(DEPRECATED.get(t, t) for t in license.split(" "))
    return license


def listed(items):
    """{items} as an English list: "a", "a and b", "a, b and c"."""
    items = list(items)
    return ", ".join(items[:-1]) + " and " + items[-1] if len(items) > 1 else "".join(items)


def run_cargo(args, cwd):
    """Runs cargo with --locked; when the lock file is not up to date, again without it. Returns (stdout, whether
    --locked had to be dropped)."""
    env = dict(os.environ, CARGO_TERM_COLOR="never")
    result = subprocess.run(args + ["--locked"], cwd=cwd, env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    if result.returncode == 0:
        return result.stdout, False
    err = result.stderr.decode("utf-8", "replace")
    if "--locked" not in err and "lock file" not in err.lower():
        raise SystemExit(f"{' '.join(args)} failed:\n{err}")
    result = subprocess.run(args, cwd=cwd, env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    if result.returncode != 0:
        raise SystemExit(f"{' '.join(args)} failed:\n{result.stderr.decode('utf-8', 'replace')}")
    return result.stdout, True


def metadata(manifest, features):
    args = ["cargo", "metadata", "--format-version", "1", "--manifest-path", str(manifest)]
    if features:
        args += ["--features", ",".join(features)]
    out, unlocked = run_cargo(args, manifest.parent)
    return json.loads(out), unlocked


def linked_crates(manifest, target, features, package, prune=()):
    """(name, version) of each package a binary of {package} links on {target}: cargo tree over its normal
    dependencies (no build- or dev-dependencies) without proc-macro crates, with the resolver's features, and without
    the crates {prune} and what only they reach."""
    args = ["cargo", "tree", "--manifest-path", str(manifest), "-p", package, "--target", target,
            "-e", "normal,no-proc-macro", "--prefix", "none", "--format", "{p}"]
    for p in prune:
        args += ["--prune", p]
    if features:
        args += ["--features", ",".join(features)]
    out, unlocked = run_cargo(args, manifest.parent)
    found = set()
    for line in out.decode("utf-8").splitlines():
        parts = line.split()
        if len(parts) >= 2 and parts[1].startswith("v"):
            found.add((parts[0], parts[1][1:]))
    return found, unlocked


def cargo_about(manifest, targets, features, work):
    """{(name, version): {"license": expression, "paths": license files}} from cargo-about's JSON output."""
    config = Path(work) / "about.toml"
    # private.ignore leaves out the crates whose Cargo.toml says publish = false: the tool's own workspace crates, which
    # collect() leaves out anyway, and whose own license, as FragDIA's LicenseRef-Proprietary from 0.11.0, ACCEPTED
    # does not hold, so cargo-about would stop at it. No crate the Rust tools lock comes from git, the one other kind
    # that can say publish = false; one that did would get its license and texts from its Cargo.toml and files instead.
    config.write_text("accepted = [" + ", ".join(json.dumps(a) for a in ACCEPTED) + "]\n"
                      "targets = [" + ", ".join(json.dumps(t) for t in targets) + "]\n"
                      "ignore-build-dependencies = true\nignore-dev-dependencies = true\n"
                      "private = { ignore = true }\n", encoding="utf-8")
    # A feature of a workspace member is named member/feature; the file name takes it with the slash replaced.
    out = Path(work) / ("about-" + "-".join(f.replace("/", "_") for f in features or ["default"]) + ".json")
    args = ["cargo", "about", "generate", "--format", "json", "-c", str(config), "-m", str(manifest),
            "-o", str(out)]
    if features:
        args += ["--features", " ".join(features)]
    _, unlocked = run_cargo(args, manifest.parent)
    data = json.loads(out.read_text(encoding="utf-8"))
    found = {}
    for c in data["crates"]:
        p = c["package"]
        found[(p["name"], p["version"])] = {"license": c.get("license") or None, "paths": []}
    for lic in data["licenses"]:
        if not lic.get("source_path"):
            continue  # cargo-about's standard text, not a file of the crate
        for used in lic["used_by"]:
            key = (used["crate"]["name"], used["crate"]["version"])
            entry = found.setdefault(key, {"license": used["crate"].get("license"), "paths": []})
            if lic["source_path"] not in entry["paths"]:
                entry["paths"].append(lic["source_path"])
    return found, unlocked


def vcs_license_texts(root, repository, name, version):
    """The license files of the GitHub repository the crate {name} {version} at {root} was published from, at the
    commit .cargo_vcs_info.json names: those of the crate's folder (path_in_vcs), else those at the root; without that
    file (a crate patched in from a folder of the tool's repository, too), those at the root at the tag of {version}.
    Empty when there are none."""
    m = re.match(r"https?://github\.com/([^/]+/[^/#?]+)", repository or "")
    if not m:
        return [], None
    repo = m.group(1).removesuffix(".git")
    info = root / ".cargo_vcs_info.json"
    if info.is_file():
        vcs = json.loads(info.read_text(encoding="utf-8"))
        refs = [vcs.get("git", {}).get("sha1")]
        folders = [vcs.get("path_in_vcs", ""), ""]
    else:  # no commit recorded: the tag of the crate's version
        refs = [version, f"v{version}", f"{name}-v{version}", f"{name}-{version}"]
        folders = [""]
    for ref in [r for r in refs if r]:
        for folder in dict.fromkeys(folders):
            try:
                names = [n for n in upstream.github_list(repo, ref, folder) if LICENSE_NAME.match(n)]
            except subprocess.CalledProcessError:
                continue
            if names:
                how = "commit" if len(ref) == 40 and info.is_file() else "tag"
                return [upstream.github_text(repo, ref, f"{folder}/{n}".lstrip("/")) for n in names], how
    return [], None


def github_repo(repository):
    """owner/name of a GitHub repository URL, or None."""
    m = re.match(r"https?://github\.com/([^/]+/[^/#?]+)", repository or "")
    return m.group(1).removesuffix(".git") if m else None


def pinned_license_texts(repository, name, version):
    """(the license files at the root of the repository of {name} {version} at the commit VCS_PINNED gives, where
    they are from)."""
    commit, folder = VCS_PINNED[(name, version)]
    repo = github_repo(repository)
    names = [n for n in upstream.github_list(repo, commit) if LICENSE_NAME.match(n)] if repo else []
    if not names:
        raise SystemExit(f"{name} {version}: {repository} holds no license file at {commit}; check VCS_PINNED")
    return ([upstream.github_text(repo, commit, n) for n in names],
            f"{repo} at {commit[:10]}, {folder}/; {', '.join(names)}")


def repo_text(tool, license_id):
    """The text FragPipe keeps in license-texts/ for {license_id} (as the build finds it, an -only or -or-later id by
    the file of its base id), and that file's name; (None, None) when it keeps none."""
    for name in dict.fromkeys([license_id, re.sub(r"-(only|or-later)$", "", license_id)]):
        text = upstream.repo_license_text(tool, name)
        if text:
            return text, f"license-texts/{name}.txt"
    return None, None


def spdx_text(tool, license_id):
    """(the text of the SPDX license {license_id}, where it is from): FragPipe's license-texts/, else the SPDX License
    List release SPDX_TAG."""
    text, where = repo_text(tool, license_id)
    if text:
        return text, f"{where} of FragPipe"
    return upstream.github_text(SPDX_REPO, SPDX_TAG, f"text/{license_id}.txt"), \
        f"text/{license_id}.txt of {SPDX_REPO} {SPDX_TAG}"


def member_license(tool, src, root, pkg, license):
    """(texts, source location) for a crate of the tool's own workspace that comes under a license of its own and
    holds no license file: its texts are those of license-texts/ for the ids of its license."""
    rel = root.relative_to(src).as_posix()
    ids = [i for i in re.split(r"[\s()]+", license or "") if i and i not in ("AND", "OR", "WITH")]
    found = [repo_text(tool, i) for i in ids]
    if not ids or any(t is None for t, _ in found):
        raise SystemExit(f"{tool.name}: the workspace crate {pkg['name']} ({rel}) names the license {license!r}, "
                         "whose text license-texts/ does not hold")
    return [t for t, _ in found], f"{tool.source_url}/tree/{tool.commit}/{rel}"


def comment_notice(text, what):
    """The notice in the header of the C source {text}: its first comment that holds a copyright line, without the
    comment marks; {what} names the file in errors."""
    for m in re.finditer(r"/\*(.*?)\*/", text, re.S):
        if re.search(r"copyright", m.group(1), re.I):
            lines = [re.sub(r"^\s*\*( |$)", "", line).rstrip() for line in m.group(1).strip().split("\n")]
            indent = min((len(line) - len(line.lstrip()) for line in lines[1:] if line), default=0)
            return "\n".join(lines[:1] + [line[indent:] for line in lines[1:]]).strip()
    raise SystemExit(f"{what} has no comment with a copyright line")


def source_notice(root, rel, name):
    """The notice in the header of the source file {rel} of the crate at {root} (comment_notice)."""
    path = root / rel
    if not path.is_file():
        raise SystemExit(f"{name}: {rel} is not in the crate; check SOURCE_NOTICES")
    return comment_notice(upstream.decode(path.read_bytes()), f"{name}: {rel} (check SOURCE_NOTICES)")


def clarify_text(root, name, version, repo, commit, path):
    """{path} of {repo} at {commit}, after checking that the README of the crate at {root} names that commit."""
    readmes = [p for p in root.iterdir() if p.is_file() and p.name.lower().startswith("readme")]
    if not any(commit in p.read_text(encoding="utf-8", errors="replace") for p in readmes):
        raise SystemExit(f"{name} {version}: its README does not name {repo} at {commit}; check CLARIFY")
    return upstream.github_text(repo, commit, path)


def nested_license_files(root, skip=()):
    """License files of the crate at {root} below its top folder, leaving out tests, examples and the like, and the
    folders {skip} (relative to {root})."""
    out = []
    skipped = {os.path.normcase(str(root / s)) for s in skip}
    for dirpath, dirnames, filenames in os.walk(root):
        dirnames[:] = sorted(d for d in dirnames if d.lower() not in SKIP_DIRS and not d.startswith(".")
                             and os.path.normcase(os.path.join(dirpath, d)) not in skipped)
        if Path(dirpath) == root:
            continue
        for f in sorted(filenames):
            if LICENSE_NAME.match(f) and not f.lower().endswith((".rs", ".c", ".h", ".py", ".sh")):
                out.append(Path(dirpath) / f)
    return out


def rust_toolchain(tool, src, work):
    """The Rust version the release was built with: the one the repository's toolchain file pins, else the one
    build-info.json of the release gives, else the installed one."""
    for folder in (src, (src / TOOLS[tool.name]["manifest"]).parent):
        for name in ("rust-toolchain.toml", "rust-toolchain"):
            f = folder / name
            if f.is_file():
                m = re.search(r'channel\s*=\s*"([^"]+)"', f.read_text(encoding="utf-8")) or \
                    re.match(r"\s*(\S+)", f.read_text(encoding="utf-8"))
                if m and re.match(r"\d+\.\d+(\.\d+)?$", m.group(1)):
                    return m.group(1)
    info = upstream.build_info(tool, work)
    versions = sorted({t.get("rust") for t in (info or {}).get("toolchains", {}).values() if t.get("rust")})
    if len(versions) == 1:
        return versions[0]
    out = subprocess.run(["rustc", "--version"], check=True, stdout=subprocess.PIPE, text=True).stdout
    return out.split()[1]


RUST_REPO = "rust-lang/rust"
# The paths of the standard library's sources that REUSE.toml of rust-lang/rust gives notices, and whether they are
# listed: a part the targets of the release builds compile and whose notice is not the library's own. A path not
# named here stops the run.
STD_REUSE = {"library/**": False,  # the notice of the whole tree, the standard library's own
             "library/backtrace/**": True, "library/core/src/unicode/unicode_data.rs": True,
             "library/std/src/sync/mpmc/**": True,
             "library/std/src/sys/sync/mutex/fuchsia.rs": False}  # Fuchsia only
# How a program shows crates.io crates the standard library is built with: the source paths of their panics, under
# the folder the Rust release build remaps its crates to (/rust/deps, later /cargo/registry/<hash>). Used as a check.
STD_CRATE_PATH = re.compile(rb"/(?:rust/deps|cargo/registry/[0-9a-f]{16})[/\\]([A-Za-z0-9_-]+?)-"
                            rb"(\d+\.\d+\.\d+(?:[-+][0-9A-Za-z.+-]+)?)[/\\]")
# Where the Rust releases are: rust-src-<version>.tar.xz holds library/ of the release (the library's sources, its
# Cargo.lock and the crates.io crates it vendors), with its sha256 in rust-src-<version>.tar.xz.sha256.
RUST_DIST = "https://static.rust-lang.org/dist"
# The Cargo features of std in the release build of the standard library (std_features of src/bootstrap at the
# release tag): rust.std-features, whose default is panic-unwind, and backtrace, as rust.backtrace is on by default;
# the dist builds of the release targets set neither (src/ci of rust-lang/rust). The other features bootstrap may
# give (profiler, compiler-builtins-c, llvm-libunwind) bring in no crates.io crate that a program links.
STD_FEATURES = ["backtrace", "panic-unwind"]

_STD_CRATES = {}


def std_crates(version, targets, work):
    """({target: {(name, version)}}, {(name, version): checksum}): the crates.io crates that std depends on in the Rust
    release {version} on each of {targets}, and their checksums in library/Cargo.lock. cargo tree reads library/ of
    the release's rust-src component (its manifests only; nothing of it is built or run): the normal dependencies of
    std with STD_FEATURES, from the crates the component vendors."""
    key = (version, tuple(targets))
    if key in _STD_CRATES:
        return _STD_CRATES[key]
    name = f"rust-src-{version}.tar.xz"
    data = upstream.url_bytes(f"{RUST_DIST}/{name}")
    if hashlib.sha256(data).hexdigest() != upstream.url_bytes(f"{RUST_DIST}/{name}.sha256").decode("ascii").split()[0]:
        raise SystemExit(f"{name}: its sha256 is not the one {RUST_DIST}/{name}.sha256 gives")
    library = Path(work) / f"rust-src-{version}" / "library"
    prefix = f"rust-src-{version}/rust-src/lib/rustlib/src/rust/library/"
    with tarfile.open(fileobj=io.BytesIO(data), mode="r:xz") as tar:
        for member in tar:
            if not member.isfile() or not member.name.startswith(prefix):
                continue
            parts = member.name[len(prefix):].split("/")
            if any(p in ("", ".", "..") or ":" in p or "\\" in p for p in parts):
                raise SystemExit(f"{name}: {member.name} is no plain path")
            dest = library.joinpath(*parts)
            dest.parent.mkdir(parents=True, exist_ok=True)
            dest.write_bytes(tar.extractfile(member).read())
    lock = (library / "Cargo.lock").read_text(encoding="utf-8")
    if common.normalized(lock) != common.normalized(upstream.github_text(RUST_REPO, version, "library/Cargo.lock")):
        raise SystemExit(f"{name}: its library/Cargo.lock is not that of {RUST_REPO} at {version}")
    checksums = {(n, v): c for n, v, c in re.findall(r'\[\[package\]\]\nname = "([^"]+)"\nversion = "([^"]+)"\n'
                                                     r'source = "registry\+[^"]+"\nchecksum = "([0-9a-f]{64})"', lock)}
    env = dict(os.environ, CARGO_TERM_COLOR="never", RUSTC_BOOTSTRAP="1")  # the manifests use cargo-features
    by_target = {}
    for target in targets:
        args = ["cargo", "tree", "--manifest-path", str(library / "Cargo.toml"), "-p", "std", "--target", target,
                "-e", "normal,no-proc-macro", "--features", ",".join(f"std/{f}" for f in STD_FEATURES),
                "--prefix", "none", "--format", "{p}", "--locked", "--offline",
                "--config", 'source.crates-io.replace-with="vendored-sources"',
                "--config", f'source.vendored-sources.directory="{(library / "vendor").as_posix()}"']
        result = subprocess.run(args, cwd=library, env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        if result.returncode != 0:
            raise SystemExit(f"cargo tree over library/ of {name} failed:\n{result.stderr.decode('utf-8', 'replace')}")
        # a vendored crates.io crate is "name vX.Y.Z"; a crate of library/ has its path after it
        found = {(p[0], p[1][1:]) for p in (line.split() for line in result.stdout.decode("utf-8").splitlines())
                 if len(p) == 2 and p[1].startswith("v")}
        unknown = sorted(f"{n} {v}" for n, v in found if (n, v) not in checksums)
        if unknown:
            raise SystemExit(f"{name}: library/Cargo.lock records no checksum of {', '.join(unknown)}")
        by_target[target] = found
    _STD_CRATES[key] = by_target, checksums
    return _STD_CRATES[key]


def rust_std(tool, version, work):
    """The packages of the Rust standard library of the Rust release {version}: the library itself; its
    compiler_builtins, which every Rust binary links; the parts of its sources with notices of their own; and the
    crates.io crates that std depends on for the targets of the release builds (std_crate_packages)."""
    url = f"https://github.com/{RUST_REPO}/tree/{version}"
    texts = [upstream.github_text(RUST_REPO, version, f) for f in ("COPYRIGHT", "LICENSE-APACHE", "LICENSE-MIT")]
    packages = [upstream.package("Rust standard library", version, "MIT OR Apache-2.0", url, texts)]

    cb = "library/compiler-builtins"
    manifest = upstream.github_text(RUST_REPO, version, f"{cb}/compiler-builtins/Cargo.toml")
    cb_version = re.search(r'^version\s*=\s*"([^"]+)"', manifest, re.M).group(1)
    cb_license = re.search(r'^license\s*=\s*"([^"]+)"', manifest, re.M).group(1)
    packages.append(upstream.package(
        "compiler_builtins (of the Rust standard library)", cb_version, cb_license, f"{url}/{cb}",
        [upstream.github_text(RUST_REPO, version, f"{cb}/LICENSE.txt"),
         upstream.github_text(RUST_REPO, version, f"{cb}/libm/LICENSE.txt")]))

    reuse = tomllib.loads(upstream.github_text(RUST_REPO, version, "REUSE.toml"))
    for a in reuse.get("annotations", []):
        paths = [a["path"]] if isinstance(a["path"], str) else a["path"]
        for path in [p for p in paths if p.startswith("library/")]:
            if path not in STD_REUSE:
                raise SystemExit(f"REUSE.toml of {RUST_REPO} at {version} gives {path} a notice of its own; find out "
                                 "whether the release targets compile it and add it to STD_REUSE")
            if not STD_REUSE[path]:
                continue
            folder = path.removesuffix("/**")
            license = a["SPDX-License-Identifier"]
            holders = a["SPDX-FileCopyrightText"]
            holders = [holders] if isinstance(holders, str) else holders
            part_texts = std_part_texts(version, folder, license)
            # the copyright lines REUSE.toml gives the part, before its first text (or as its only one)
            rights = [f"Copyright {h}" for h in holders if h not in "\n".join(part_texts)]
            if rights:
                part_texts = ["\n".join(rights) + ("\n\n" + part_texts[0] if part_texts else "")] + part_texts[1:]
            packages.append(upstream.package(f"Rust standard library ({folder})", version, license,
                                             f"{url}/{folder}", part_texts))

    return packages + std_crate_packages(tool, version, work)


def std_crate_packages(tool, version, work):
    """The packages of the crates.io crates that std depends on in the Rust release {version} (std_crates), each on the
    packages of FragPipe whose targets link it. Stops when the programs hold source paths (STD_CRATE_PATH) of a crate
    that std_crates does not find."""
    by_target, checksums = std_crates(version, TOOLS[tool.name]["targets"], work)
    linked = set().union(*by_target.values())
    shown = {key: {(n.decode(), v.decode()) for n, v in STD_CRATE_PATH.findall(data)}
             for key, data in release_programs(tool, work).items()}
    unknown = sorted(f"{n} {v}" for n, v in set().union(*shown.values()) - linked)
    if unknown:
        raise SystemExit(f"the programs hold source paths of {', '.join(unknown)}, which std does not depend on in "
                         f"Rust {version} as std_crates finds it; check STD_FEATURES and the toolchain")
    packages = []
    for name, crate_version in sorted(linked):
        on = tool.on({PLATFORM_OF[t] for t, found in by_target.items() if (name, crate_version) in found})
        if not on:
            continue
        crate_license, crate_texts = crates_io_license(name, crate_version, checksums[(name, crate_version)])
        packages += common.ship([upstream.package(
            f"{name} (of the Rust standard library)", crate_version, crate_license,
            f"https://crates.io/crates/{name}/{crate_version}", crate_texts,
            f"https://static.crates.io/crates/{name}/{name}-{crate_version}.crate")], on)
    return packages


_PROGRAMS = {}


def release_programs(tool, work):
    """{zip name/member: bytes} of every program (PE or ELF file) of the tool's release zips, read once per run."""
    key = (tool.name, tool.version)
    if key not in _PROGRAMS:
        out = {}
        for asset in tool.assets:
            with zipfile.ZipFile(tool.zip(asset, work)) as z:
                for i in z.infolist():
                    if not i.is_dir():
                        data = z.read(i)
                        if data[:2] == b"MZ" or data[:4] == b"\x7fELF":
                            out[f"{asset.name}/{i.filename}"] = data
        _PROGRAMS[key] = out
    return _PROGRAMS[key]


def pe_header(data):
    """(the DLLs the PE file {data} imports, its linker version major.minor)."""
    pe = struct.unpack_from("<I", data, 0x3c)[0]
    sections, optional_size = struct.unpack_from("<H", data, pe + 6)[0], struct.unpack_from("<H", data, pe + 20)[0]
    opt = pe + 24
    linker = f"{data[opt + 2]}.{data[opt + 3]}"
    directories = opt + (112 if struct.unpack_from("<H", data, opt)[0] == 0x20b else 96)
    imports = struct.unpack_from("<I", data, directories + 8)[0]
    table = [struct.unpack_from("<IIII", data, pe + 24 + optional_size + 40 * i + 8) for i in range(sections)]

    def offset(rva):
        return next((rva - va + raw for size, va, raw_size, raw in table if va <= rva < va + max(size, raw_size)),
                    None)
    dlls = []
    at = offset(imports) if imports else None
    while at is not None:
        name = struct.unpack_from("<I", data, at + 12)[0]
        if not name:
            break
        start = offset(name)
        dlls.append(data[start:data.index(b"\0", start)].decode("ascii"))
        at += 20
    return dlls, linker


def elf_info(data):
    """(the names of the sections, the 64 bytes at the entry point, the names of the symbols it imports) of the 64-bit
    little-endian ELF file {data}."""
    entry, sections_at = struct.unpack_from("<Q", data, 0x18)[0], struct.unpack_from("<Q", data, 0x28)[0]
    size, count, names_index = struct.unpack_from("<HHH", data, 0x3a)
    # (name, type, flags, address, offset, size, link, info, alignment, entry size) of each section
    sections = [struct.unpack_from("<IIQQQQIIQQ", data, sections_at + i * size) for i in range(count)]

    def string(table, at):
        return data[table + at:data.index(b"\0", table + at)].decode("latin-1")
    names = [string(sections[names_index][4], s[0]) for s in sections]
    code = next((data[s[4] + entry - s[3]:s[4] + entry - s[3] + 64] for s in sections
                 if s[1] == 1 and s[3] <= entry < s[3] + s[5]), b"")
    imports = set()
    for s in (s for s in sections if s[1] == 11):  # the dynamic symbol table
        for i in range(1, s[5] // 24):
            at, _, _, index = struct.unpack_from("<IBBH", data, s[4] + 24 * i)
            if index == 0:  # undefined: imported
                imports.add(string(sections[s[6]][4], at))
    return names, code, imports


def elf_atexit(data):
    """Whether the 64-bit little-endian ELF program {data} holds glibc's atexit (GLIBC_ATEXIT): code that loads the
    lowest address the program loads at and jumps, directly or through a PLT entry, by a GOT slot of __cxa_atexit."""
    sections_at = struct.unpack_from("<Q", data, 0x28)[0]
    size, count = struct.unpack_from("<HH", data, 0x3a)
    sections = [struct.unpack_from("<IIQQQQIIQQ", data, sections_at + i * size) for i in range(count)]
    headers_at = struct.unpack_from("<Q", data, 0x20)[0]
    header_size, header_count = struct.unpack_from("<HH", data, 0x36)
    base = min(h[3] for h in (struct.unpack_from("<IIQQ", data, headers_at + i * header_size)
                              for i in range(header_count)) if h[0] == 1)  # PT_LOAD
    symbols = next((i for i, s in enumerate(sections) if s[1] == 11), None)  # .dynsym
    if symbols is None:
        return False
    names = sections[sections[symbols][6]][4]
    slots = set()  # the GOT slots of __cxa_atexit
    for s in (s for s in sections if s[1] == 4 and s[6] == symbols):  # the RELA sections of .dynsym
        for i in range(s[5] // 24):
            at, info = struct.unpack_from("<QQ", data, s[4] + 24 * i)
            name = names + struct.unpack_from("<I", data, sections[symbols][4] + 24 * (info >> 32))[0]
            if data[name:data.index(b"\0", name)] == b"__cxa_atexit":
                slots.add(at)
    code = [s for s in sections if s[2] & 4]  # SHF_EXECINSTR

    def address(offset):
        return next((s[3] + offset - s[4] for s in code if s[4] <= offset < s[4] + s[5]), None)

    def offset(address):
        return next((s[4] + address - s[3] for s in code if s[3] <= address < s[3] + s[5]), None)

    def to_slot(at):  # whether the jump at file offset {at} reaches a GOT slot of __cxa_atexit
        jump, where = data[at:at + 6], address(at)
        if where is None:
            return False
        if jump[:2] == b"\xff\x25":  # jmp *slot(%rip)
            return where + 6 + struct.unpack("<i", jump[2:])[0] in slots
        entry = offset(where + 5 + struct.unpack("<i", jump[1:5])[0])  # jmp to a PLT entry, which starts jmp *slot
        return entry is not None and data[entry:entry + 2] == b"\xff\x25" and to_slot(entry)

    return bool(slots) and any(address(m.start()) is not None
                               and address(m.start()) + 7 + struct.unpack("<i", m.group(1))[0] == base
                               and to_slot(m.start(2)) for m in GLIBC_ATEXIT.finditer(data))


ZIG_GLIBC = "lib/libc/glibc"
# glibc's x86-64 entry code (_start) as LLD writes it into a position-independent program, by the file of the glibc
# sources Zig bundles that Zig's Scrt1.o is built from (src/glibc.zig of ziglang/zig), and the files of Zig's
# libc_nonshared.a that the code needs: start-2.33.S, which Zig takes for glibc 2.33 and older, passes __libc_csu_init
# and __libc_csu_fini (csu/elf-init-2.33.c) to __libc_start_main; start.S passes none.
GLIBC_START = {
    "sysdeps/x86_64/start-2.33.S": (re.compile(rb"\x31\xed\x49\x89\xd1\x5e\x48\x89\xe2\x48\x83\xe4\xf0\x50\x54"
                                               rb"\x4c[\x8b\x8d]\x05.{4}\x48[\x8b\x8d]\x0d.{4}\x48[\x8b\x8d]\x3d.{4}"
                                               rb"\xff\x15.{4}\xf4", re.S), ["csu/elf-init-2.33.c"]),
    "sysdeps/x86_64/start.S": (re.compile(rb"\x31\xed\x49\x89\xd1\x5e\x48\x89\xe2\x48\x83\xe4\xf0\x50\x54"
                                          rb"\x45\x31\xc0\x31\xc9\x48[\x8b\x8d]\x3d.{4}\xff\x15.{4}\xf4", re.S), []),
}
# Files of Zig's libc_nonshared.a that a program holds, by the function of libc.so.6 it then imports: until glibc
# 2.33, stat and its kin were wrappers in libc_nonshared.a that call the __xstat functions of libc.so.6.
GLIBC_NONSHARED = {"__xstat": "io/stat-2.32.c", "__fxstat": "io/fstat-2.32.c", "__lxstat": "io/lstat-2.32.c",
                   "__xstat64": "io/stat64-2.32.c", "__fxstat64": "io/fstat64-2.32.c",
                   "__lxstat64": "io/lstat64-2.32.c", "__fxstatat": "io/fstatat-2.32.c",
                   "__fxstatat64": "io/fstatat64-2.32.c", "__xmknod": "io/mknod-2.32.c",
                   "__xmknodat": "io/mknodat-2.32.c"}
# Functions of libc.so.6 that at_quick_exit.c and pthread_atfork.c of Zig's libc_nonshared.a call: a program that
# imports one may hold that file, which zig_glibc does not check; it stops instead.
GLIBC_UNTOLD = {"__cxa_at_quick_exit": "stdlib/at_quick_exit.c",
                "__register_atfork": "sysdeps/pthread/pthread_atfork.c"}
# glibc's atexit (stdlib/atexit.c of Zig's libc_nonshared.a) as clang compiles it: it loads __dso_handle into the third
# argument, clears the second and jumps to __cxa_atexit (mov rdx, [rip + x]; xor esi, esi; [pop rbp;] jmp). LLD puts
# __dso_handle at the ELF header, the lowest address the program loads at.
GLIBC_ATEXIT = re.compile(rb"\x48\x8b\x15(.{4})\x31\xf6\x5d?(\xe9.{4}|\xff\x25.{4})", re.S)
# The permission of glibc's exception for these files, as all of them word it.
GLIBC_GRANT = ("gives you unlimited permission to link the compiled version of this file with other programs, and to "
               "distribute those programs without any restriction coming from the use of this file")


_ZIG_ON_GITHUB = {}


def zig_on_github(zig):
    """Whether ziglang/zig on GitHub has the tag {zig}; Zig moved to codeberg.org/ziglang/zig after 0.15.2."""
    if zig not in _ZIG_ON_GITHUB:
        try:
            upstream.gh_api([f"repos/ziglang/zig/git/ref/tags/{zig}"])
            _ZIG_ON_GITHUB[zig] = True
        except subprocess.CalledProcessError:
            _ZIG_ON_GITHUB[zig] = False
    return _ZIG_ON_GITHUB[zig]


def zig_text(zig, path):
    """The file {path} of ziglang/zig at the tag {zig}: from GitHub, else from Codeberg."""
    if zig_on_github(zig):
        return upstream.github_text("ziglang/zig", zig, path)
    return upstream.decode(upstream.url_bytes(f"https://codeberg.org/ziglang/zig/raw/tag/{zig}/{path}"))


def zig_tree(zig, path):
    """The URL of the folder {path} of ziglang/zig at the tag {zig}."""
    return (f"https://github.com/ziglang/zig/tree/{zig}/{path}" if zig_on_github(zig)
            else f"https://codeberg.org/ziglang/zig/src/tag/{zig}/{path}")


def zig_glibc(tool, elf, zig):
    """The packages of the parts of glibc that Zig {zig} links into the ELF programs {elf} statically: the entry
    code and ABI note of its Scrt1.o and the files of its libc_nonshared.a that the programs show they hold. Glibc's
    shared libraries stay dynamic and are not bundled; Zig's compiler_rt is not linked, as every program imports
    memcpy, which it defines, from libc.so.6 (checked). Their license is the LGPL-2.1-or-later WITH
    GCC-exception-2.0-note, whose exception lets the programs they are linked into be distributed without restriction,
    so the list offers no source code for them (see common.LINKING_EXCEPTION)."""
    held = {}  # program -> (files of Scrt1.o, files of libc_nonshared.a, the imports that show the stat wrappers)
    for key, data in elf.items():
        names, code, imports = elf_info(data)
        start = next((f for f, (rx, _) in GLIBC_START.items() if rx.match(code)), None)
        if not start:
            raise SystemExit(f"{tool.name}: the entry code of {key} is none GLIBC_START knows; find out what the "
                             "program starts with and list it")
        if "memcpy" not in imports:
            raise SystemExit(f"{tool.name}: {key} does not import memcpy from libc.so.6; find out whether Zig's "
                             "compiler_rt, which defines it, is linked")
        untold = sorted(f for s, f in GLIBC_UNTOLD.items() if s in imports)
        if untold:
            raise SystemExit(f"{tool.name}: {key} imports what {listed(untold)} of Zig's libc_nonshared.a call; find "
                             "out whether it holds them and list them")
        shows = tuple(sorted(s for s in GLIBC_NONSHARED if s in imports))
        held[key] = ((start,) + (("csu/abi-note.S",) if ".note.ABI-tag" in names else ()),
                     tuple(GLIBC_START[start][1]) + (("stdlib/atexit.c",) if elf_atexit(data) else ())
                     + tuple(GLIBC_NONSHARED[s] for s in shows), shows)
    notices = {}  # file -> its notice
    for f in sorted({f for crt, nonshared, _ in held.values() for f in crt + nonshared}):
        notices[f] = comment_notice(zig_text(zig, f"{ZIG_GLIBC}/{f}"),
                                    f"{ZIG_GLIBC}/{f} of ziglang/zig at {zig}")
        if GLIBC_GRANT not in " ".join(notices[f].split()):
            raise SystemExit(f"{ZIG_GLIBC}/{f} of ziglang/zig at {zig} does not carry glibc's linking exception; find "
                             "out its terms")
    lgpl, _ = repo_text(tool, "LGPL-2.1-or-later")
    return [upstream.package("glibc start files and libc_nonshared.a (as Zig builds them)", f"Zig {zig}",
                             "LGPL-2.1-or-later WITH GCC-exception-2.0-note", zig_tree(zig, ZIG_GLIBC),
                             list(notices.values()) + [lgpl])]


def holders(tool, members):
    """The packages of FragPipe that hold the files {members} ("zip name/member", as release_programs names them)."""
    return set().union(*(tool.keys_of_member(m) for m in members))


def native_runtimes(tool, src, work):
    """The packages of native code the linkers of the release builds add to the programs, as the programs show
    it: the Microsoft C runtime, linked statically into an MSVC build that sets crt-static, and LLVM's libunwind and
    glibc's start files, which Zig links into the Linux programs."""
    programs = release_programs(tool, work)
    packages = []
    if MSVC in TOOLS[tool.name]["targets"]:
        static = {}
        for key, data in programs.items():
            if data[:2] == b"MZ":
                dlls, linker = pe_header(data)
                if not any(re.match(r"(vcruntime|msvcp|msvcr|ucrtbase|api-ms-win-crt-)", d, re.I) for d in dlls):
                    static[key] = linker
        if static:
            linkers = sorted(set(static.values()))
            # its row names no license (NOASSERTION): Microsoft's terms for it are those of Visual Studio and the
            # Windows SDK, not a license the list gives
            crt = upstream.package("Microsoft C runtime (static libraries)", "MSVC " + ", ".join(linkers), None,
                                   "https://learn.microsoft.com/en-us/cpp/c-runtime-library/crt-library-features")
            packages += common.ship([crt], holders(tool, static))
    elf = {k: d for k, d in programs.items() if d[:4] == b"\x7fELF"}
    zig = ((upstream.build_info(tool, work) or {}).get("toolchains", {}).get("linux") or {}).get("zig") if elf else None
    if elf and not zig:
        raise SystemExit(f"{tool.name}: build-info.json of the release names no Zig version; find out which toolchain "
                         f"linked {', '.join(elf)} and what it links into them")
    unwind = [k for k, d in elf.items() if b"libunwind: malformed DW_CFA_" in d]
    if unwind:
        packages += common.ship([upstream.package(
            "LLVM libunwind", f"Zig {zig}", "Apache-2.0 WITH LLVM-exception AND (NCSA OR MIT)",
            zig_tree(zig, "lib/libunwind"), [zig_text(zig, "lib/libunwind/LICENSE.TXT")])], holders(tool, unwind))
    if elf:
        packages += common.ship(zig_glibc(tool, elf, zig), holders(tool, elf))
    return packages


# Files a crate compiles into the binary whose terms are not those of the crate, by crate name: (the file, the file
# of the crate that gives its terms, the sha256 of that file when its text was checked, the license id FragPipe gives
# the file). The file is listed when a program of the release holds it byte for byte.
CRATE_ASSETS = {
    # src/lib.rs: ICC_PROFILE_ECI_V2 = include_bytes!("../assets/CoatedFOGRA39.icc"), for PDF/A output
    "printpdf": [("assets/CoatedFOGRA39.icc", "assets/Color Profile Bundling License_10.15.08.pdf",
                  "e48b16f124d16afd9981f8a55e7a96b3669538c340594bca088e116a6301eff8",
                  "LicenseRef-Adobe-Color-Profile")]}
# The license statements of the PSI-MS controlled vocabulary's header that crate_data knows, and their SPDX ids.
CV_LICENSES = {"Creative Commons Attribution 4.0 International (CC BY 4.0)": "CC-BY-4.0"}


def crate_data(tool, work, crates):
    """The packages of data that crates compile in under terms of their own: the files of CRATE_ASSETS, and the
    PSI-MS controlled vocabulary whose term tables mzdata is built with. {crates} are the cargo metadata entries of
    the linked crates, each with the packages of FragPipe whose programs link it. Each is listed for the packages
    whose programs hold it: the file byte for byte, or the vocabulary's accessions as text."""
    packages = []
    for pkg, linked_in in sorted(crates, key=lambda c: (c[0]["name"], c[0]["version"])):
        root = Path(pkg["manifest_path"]).parent
        for asset, terms, digest, license in CRATE_ASSETS.get(pkg["name"], ()):
            data = (root / asset).read_bytes()
            holders = [k for k, d in release_programs(tool, work).items() if data in d]
            if not holders:
                continue
            on = set(linked_in) & {k for h in holders for k in tool.keys_of_member(h)}
            names = icc_names(data)
            if (hashlib.sha256((root / terms).read_bytes()).hexdigest() != digest):
                raise SystemExit(f"{pkg['name']} {pkg['version']}: {terms} is not the file whose terms were checked; "
                                 f"read it, check license-texts/{license}.txt against it and update CRATE_ASSETS")
            text = pdf_text(root / terms)
            kept, _ = repo_text(tool, license)
            exhibit = text.split("EXHIBIT B", 1)[-1]
            if not kept or " ".join(exhibit.split()) not in " ".join(kept.split()):
                raise SystemExit(f"license-texts/{license}.txt does not hold Exhibit B of {terms} as "
                                 f"{pkg['name']} {pkg['version']} has it")
            # the profile's own copyright line (its cprt tag), before the agreement's text
            profile = upstream.package(f"{names['desc']} (ICC profile)", "", license, pkg.get("repository") or "",
                                       [f"{names['cprt']}\n\n{text}" if names.get("cprt") else text])
            profile.statements.append(common.Statement(
                "restriction", "Adobe Color Profile Bundling Agreement: end users agree to its Exhibit B first",
                f"Adobe lets it be bundled under its Color Profile Bundling Agreement ({terms}, given below): end "
                "users must first agree to Adobe's Color Profile License Agreement (its Exhibit B) or to terms that "
                "meet its Section 3."))
            packages += common.ship([profile], on)
        obo = root / "cv" / "psi-ms.obo.gz"
        if pkg["name"] == "mzdata" and obo.is_file():
            cv = cv_header(gzip.decompress(obo.read_bytes()).decode("utf-8"),
                           f"mzdata {pkg['version']}: cv/psi-ms.obo.gz")
            tables = mzdata_tables(root, f"mzdata {pkg['version']}")
            programs = release_programs(tool, work)
            # the tables compile to accession numbers, not to text: a program shows that it links one by the panic
            # text of its conversion from a parameter
            by_program = {k: sorted(t for t in tables if MZDATA_TABLE_PANIC + t.encode() in d)
                          for k, d in programs.items()}
            on = set(linked_in) & {k for h, found in by_program.items() if found for k in tool.keys_of_member(h)}
            if not on:  # no program links a table of it
                continue
            text, _ = spdx_text(tool, cv["license"])
            vocabulary = upstream.package("PSI-MS controlled vocabulary", cv["version"], cv["license"], cv["url"],
                                          [text])
            # the attribution and the marking of an extract that CC BY asks for
            vocabulary.statements.append(common.attribution(
                cv["license"],
                f"Published by the {cv['publisher']} ({cv['url']}) under the {cv['statement']} license. The programs "
                f"hold extracts of it: tables of the accession numbers of its terms that mzdata {pkg['version']} "
                "makes."))
            packages += common.ship([vocabulary], on)
    return packages


# The text of the conversion from a parameter that mzdata's cvmap! macro gives each table of src/meta (its From impl),
# followed by the table's name: the one text a program that links the table holds of it.
MZDATA_TABLE_PANIC = b"Cannot convert an uncontrolled parameter to "


def mzdata_tables(root, what):
    """{table: file} for the term tables of mzdata at {root}: the enums its cvmap! macro makes in src/meta; {what}
    names the crate in errors."""
    if MZDATA_TABLE_PANIC.decode().strip() not in (root / "src" / "meta.rs").read_text(encoding="utf-8"):
        raise SystemExit(f"{what}: src/meta.rs does not give its tables the text MZDATA_TABLE_PANIC; check crate_data")
    tables = {}
    for f in sorted((root / "src" / "meta").glob("*.rs")):
        for m in re.finditer(r"cvmap!\s*\{.*?\benum\s+(\w+)", f.read_text(encoding="utf-8"), re.S):
            tables[m.group(1)] = f.relative_to(root).as_posix()
    return tables


def cv_header(obo, what):
    """{"version", "publisher", "url", "statement", "license"} from the header of the PSI-MS vocabulary {obo}: its
    data-version, publisher, URL, license statement and the SPDX id CV_LICENSES gives that; {what} names it in
    errors."""
    head = obo.split("[Term]", 1)[0]
    fields = {k: re.search(rf"^{k}: (.+)$", head, re.M) for k in ("data-version", "remark: publisher", "remark: URL")}
    stated = re.search(r"^remark: This work is licensed under the (.+) license\.$", head, re.M)
    if not stated or stated.group(1) not in CV_LICENSES or not all(fields.values()):
        raise SystemExit(f"{what}: its header does not state a license CV_LICENSES knows, or lacks its data-version, "
                         "publisher or URL")
    return {"version": fields["data-version"].group(1), "publisher": fields["remark: publisher"].group(1),
            "url": fields["remark: URL"].group(1), "statement": stated.group(1),
            "license": CV_LICENSES[stated.group(1)]}


PSI_MS_REPO = "HUPO-PSI/psi-ms-CV"
# How an mzML writer declares the PSI-MS vocabulary in the cvList of the files it writes, as the program holds it
# and as Rust source code spells it (with escaped quotes).
CV_DECLARATION = re.compile(rb'<cv id="MS" fullName="[^"]*" version="([^"]+)"')
CV_DECLARATION_SOURCE = re.compile(rb'<cv id=\\"MS\\" fullName=\\"[^"\\]*\\" version=\\"([^"\\]+)\\"')
# Every vocabulary an mzML writer declares in the cvList, as the program holds it: (id, version).
CV_ANY_DECLARATION = re.compile(rb'<cv id="([^"]+)" fullName="[^"]*" version="([^"]+)"')
# The vocabularies besides PSI-MS that mzml_cv_extra knows, by the id the cvList gives them: (name, GitHub repository,
# the file whose data-version the cvList gives, {version: the commit whose file has that data-version}, the license
# file at that commit, the SPDX id of its license, the words that file starts with). The Unit Ontology's uo.obo states
# no license; its repository's LICENSE.md is the text of CC BY 4.0. No tag of it names the release 2023-05-25.
OTHER_CVS = {"UO": ("Unit Ontology (UO)", "bio-ontology-research-group/unit-ontology", "uo.obo",
                    {"releases/2023-05-25": "a0849feb0535b21cbf5fbeb78a9a7e2eb5e89c25"}, "LICENSE.md", "CC-BY-4.0",
                    "Attribution 4.0 International")}


def mzml_cv_extra(tool, src, work):
    """The packages of the PSI-MS controlled vocabulary whose terms the tool's own mzML writer names: the version
    that every program declares in the cvList it writes, the source files that declare it, and the license the header
    of psi-ms.obo states at that version (the tag v<version> of PSI_MS_REPO); and for each other vocabulary the cvList
    declares, as OTHER_CVS gives it (other_cvs)."""
    programs = release_programs(tool, work)
    declared = {k: set(CV_DECLARATION.findall(d)) for k, d in programs.items()}
    versions = set().union(*declared.values())
    if len(versions) != 1 or not all(declared.values()):
        raise SystemExit(f"{tool.name}: the programs do not all declare one version of the PSI-MS vocabulary in the "
                         "mzML they write; check mzml_cv_extra")
    version = versions.pop().decode()
    writers = {p: set(re.findall(rb"MS:\d{7}(?!\d)", p.read_bytes())) for p in sorted(src.rglob("*.rs"))
               if ".git" not in p.relative_to(src).parts and version.encode() in
               CV_DECLARATION_SOURCE.findall(p.read_bytes())}
    terms = set().union(*writers.values())
    if not writers or any({m for m in re.findall(rb"MS:\d{7}(?!\d)", d)} != terms for d in programs.values()):
        raise SystemExit(f"{tool.name}: the accessions of the PSI-MS vocabulary in the programs are not those of the "
                         "source files that declare it; check mzml_cv_extra")
    try:
        obo = upstream.github_text(PSI_MS_REPO, f"v{version}", "psi-ms.obo")
    except subprocess.CalledProcessError:
        raise SystemExit(f"{PSI_MS_REPO} has no tag v{version}; find the psi-ms.obo of that version")
    cv = cv_header(obo, f"psi-ms.obo of {PSI_MS_REPO} at v{version}")
    if cv["version"] != version:
        raise SystemExit(f"psi-ms.obo of {PSI_MS_REPO} at v{version} has the data-version {cv['version']}")
    text, _ = spdx_text(tool, cv["license"])
    vocabulary = upstream.package("PSI-MS controlled vocabulary", version, cv["license"], cv["url"], [text])
    # the attribution and the marking of an extract that CC BY asks for
    vocabulary.statements.append(common.attribution(
        cv["license"],
        f"Published by the {cv['publisher']} ({cv['url']}) under the {cv['statement']} license. The programs hold "
        f"{len(terms)} of its terms, each by accession and name."))
    return [vocabulary] + other_cvs(tool, src, programs, writers)


def other_cvs(tool, src, programs, writers):
    """The packages of the vocabularies besides PSI-MS that the cvList of the mzML the {programs} write declares,
    each at the version every program declares, with the accessions that the source files {writers} name of it."""
    declared = {}  # id -> {version: programs}
    for k, d in programs.items():
        for cv_id, version in CV_ANY_DECLARATION.findall(d):
            if cv_id != b"MS":
                declared.setdefault(cv_id.decode(), {}).setdefault(version.decode(), set()).add(k)
    unknown = sorted(set(declared) - set(OTHER_CVS))
    if unknown:
        raise SystemExit(f"{tool.name}: the programs declare the vocabularies {', '.join(unknown)} in the mzML they "
                         "write, which OTHER_CVS does not know; find their licenses and add them")
    packages = []
    for cv_id, by_version in sorted(declared.items()):
        name, repo, file, pins, license_file, license, starts = OTHER_CVS[cv_id]
        if len(by_version) != 1 or set(next(iter(by_version.values()))) != set(programs):
            raise SystemExit(f"{tool.name}: the programs do not all declare one version of {cv_id} in the mzML they "
                             "write; check other_cvs")
        version = next(iter(by_version))
        commit = pins.get(version)
        if not commit:
            raise SystemExit(f"{tool.name}: the programs declare {cv_id} {version}; pin in OTHER_CVS the commit of "
                             f"{repo} whose {file} has that data-version")
        head = upstream.github_text(repo, commit, file).split("[Term]", 1)[0]
        if not re.search(rf"^data-version: {re.escape(version)}$", head, re.M) or re.search(r"(?i)licen[cs]e", head):
            raise SystemExit(f"{file} of {repo} at {commit} does not have the data-version {version}, or its header "
                             "states a license; check OTHER_CVS")
        if not upstream.github_text(repo, commit, license_file).lstrip().startswith(starts):
            raise SystemExit(f"{license_file} of {repo} at {commit} is not the text of {license}; check OTHER_CVS")
        accession = re.compile(rb"%s:\d{7}(?!\d)" % re.escape(cv_id.encode()))
        terms = sorted({m.decode() for p in writers for m in accession.findall(p.read_bytes())})
        if any(sorted({m.decode() for m in accession.findall(d)}) != terms for d in programs.values()):
            raise SystemExit(f"{tool.name}: the accessions of {cv_id} in the programs are not those of the source "
                             "files that declare the vocabularies; check other_cvs")
        text, _ = spdx_text(tool, license)
        ontology = upstream.package(name, version, license, f"https://github.com/{repo}/tree/{commit}", [text])
        # the attribution and the marking of an extract that CC BY asks for
        ontology.statements.append(common.attribution(
            license, f"Licensed under {license} by https://github.com/{repo}. The programs hold {len(terms)} of its "
                     "terms, each by accession and name."))
        packages.append(ontology)
    return packages


def icc_names(data):
    """{"desc": description, "cprt": copyright} of the ICC profile {data} (version 2 text tags)."""
    out = {}
    for i in range(struct.unpack(">I", data[128:132])[0]):
        sig, at, size = struct.unpack(">4sII", data[132 + 12 * i:144 + 12 * i])
        body = data[at:at + size]
        if sig == b"desc" and body[:4] == b"desc":
            count = struct.unpack(">I", body[8:12])[0]
            out["desc"] = body[12:12 + count].split(b"\0")[0].decode("latin-1")
        elif sig == b"cprt" and body[:4] == b"text":
            out["cprt"] = body[8:].split(b"\0")[0].decode("latin-1")
    if set(out) != {"desc", "cprt"}:
        raise SystemExit("the ICC profile has no version 2 description or copyright tag")
    return out


def pdf_text(path):
    """The text of the PDF file {path} as pdftotext (of xpdf or poppler) lays it out, without the running footer
    that ends every page, and with a paragraph that a page break splits joined again (a page continues the paragraph
    before it unless that ends with a full stop or the page starts with a centred heading or a numbered section)."""
    exe = shutil.which("pdftotext")
    if not exe:
        raise SystemExit(f"pdftotext (of xpdf or poppler; Git for Windows has it in mingw64/bin) is needed to read "
                         f"{path.name}; put it on PATH")
    out = subprocess.run([exe, "-layout", "-enc", "UTF-8", str(path), "-"], check=True,
                         stdout=subprocess.PIPE).stdout.decode("utf-8")

    def trimmed(lines):
        while lines and not lines[-1]:
            lines.pop()
        while lines and not lines[0]:
            lines.pop(0)
        return lines
    pages = [p for p in (trimmed([line.rstrip() for line in page.split("\n")])
                         for page in out.replace("\r\n", "\n").split("\f")) if p]
    if len(pages) > 1 and len({re.sub(r"\s*\d+$", "", p[-1].strip()) for p in pages}) == 1:
        pages = [trimmed(p[:-1]) for p in pages]
    lines = []
    for page in pages:
        if lines and (lines[-1].endswith(".") or page[0].startswith(" ") or re.match(r"\d+\.\s", page[0])):
            lines.append("")
        lines += page
    return re.sub(r"\n{3,}", "\n\n", "\n".join(line.strip() for line in lines))


def std_part_texts(version, folder, license):
    """The texts of the part {folder} of the standard library with the license {license}: the
    license files of a git submodule at the commit the tag records, else the texts of LICENSES/ for the ids other than
    MIT and Apache-2.0 (whose texts the standard library's own are)."""
    entry = json.loads(upstream.gh_api([f"repos/{RUST_REPO}/contents/{folder}?ref={version}"]).decode("utf-8"))
    if isinstance(entry, dict) and entry.get("type") == "submodule":
        repo = github_repo(entry["submodule_git_url"])
        names = [n for n in upstream.github_list(repo, entry["sha"]) if LICENSE_NAME.match(n)]
        return [upstream.github_text(repo, entry["sha"], n) for n in names]
    ids = [i for i in re.split(r"[\s()]+", license) if i and i not in ("AND", "OR", "WITH", "MIT", "Apache-2.0")]
    return [upstream.github_text(RUST_REPO, version, f"LICENSES/{i}.txt") for i in ids]


def crates_io_license(name, version, checksum=None):
    """(license expression, license files) of the crate {name} {version} as crates.io has it (read from the .crate
    archive in memory; nothing of it is run), after checking the archive's sha256 against {checksum} when given."""
    data = upstream.url_bytes(f"https://static.crates.io/crates/{name}/{name}-{version}.crate")
    if checksum and hashlib.sha256(data).hexdigest() != checksum:
        raise SystemExit(f"{name}-{version}.crate of crates.io does not have the checksum {checksum}")
    files = {}
    with tarfile.open(fileobj=io.BytesIO(data), mode="r:gz") as tar:
        for member in tar.getmembers():
            parts = member.name.split("/")
            if member.isfile() and len(parts) == 2 and (parts[1] == "Cargo.toml" or LICENSE_NAME.match(parts[1])):
                files[parts[1]] = tar.extractfile(member).read()
    m = re.search(r'^license\s*=\s*"([^"]+)"', upstream.decode(files.get("Cargo.toml", b"")), re.M)
    return (spdx_or(m.group(1)) if m else None,
            [upstream.decode(files[n]) for n in sorted(files) if n != "Cargo.toml"])


# --- What the binaries of particular tools hold besides crates ---------------------------------------------------

FONT_SUFFIXES = (".ttf", ".otf", ".ttc", ".woff", ".woff2")
INCLUDE_BYTES = re.compile(r'include_bytes!\(\s*"([^"]+)"\s*\)')

# The fonts FragViz compiles in, by the family and version their name tables give: where that release is, and the
# sha256 of each of its files there that FragViz takes. A font that is not byte for byte one of these files stops the
# run, so that no font is listed under a release it was not taken from.
FRAGVIZ_FONTS = {
    ("Roboto", "2.138"): ("https://github.com/googlefonts/roboto/releases/tag/v2.138", {  # in roboto-unhinted.zip
        "Roboto-Regular.ttf": "f3edb8058e523f5612bfd99d0745e661568ad85e1b6217bc62f786fabae624c6",
        "Roboto-Bold.ttf": "2ca2b3bfc2c2d43fa8f2b7227982d735fd537ecf113a4c56cc2d292bcc3106c8"}),
    ("Roboto Mono", "2.002"): (
        "https://github.com/google/fonts/tree/5338537ef835a3d9ccf8faf386399f13a30605e2/apache/robotomono", {
            "RobotoMono-Bold.ttf": "d5ba59021ad93bc505bc7a5e317aacc8ad408b4790b49b72429ae00659238f83"}),
}
# The fonts FragDIA compiles in (crates/fd-cli/assets/fonts), pinned the same way.
FRAGDIA_FONTS = {
    ("Liberation Sans", "2.1.5"): (
        "https://github.com/liberationfonts/liberation-fonts/releases/tag/2.1.5", {  # in liberation-fonts-ttf-2.1.5
            "LiberationSans-Regular.ttf": "76d04c18ea243f426b7de1f3ad208e927008f961dc5945e5aad352d0dfde8ee8",
            "LiberationSans-Bold.ttf": "788abee4c806d660e8aee46689dd8540cd4bb98da03dcc9d171ce3efd99a9173"}),
}
# The licenses a font's name table may state (its license description, name ID 13): the SPDX id, and how the text of
# that license begins.
FONT_LICENSES = {"Licensed under the Apache License, Version 2.0":
                 ("Apache-2.0", re.compile(r"^\s*Apache License\s+Version 2\.0, January 2004")),
                 # The OFL's text starts with the font's copyright lines, then the license's title.
                 "Licensed under the SIL Open Font License, Version 1.1":
                 ("OFL-1.1", re.compile(r"[\s\S]*?SIL OPEN FONT LICENSE\s+Version 1\.1"))}


def font_names(data, what):
    """{name ID: string} of the name table of the TrueType or OpenType font {data} (the Windows names in US English,
    else the Macintosh ones); {what} names the font in errors."""
    if data[:4] not in (b"\x00\x01\x00\x00", b"OTTO", b"true"):
        raise SystemExit(f"{what} is no single TrueType or OpenType font")
    tables = {data[12 + 16 * i:16 + 16 * i]: struct.unpack(">II", data[20 + 16 * i:28 + 16 * i])
              for i in range(struct.unpack(">H", data[4:6])[0])}
    if b"name" not in tables:
        raise SystemExit(f"{what} has no name table")
    offset, length = tables[b"name"]
    table = data[offset:offset + length]
    count, strings_at = struct.unpack(">HH", table[2:6])
    names = {}
    for i in range(count):
        platform, _, language, name_id, size, at = struct.unpack(">HHHHHH", table[6 + 12 * i:18 + 12 * i])
        raw = table[strings_at + at:strings_at + at + size]
        if platform == 3 and language == 0x409:
            names[name_id] = raw.decode("utf-16-be")
        elif platform == 1 and language == 0:
            names.setdefault(name_id, raw.decode("latin-1"))
    return names


def programs(tool, work):
    """{zip name/member: bytes} of every program (PE or ELF file) of the tool's release zips; a zip that holds none
    stops the run."""
    out = {}
    for asset in tool.assets:
        found = False
        with zipfile.ZipFile(tool.zip(asset, work)) as z:
            for i in z.infolist():
                if i.is_dir():
                    continue
                data = z.read(i)
                if data[:2] == b"MZ" or data[:4] == b"\x7fELF":
                    out[f"{asset.name}/{i.filename}"] = data
                    found = True
        if not found:
            raise SystemExit(f"{asset.name} holds no program")
    return out


def fragviz_fonts(tool, src, work):
    """The packages of the fonts the FragViz binary compiles in (compiled_fonts)."""
    return compiled_fonts(tool, src, work, "fragviz", ["src-tauri/src"], FRAGVIZ_FONTS)


def compiled_fonts(tool, src, work, name, roots, pins):
    """The packages of the fonts the programs of {name} compile in with include_bytes! in the .rs files under
    {roots} (folders of the repository). Each must be byte for byte in every program of the release zips and byte for
    byte a file {pins} pins; its version and license are read from its name table and its text is the license file
    next to it, after the copyright notices of its name table that the text does not hold; any font of the
    repository that no include_bytes! names stops the run, as nothing then says whether the programs hold it."""
    included = {}  # font path -> the source files that include it
    for root in roots:
        for rs in sorted((src / root).rglob("*.rs")):
            for m in INCLUDE_BYTES.finditer(rs.read_text(encoding="utf-8", errors="replace")):
                path = Path(os.path.normpath(rs.parent / m.group(1)))
                if path.suffix.lower() in FONT_SUFFIXES:
                    included.setdefault(path, []).append(rs.relative_to(src).as_posix())
    for f in sorted(src.rglob("*")):
        rel = f.relative_to(src)
        if f.suffix.lower() in FONT_SUFFIXES and ".git" not in rel.parts and f.is_file() and \
                Path(os.path.normpath(f)) not in included:
            raise SystemExit(f"{name}: {rel.as_posix()} is a font no include_bytes! of {', '.join(roots)} names; find "
                             "out whether the programs hold it and list it in rust.py")
    if not included:
        return []
    bins = programs(tool, work)
    families = {}  # (family, version) -> dict(styles, notices, license, texts, folders)
    for path, sources in included.items():
        rel = path.relative_to(src).as_posix()
        if not path.is_file():
            raise SystemExit(f"{name}: {', '.join(sources)} includes {rel}, which is not in the repository")
        data = path.read_bytes()
        missing = [name for name, b in bins.items() if data not in b]
        if missing:
            raise SystemExit(f"{name}: {', '.join(missing)} does not hold {rel} byte for byte; find out how the "
                             "binary holds the font now")
        names = font_names(data, rel)
        family = names.get(16) or names.get(1)
        m = re.match(r"Version (\d+(?:\.\d+)+)", names.get(5, ""))
        if not family or not m:
            raise SystemExit(f"{name}: the name table of {rel} gives no family or version")
        pinned = pins.get((family, m.group(1)))
        digest = hashlib.sha256(data).hexdigest()
        if not pinned or digest not in pinned[1].values():
            raise SystemExit(f"{name}: {rel} ({family} {m.group(1)}, sha256 {digest}) is no font rust.py "
                             "pins; check where it is from and pin its release and sha256")
        statement = names.get(13, "").strip()
        if statement not in FONT_LICENSES:
            raise SystemExit(f"{name}: the name table of {rel} states the license {statement!r}, which "
                             "FONT_LICENSES does not know")
        license, begins = FONT_LICENSES[statement]
        texts = [p for p in sorted(path.parent.iterdir()) if p.is_file() and LICENSE_NAME.match(p.name)
                 and begins.match(upstream.decode(p.read_bytes()))]
        if not texts:
            raise SystemExit(f"{name}: the folder of {rel} holds no text of {license}")
        entry = families.setdefault((family, m.group(1)), {"styles": [], "notices": [], "license": license,
                                                            "texts": texts, "sources": [], "folders": []})
        if entry["license"] != license or entry["texts"] != texts:
            raise SystemExit(f"{name}: the fonts of {family} {m.group(1)} state different licenses or come with "
                             "different texts")
        style = names.get(17) or names.get(2) or ""
        for key, value in (("styles", style), ("notices", " ".join(names.get(0, "").split())),
                           ("folders", path.parent.relative_to(src).as_posix())):
            if value and value not in entry[key]:
                entry[key].append(value)
        entry["sources"] += [s for s in sources if s not in entry["sources"]]
    packages = []
    for (family, version), e in families.items():
        texts = [upstream.decode(p.read_bytes()) for p in e["texts"]]
        # the sentences of the name tables' notices that the texts do not hold, compared by words, as a text may break
        # a notice with lines of its own ("with Reserved Font Name ...")
        held = " " + " ".join(common._words(" ".join(texts))) + " "
        notices = []
        for notice in e["notices"]:
            missing = [s for s in re.split(r"(?<=\.)\s+(?=[Cc]opyright)", notice)
                       if " " + " ".join(common._words(s)) + " " not in held]
            if missing:
                notices.append(" ".join(missing))
        if notices:
            texts[0] = "\n".join(notices) + "\n\n" + texts[0]
        packages.append(upstream.package(f"{family} ({', '.join(e['styles'])})", version, e["license"],
                                         pins[(family, version)][0], texts))
    return packages


# The pathway tables the FragViz binary compiles in beside the gene sets, by folder of src-tauri: what they are, who
# publishes them, and how FragViz changed them (each folder's README.md says so too). Each file's header gives its
# release (or, for STRING, the version on its first line) and, on its "licence:" line, its license.
FRAGVIZ_TABLES = {
    "compartments": ("UniProtKB/Swiss-Prot subcellular locations", "https://www.uniprot.org/",
                     "the UniProt Consortium's reviewed entries of one organism, each reduced to the location "
                     "statements of its canonical form (evidence codes, membrane topology and notes dropped)"),
    "interactions": ("STRING protein-protein interactions", "https://string-db.org/",
                     "the STRING consortium's network of one organism, changed: the physical subnetwork only, "
                     "combined scores below 700 dropped, proteins named by STRING's preferred name, and a pair whose "
                     "two proteins share a name dropped"),
    "wikipathways": ("WikiPathways pathway diagrams", "https://www.wikipathways.org/",
                     "WikiPathways' GPML release of one organism, reduced to one line per drawn element, "
                     "with each gene product's symbol added from NCBI Gene's gene_info, which is in the public domain"),
}


def fragviz_tables(tool, src, work):
    """The packages of the tables of FRAGVIZ_TABLES that a program of the release holds byte for byte, with the
    attribution and the marking of changes that CC BY asks for."""
    packages = []
    spdx = {"CC BY 4.0": "CC-BY-4.0", "CC0 1.0": "CC0-1.0"}
    programs = release_programs(tool, work)
    for folder, (what, url, how) in FRAGVIZ_TABLES.items():
        for f in sorted((src / "src-tauri" / folder).glob("*.tsv.gz")):
            data = f.read_bytes()
            holders_of = sorted(k for k, d in programs.items() if data in d)
            if not holders_of:
                continue
            head, first = {}, None
            for line in gzip.decompress(data).decode("utf-8").splitlines():
                if not line.startswith("#"):
                    break
                first = first or line[1:].strip()
                key, sep, value = line[1:].strip().partition(": ")
                if sep:
                    head.setdefault(key, value)
            statement = head.get("licence", "")
            license = next((v for k, v in spdx.items() if statement.startswith(k)), None)
            if not license:
                raise SystemExit(f"fragviz: src-tauri/{folder}/{f.name} states the license {statement!r}, which "
                                 "fragviz_tables does not know")
            m = re.search(r"\bv(\d+(?:\.\d+)*)\b", first or "")
            release = head.get("release") or (m.group(1) if m else "")
            text, _ = spdx_text(tool, license)
            table = upstream.package(f"{what} ({f.name})", release, license, url, [text])
            if license.startswith("CC-BY"):
                table.statements.append(common.attribution(
                    license, f"{f.name} is {how} ({url})."))
            packages += common.ship([table], holders(tool, holders_of))
    return packages


# ColorBrewer's colour schemes: its repository and the commit read, the schemes FragViz's ui/analyst.js takes colours
# of, by (scheme, number of classes), with how many of that scheme's colours it holds, as rgb arrays or hex, when this
# was set (RdBu: three stops and two other colours of the 11 classes; Set1: all but its yellow); ColorBrewer's notice,
# as d3-scale-chromatic's LICENSE and matplotlib's LICENSE_COLORBREWER give it (the repository's LICENCE.txt is the
# Apache License 2.0 with no copyright line), and the acknowledgment its scheme file asks for.
COLORBREWER = ("axismaps/colorbrewer", "7d135fc4e19eda73f2eb1bf55fcdf4a04fe4881f")
FRAGVIZ_COLORBREWER = {("PRGn", 8): 8, ("RdBu", 11): 5, ("Set1", 9): 8}
COLORBREWER_NOTICE = "Copyright 2002 Cynthia Brewer, Mark Harrower, and The Pennsylvania State University"
COLORBREWER_THANKS = ("This product includes color specifications and designs developed by Cynthia Brewer "
                      "(http://colorbrewer.org/).")
COLORBREWER_CLAUSE = "ColorBrewer's notice, at the head of colorbrewer_schemes.js: the acknowledgment of its schemes"


def fragviz_colorbrewer(tool, src, work):
    """The package of the colours of ColorBrewer's schemes that ui/analyst.js holds, which tauri-build embeds in the GUI
    programs (those that hold /analyst.js), with the acknowledgment its scheme file asks for."""
    repo, commit = COLORBREWER
    schemes = upstream.github_text(repo, commit, "colorbrewer_schemes.js")
    if " ".join(COLORBREWER_THANKS.split()) not in " ".join(re.sub(r"(?m)^\s*\*", "", schemes).split()):
        raise SystemExit(f"colorbrewer_schemes.js of {repo} at {commit} no longer asks for COLORBREWER_THANKS")
    js = (src / "ui" / "analyst.js").read_text(encoding="utf-8")
    held = {tuple(int(h[i:i + 2], 16) for i in (0, 2, 4)) for h in re.findall(r"#([0-9a-fA-F]{6})\b", js)}
    held |= {tuple(map(int, t)) for t in re.findall(r"\[\s*(\d{1,3}),\s*(\d{1,3}),\s*(\d{1,3})\s*\]", js)}
    found = {}
    for (scheme, classes), count in FRAGVIZ_COLORBREWER.items():
        block = re.search(rf"\b{scheme}:\s*\{{(.*?)'properties'", schemes, re.S)
        colours = re.search(rf"\b{classes}:\s*\[(.*?)\]", block.group(1)) if block else None
        rgb = [tuple(map(int, c)) for c in re.findall(r"rgb\((\d+),(\d+),(\d+)\)", colours.group(1))] if colours else []
        found[scheme] = sum(c in held for c in rgb)
        if found[scheme] != count:
            raise SystemExit(f"fragviz: ui/analyst.js holds {found[scheme]} colours of ColorBrewer's {scheme} "
                             f"({classes} classes), not {count}; check FRAGVIZ_COLORBREWER")
    gui = [k for k, d in release_programs(tool, work).items() if b"/analyst.js" in d]
    if not gui:
        raise SystemExit("fragviz: no program embeds /analyst.js; find out where ui/analyst.js went")
    on = holders(tool, gui)
    text, _ = repo_text(tool, "Apache-2.0")
    name = f"ColorBrewer color schemes ({', '.join(s for s, _ in FRAGVIZ_COLORBREWER)})"
    package = upstream.package(name, "", "Apache-2.0", f"https://github.com/{repo}",
                               [f"{COLORBREWER_NOTICE}\n\n{text}"])
    package.statements.append(common.Statement("attribution", COLORBREWER_CLAUSE, COLORBREWER_THANKS))
    return common.ship([package], on)


def fragviz_extra(tool, src, work):
    """FragViz: tauri-build embeds the frontend (ui/, with uPlot in ui/vendor and colours of ColorBrewer in
    ui/analyst.js); the binary embeds the gene-set
    libraries of src-tauri/genesets, the pathway tables of src-tauri/compartments, src-tauri/interactions and
    src-tauri/wikipathways, and the fonts of src-tauri/fonts; on Windows, webview2-com-sys links Microsoft's
    WebView2LoaderStatic.lib."""
    packages = []
    vendor = src / "ui" / "vendor"
    for f in sorted(vendor.glob("*.js")) if vendor.is_dir() else []:
        head = f.read_text(encoding="utf-8", errors="replace")[:300]
        m = re.search(r"github\.com/([\w.-]+/[\w.-]+) \(v(\d[\w.-]*)\)", head)
        if not m:
            packages.append(upstream.package(f"ui/vendor/{f.name}", "", None))
            common.warn(f"fragviz: ui/vendor/{f.name} names no project or version; listed as NOASSERTION")
            continue
        repo, version = m.group(1), m.group(2)
        name = repo.split("/")[1]
        ref = next((t for t in upstream.github_tags(repo) if t.lstrip("v") == version), None)
        lic_names = [n for n in upstream.github_list(repo, ref) if LICENSE_NAME.match(n)] if ref else []
        texts = [upstream.github_text(repo, ref, n) for n in lic_names]
        license = "MIT" if texts and "Permission is hereby granted, free of charge" in texts[0] else None
        packages.append(upstream.package(name, version, license, f"https://github.com/{repo}", texts))
    readme = src / "src-tauri" / "genesets" / "README.md"
    if readme.is_file():
        spdx = {"CC BY 4.0": "CC-BY-4.0", "CC0 1.0": "CC0-1.0"}
        rows = re.findall(r"^\| `([^`]+)` \| [\d,]+ \| ([^|]+?) \| ([^|]+?) \|$", readme.read_text(encoding="utf-8"),
                          re.M)
        texts = {}  # SPDX id -> (text, where it is from)
        for stem, origin, lic in rows:
            license = spdx.get(lic.strip())
            if not license:
                raise SystemExit(f"fragviz: src-tauri/genesets/README.md gives {stem} the license {lic.strip()!r}, "
                                 "which fragviz_extra does not know")
            if license not in texts:
                texts[license] = spdx_text(tool, license)
            sets = upstream.package(f"{stem} (gene sets, {origin.strip()})", "", license,
                                    "https://maayanlab.cloud/Enrichr/", [texts[license][0]])
            if license.startswith("CC-BY"):  # the name credits its origin; this, the URI it was taken from
                sets.statements.append(common.attribution(
                    license, "Downloaded from Enrichr (https://maayanlab.cloud/Enrichr/)."))
            packages.append(sets)
    packages += fragviz_tables(tool, src, work)
    packages += fragviz_fonts(tool, src, work)
    packages += fragviz_colorbrewer(tool, src, work)
    lock = (src / "src-tauri" / "Cargo.lock").read_text(encoding="utf-8")
    m = re.search(r'name = "webview2-com-sys"\nversion = "([^"]+)"', lock)
    if m:
        sys_version = m.group(1)
        meta, _ = metadata(src / "src-tauri" / "Cargo.toml", [])
        crate = next(p for p in meta["packages"] if p["name"] == "webview2-com-sys" and p["version"] == sys_version)
        changelog = Path(crate["manifest_path"]).parent / "CHANGELOG.md"
        sdk = re.search(r"update WebView2 SDK to (\d+\.\d+\.\d+\.\d+)", changelog.read_text(encoding="utf-8")) \
            if changelog.is_file() else None
        if sdk:
            nupkg = upstream.nuget_package("Microsoft.Web.WebView2", sdk.group(1), work)
            texts = [upstream.decode(upstream.zip_read(nupkg, n)) for n in ("LICENSE.txt", "NOTICE.txt")
                     if n in upstream.zip_members(nupkg)]
            packages += common.ship([upstream.package(
                "Microsoft WebView2 loader (WebView2LoaderStatic.lib)", sdk.group(1), "BSD-3-Clause",
                f"https://www.nuget.org/packages/Microsoft.Web.WebView2/{sdk.group(1)}", texts)], tool.on({"windows"}))
    return packages


def fragdia_extra(tool, src, work):
    """FragDIA: the fonts its programs compile in. Fails when its source or programs hold diaTracer's tracer again
    (crates/fd-core/src/tims/), which FragDIA held up to 0.3.0."""
    programs = release_programs(tool, work)
    tims = sorted(k for k, d in programs.items()
                  if b"crates/fd-core/src/tims/" in d or b"crates\\fd-core\\src\\tims\\" in d)
    if tims or (src / "crates" / "fd-core" / "src" / "tims").exists():
        raise SystemExit("fragdia: crates/fd-core/src/tims/ (diaTracer's tracer) is in the source or in "
                         + (", ".join(tims) or "no program") + "; list it again in fragdia_extra")
    return compiled_fonts(tool, src, work, "fragdia", ["crates", "FragProtInfer"], FRAGDIA_FONTS)


# The functions that the extra of TOOLS names, defined after it.
EXTRAS = {"fragviz_extra": fragviz_extra, "fragdia_extra": fragdia_extra, "mzml_cv_extra": mzml_cv_extra}
