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

"""Go programs (philosopher): the modules of vendor/ at the pinned commit, with the license files vendor/ keeps.

vendor/modules.txt names each module and its version; the modules linked are those with packages there, checked
against the build information the Go linker writes into the binaries of the release zips (read as data). A module's
license is read from its license files (those at its top and in the folders of its linked files) by the phrases each
license's text has; one no phrase matches is NOASSERTION.
The Go standard library is added, with the LICENSE and PATENTS of golang/go at the Go version of the build.

Philosopher also embeds programs and data with go-bindata (lib/**/bindata.go.zip, unzipped before the build); these
are listed from those files, with versions read from the embedded programs, and so are the libraries compiled into
those programs, found by the strings their code leaves in the binaries. Texts of the Trans-Proteomic Pipeline and
Comet are read from their Subversion repositories at release tags."""

import fnmatch
import gzip
import hashlib
import io
import re
import tarfile
import zipfile
from pathlib import Path, PurePosixPath

from . import common, native, upstream

LICENSE_NAME = re.compile(r"^(licen[cs]e|copying|copyright|unlicense|notice|patents)([-._ ].*)?$", re.I)

# Phrases of license texts, in the order they are tried; the first that matches names the file's license.
PHRASES = [
    (r"your choice of exactly one of\s+the following two licenses:.*FreeType License.*GNU General Public License"
     r".*version 2 or later", "FTL OR GPL-2.0-or-later"),
    (r"Apache License\s+Version 2\.0", "Apache-2.0"),
    (r"Licensed under the Apache License, Version 2\.0", "Apache-2.0"),
    (r"Mozilla Public License,? [Vv]ersion 2\.0", "MPL-2.0"),
    (r"SIL OPEN FONT LICENSE\s+Version 1\.1|SIL Open Font License,\s+Version 1\.1", "OFL-1.1"),
    (r"Creative Commons Attribution 4\.0 International", "CC-BY-4.0"),
    (r"This is free and unencumbered software released into the public domain", "Unlicense"),
    (r"Permission is hereby granted, free of charge, to any person obtaining", "MIT"),
    (r"Permission to use, copy, modify, and(/or)? distribute this software for any\s+purpose with or without fee",
     "ISC"),
    (r"Redistribution and use in source and binary forms", "BSD"),
    (r"GNU LESSER GENERAL PUBLIC LICENSE\s+Version 3", "LGPL-3.0"),
    (r"GNU GENERAL PUBLIC LICENSE\s+Version 3", "GPL-3.0"),
    (r"GNU GENERAL PUBLIC LICENSE\s+Version 2", "GPL-2.0"),
]
# A copyright line right before "Licensed under the Apache License" is an Apache NOTICE; [^\n]* keeps the match to that
# line, as a license file that opens with a copyright line and holds the Apache License's appendix further down (that of
# klauspost/compress) is no NOTICE.
NOT_A_LICENSE = [r"^Additional IP Rights Grant \(Patents\)",
                 r"^\s*Copyright [^\n]*\n+\s*Licensed under the Apache License"]
# A license file of sections, each after a line of dashes, that the "Files:" lines heading them say which files they
# cover (the LICENSE of klauspost/compress): only the sections of files linked count (license_ids).
SECTION_RULE = re.compile(r"^-{3,}[ \t]*$", re.M)
FILES_HEADER = re.compile(r"^Files:[ \t]*(\S+)[ \t]*$", re.M)


def classify(text):
    """The SPDX id of the license {text} is, None for a text that grants no license (PATENTS, an Apache NOTICE),
    "NOASSERTION" when no phrase matches."""
    for rx in NOT_A_LICENSE:
        if re.search(rx, text, re.S):
            return None
    for rx, spdx in PHRASES:
        if re.search(rx, text, re.S | re.I if spdx == "OFL-1.1" else re.S):
            if spdx == "BSD":
                endorse = re.search(r"(Neither the name|names? of (its|the) contributors|may not be used to "
                                    r"endorse|may be used to endorse)", text, re.I)
                return "BSD-3-Clause" if endorse else "BSD-2-Clause"
            return spdx
    return "NOASSERTION"


def license_ids(text, compiled):
    """The SPDX ids of the license file {text} of a module whose files {compiled} (paths in the module) are linked:
    for a file of sections headed by "Files:" globs (SECTION_RULE), those of the sections that head no globs or whose
    globs match a file of {compiled}, so that the license of code not linked is not listed; else classify's id."""
    if not FILES_HEADER.search(text):
        return [classify(text)]
    ids = []
    for section in SECTION_RULE.split(text):
        globs = FILES_HEADER.findall(section)
        if globs and not any(fnmatch.fnmatchcase(f, g) for f in compiled for g in globs):
            continue
        ids.append(classify(FILES_HEADER.sub("", section)))
    return ids


def license_files(folder, compiled):
    """The license files of the module in {folder}: those at its top, and those of the folders of its linked files
    {compiled} (paths in the module) and of the folders above them, as a package keeps its own license beside its code
    (zstd/internal/xxhash/LICENSE.txt of klauspost/compress)."""
    if not folder.is_dir():
        return []
    dirs = {PurePosixPath(".")}
    for f in compiled:
        d = PurePosixPath(f).parent
        while d != PurePosixPath("."):
            dirs.add(d)
            d = d.parent
    out = []
    for d in sorted(dirs, key=lambda p: (len(p.parts), str(p))):  # the top first: "." has no parts
        sub = folder / d
        if sub.is_dir():
            out += sorted(p for p in sub.iterdir() if p.is_file() and LICENSE_NAME.match(p.name))
    return out


def expression(ids):
    ids = list(dict.fromkeys(i for i in ids if i))
    if not ids:
        return "NOASSERTION"
    if len(ids) == 1:
        return ids[0]
    return " AND ".join(f"({i})" if " OR " in i else i for i in ids)


def parse_modules(text):
    """[(path, version, replacement or None, has packages)] of vendor/modules.txt."""
    mods = []
    for line in text.splitlines():
        if line.startswith("# "):
            parts = line[2:].split()
            replacement = None
            if "=>" in parts:
                i = parts.index("=>")
                replacement = " ".join(parts[i + 1:])
                parts = parts[:i]
            mods.append([parts[0], parts[1] if len(parts) > 1 else "", replacement, False])
        elif line and not line.startswith("#") and mods:
            mods[-1][3] = True
    return [tuple(m) for m in mods]


def go_buildinfo(data):
    """(go version, [(module, version)]) from the build information of the Go binary {data}, or (None, [])."""
    i = data.find(b"\xff Go buildinf:")
    if i < 0 or not data[i + 15] & 2:
        return None, []

    def uvarint(pos):
        x = s = 0
        while True:
            c = data[pos]
            pos += 1
            x |= (c & 0x7f) << s
            if c < 0x80:
                return x, pos
            s += 7

    n, j = uvarint(i + 32)
    version = data[j:j + n].decode()
    n, j = uvarint(j + n)
    info = data[j:j + n][16:-16].decode("utf-8", "replace")
    deps = [tuple(line.split("\t")[1:3]) for line in info.splitlines() if line.startswith("dep\t")]
    return version, deps


def collect(tool, options, work):
    src = tool.checkout(work)
    modules = parse_modules((src / "vendor" / "modules.txt").read_text(encoding="utf-8"))

    go_versions, linked, binaries = set(), {}, {}  # linked: (module, version) -> the packages of FragPipe
    for asset in tool.assets:
        path = tool.zip(asset, work)
        with zipfile.ZipFile(path) as z:
            biggest = max(z.infolist(), key=lambda i: i.file_size)
            binaries[asset] = z.read(biggest.filename)
            version, deps = go_buildinfo(binaries[asset])
        if version:
            go_versions.add(version)
            for module, ver in deps:
                linked.setdefault((module, ver), set()).update(tool.keys_of(asset))

    packages, linked_unvendored = [], []
    compiled = compiled_files(modules, binaries)
    if linked and not compiled:
        raise SystemExit("the binaries name no source file of a vendored module; find how go.py should read the files "
                         "linked into them")
    for path, version, replacement, has_packages in modules:
        if not has_packages:
            continue
        if linked and (path, version) not in linked:  # vendored, but not in the binaries' build information
            continue
        folder = src / "vendor" / path
        linked_files = compiled.get((path, version), ())
        files = license_files(folder, linked_files)
        texts = [upstream.decode(p.read_bytes()) for p in files]
        ids = [i for t in texts for i in license_ids(t, linked_files)]
        in_files = file_notices(folder, linked_files, texts)
        if in_files:
            texts += list(dict.fromkeys(text for _, text, _ in in_files))
            ids += [spdx for _, _, spdx in in_files]
        if path == "github.com/golang/freetype":
            texts += freetype_texts(version)
        package = upstream.package(path, version, expression(ids), f"https://pkg.go.dev/{path}@{version}", texts)
        packages += common.ship([package], linked[(path, version)]) if linked else [package]
    packages += gofont_package(tool, src, modules, binaries)
    own = tool.github_repo.lower() if tool.github_repo else ""
    vendored = {(p, v) for p, v, _, _ in modules}
    for (module, ver) in sorted(linked):
        if (module, ver) not in vendored and not module.lower().endswith(own.split("/")[-1]) \
                and ver != "(devel)":
            linked_unvendored.append(f"{module} {ver}")

    go_mod = (src / "go.mod").read_text(encoding="utf-8")
    if len(go_versions) == 1:
        go_version = next(iter(go_versions)).removeprefix("go")
    else:
        m = re.search(r"^toolchain go(\S+)", go_mod, re.M) or re.search(r"^go (\S+)", go_mod, re.M)
        go_version = m.group(1)
    ref = f"go{go_version}"
    packages.append(upstream.package("Go standard library", go_version, "BSD-3-Clause",
                                     f"https://github.com/golang/go/tree/{ref}",
                                     [upstream.github_text("golang/go", ref, "LICENSE"),
                                      upstream.github_text("golang/go", ref, "PATENTS")]))

    if linked_unvendored:
        common.warn(f"{tool.name}: in the binaries' build information but not vendored, so not listed: "
                    + ", ".join(linked_unvendored))
    if (src / "lib").is_dir() and list((src / "lib").rglob("bindata.go.zip")):
        packages += embedded(tool, src, work, binaries)
    return common.Result(f"vendor/modules.txt of {tool.source_url} at {tool.commit} and the Go build information of "
                         "the release's binaries", packages)


def freetype_texts(version):
    commit = version.rsplit("-", 1)[-1]
    try:
        return [upstream.github_text("golang/freetype", commit, "licenses/ftl.txt")]
    except Exception:  # noqa: BLE001 - the module's LICENSE is then given alone
        return []


def compiled_files(modules, binaries):
    """{(module, version): {file}} of the source files of the vendored {modules} that the Go linker names in the
    {binaries} ("<module>@<version>/<file>.go", the paths of the binaries' line tables)."""
    out = {}
    for path, version, _, has_packages in modules:
        if not has_packages:
            continue
        rx = re.compile(re.escape(f"{path}@{version}/".encode()) + rb"([\w./-]+\.go)(?![\w.])")
        for data in binaries.values():
            out.setdefault((path, version), set()).update(m.decode() for m in rx.findall(data))
    return {k: v for k, v in out.items() if v}


COMMENT = re.compile(r"/\*.*?\*/|(?:^[ \t]*//[^\n]*(?:\n|$))+", re.S | re.M)


def uncomment(comment):
    """The text of the C or Go comment {comment}, without its /*, */, leading * and //, a copyright line joined with
    the lines that continue it (see join_continued)."""
    if comment.lstrip().startswith("/*"):
        body = re.sub(r"^\s*/\*+", "", re.sub(r"\*+/\s*$", "", comment))
        lines = [re.sub(r"^[ \t]*\*(?!/) ?", "", line) for line in body.split("\n")]
    else:
        lines = [re.sub(r"^[ \t]*// ?", "", line) for line in comment.split("\n")]
    return join_continued("\n".join(lines)).strip("\n")


def join_continued(text):
    """{text} with each copyright line joined with the lines after it up to a blank line or another copyright line, as
    "Copyright (C) 2009 Gerard Jungman & Brian" and "Gough" are one notice."""
    out, open_line = [], False
    for line in text.split("\n"):
        if open_line and line.strip() and not common.copyright_line(line.strip()):
            out[-1] = out[-1].rstrip() + " " + line.strip()
            continue
        out.append(line)
        open_line = bool(line.strip()) and common.copyright_line(line.strip())
    return "\n".join(out)


def holder_words(text):
    """The words of the copyright lines of {text} that name holders: without copyright, (c) and years."""
    out = []
    for line in text.split("\n"):
        if common.copyright_line(line.strip()) and not re.match(r"(?i)\W*all rights reserved", line.strip()):
            words = re.sub(r"[^a-z0-9]+", " ", line.lower().replace("all rights reserved", "")).split()
            out.append(" ".join(w for w in words if w not in ("copyright", "c", "by") and not w.isdigit()))
    return [w for w in out if w]


def file_notices(folder, files, license_texts):
    """[(file, notice, SPDX id)] of the source {files} of the module in {folder} whose first comment that names a
    copyright grants a license (one of PHRASES) other than those of the module's {license_texts}, or names a holder that
    they do not."""
    kept_ids = {i for t in license_texts for i in license_ids(t, files)}
    kept = " ".join(re.sub(r"[^a-z0-9]+", " ", " ".join(license_texts).lower()).split())
    out = []
    for f in sorted(files):
        path = folder / f
        if not path.is_file():
            continue
        head = "\n".join(upstream.decode(path.read_bytes()).splitlines()[:80])
        for m in COMMENT.finditer(head):
            text = uncomment(m.group())
            if not any(common.copyright_line(line.strip()) for line in text.split("\n")):
                continue
            spdx = classify(text)
            if spdx not in (None, "NOASSERTION") and (spdx not in kept_ids
                                                       or any(h not in kept for h in holder_words(text))):
                out.append((f, text, spdx))
            break
    return out


GOFONT = re.compile(r"^golang\.org/x/image/font/gofont/\w+$", re.M)
GOFONT_MARK = b"Copyright (c) 2016 by Bigelow & Holmes Inc."  # the copyright of the fonts' name tables
GOFONT_VERSION = re.compile(rb"Version (\d+\.\d+); ttfautohint")


def gofont_package(tool, src, modules, binaries):
    """[the package of the Go fonts] when vendor/modules.txt lists a package of golang.org/x/image/font/gofont,
    listed for the packages of FragPipe whose binaries hold the fonts: their version is that of their name tables, and
    their text font/gofont/ttfs/README of golang/image at the module's version, which vendor/ does not keep."""
    if not GOFONT.findall((src / "vendor" / "modules.txt").read_text(encoding="utf-8")):
        return []
    module = next(v for p, v, _, _ in modules if p == "golang.org/x/image")
    holders = [asset for asset, data in binaries.items() if GOFONT_MARK in data]
    versions = {v.decode() for asset in holders for v in GOFONT_VERSION.findall(binaries[asset])}
    if not holders or len(versions) != 1:
        raise SystemExit("vendor/modules.txt lists the Go fonts, but the binaries do not hold them in one version; "
                         "check gofont_package in go.py")
    version = versions.pop()
    readme = upstream.github_text("golang/image", module, "font/gofont/ttfs/README")
    license = classify(readme)
    if "Copyright (c) 2016 Bigelow & Holmes Inc." not in readme or license != "BSD-3-Clause":
        raise SystemExit(f"font/gofont/ttfs/README of golang/image at {module} no longer gives Bigelow & Holmes's "
                         "copyright and a BSD-3-Clause text; check gofont_package in go.py")
    keys = set().union(*(tool.keys_of(asset) for asset in holders))
    package = upstream.package("Go fonts (golang.org/x/image/font/gofont)", version, license,
                               "https://go.dev/blog/go-fonts", [readme])
    return common.ship([package], keys)


# --- Programs and data philosopher embeds with go-bindata ------------------------------------------------------

STR = r'"((?:[^"\\]|\\.)*)"'


def bindata_assets(path, raw=False):
    """{asset name: bytes} of a bindata.go.zip (a zip holding the bindata.go that go-bindata wrote); with {raw}, the
    gzip data of each as the binary holds it."""
    with zipfile.ZipFile(path) as z:
        source = z.read(z.namelist()[0]).decode("latin-1")
    table = re.search(r"_bindata = map\[string\]func\(\) \((?:\*asset|\[\]byte), error\)\{(.*?)\n\}", source, re.S)
    out = {}
    for name, fn in re.findall(r'"([^"]+)":\s*(\w+),', table.group(1) if table else ""):
        body = re.search(r"func " + fn + r"(?:Bytes)?\(\) \(\[\]byte, error\) \{(.*?)\n\}", source, re.S)
        b = body.group(1) if body else ""
        literal = re.search(r"bindata_?[rR]ead\(\s*\[\]byte\(" + STR, b, re.S)
        if not literal:
            var = re.search(r"bindata_?[rR]ead\(\s*(\w+),", b)
            if var:
                literal = re.search(r"var " + re.escape(var.group(1)) + r" = (?:\[\]byte\()?" + STR, source, re.S)
        if literal:
            data = literal.group(1).encode("latin-1").decode("unicode_escape").encode("latin-1")
            out[name] = data if raw else gzip.decompress(data)
    return out


TPP_SVN = "https://svn.code.sf.net/p/sashimi/code"
TPP_REPO_SVN = TPP_SVN + "/tags"
TPP_PROGRAMS = {"PeptideProphetParser", "InteractParser", "RefreshParser", "InterProphetParser", "ProteinProphet",
                "DatabaseParser", "batchcoverage", "PTMProphetParser"}
# The source file (under src/ of TPP's tree) whose notice gives the copyright and license of each TPP program.
TPP_SOURCES = {
    "PeptideProphetParser": "Validation/PeptideProphet/PeptideProphetParser/PeptideProphetParser.cpp",
    "InteractParser": "Visualization/InteractParser/InteractParser.cpp",
    "RefreshParser": "Parsers/RefreshParser/RefreshParser.cpp",
    "InterProphetParser": "Validation/InterProphet/InterProphetParser/InterProphetParser.cpp",
    "ProteinProphet": "Validation/ProteinProphet/ProteinProphet.cpp",
    "DatabaseParser": "Parsers/DatabaseParser/DatabaseParser.cpp",
    "batchcoverage": "Util/batchcoverage/main.cpp",
    "PTMProphetParser": "Validation/PTMProphetParser/PTMProphetParser.cpp",
}
TPP_README = "TPP is released under the General Public License version 2"
GPL3_LATER = re.compile(r"GNU General Public License as published by the Free Software Foundation; either version 3 "
                        r"of the License, or \(at your option\) any later version")
# TPP's own RAMP (src/Parsers/ramp/ramp.cpp, LGPL) and the RAMP interface of mzParser (src/Parsers/mzParser/
# RAMPface.cpp) give the same functions; this message is RAMPface's.
RAMPFACE = b"Incomplete file name. No file loaded"
COMET_SVN = "https://svn.code.sf.net/p/comet-ms/code/tags"
ZLIB_REPO = "madler/zlib"
GLIBC_REPO = "bminor/glibc"  # the GitHub mirror of https://sourceware.org/git/glibc.git
MINGW_REPO = "mingw-w64/mingw-w64"
# The programs show no MinGW-w64 version; v10.0.0 (2022-04-03) is its last release before the newest of them was
# linked (PTMProphetParser.exe of TPP 6.2.0, 2023-02-17 by the time stamp of its PE header).
MINGW_TAG = "v10.0.0"
MINGW_RUNTIME_TEXT = "COPYING.MinGW-w64-runtime/COPYING.MinGW-w64-runtime.txt"
# libgcc_s_dw2-1.dll shows no GCC version; its texts are those of GCC 4.4.0, the first GCC release under the GCC
# Runtime Library Exception 3.1, whose COPYING3 and COPYING.RUNTIME later releases keep.
LIBGCC_DLL_TEXTS = "4.4.0"
# GNU fileutils' mv, built by a Windows port (C:\winnt\system32\CMD.exe in its strings): it holds the VERSION and
# GNU_PACKAGE strings that its --version prints with "mv (%s) %s\n", "3.16" and "GNU fileutils", read by
# "version_mark". GNU Rx 0.07.2 is in fileutils 3.14 to 3.16 only, and the getopt message for -W first comes in 3.15;
# both marks are checked too. The text is COPYING of the fileutils archive of that version, checked against its
# sha256.
FILEUTILS = {"marks": [b"GNU Rx version 0.07.2", b"option `-W %s' is ambiguous"],
             "version_mark": rb"\x00(\d+\.\d+(?:\.\d+)?)\x00+GNU fileutils\x00+mv \(%s\) %s\n", "version": "3.16",
             "url": "https://ftp.gnu.org/old-gnu/fileutils/fileutils-3.16.tar.gz",
             "sha256": "02764b6e4243c93bc2343f34cc16a334c8eb119b34006ef536e5d14289c972e5",
             "text": "fileutils-3.16/COPYING"}
# The port is UnxUtils (native Win32 ports of GNU utilities by Karl M. Syring,
# https://sourceforge.net/projects/unxutils/): the code, read-only data and data sections of the embedded mv.exe are
# those of usr/local/wbin/mv.exe of UnxUtils.zip, of which TPP keeps a copy at extern/UnxUtils.zip of its tree
# (checked against this sha256; its md5 is the one SourceForge gives for unxutils/current/UnxUtils.zip); only the PE
# header was rewritten. UnxUtils' source is UnxUtilsSrc.zip of SourceForge (md5 d052852c1b2f2e5d4b00b26aca08158c by
# SourceForge), whose folder unxutils/fileutils-3.16/ holds the port of fileutils 3.16 (its src/mv.c changed for
# Win32) and fileutils' COPYING.
UNXUTILS = {"zip": TPP_REPO_SVN + "/release_5-2-0/extern/UnxUtils.zip",
            "sha256": "b8c694072723a417194022a2ba265750eec61e15d1725e39449df1763e224b45",
            "member": "usr/local/wbin/mv.exe", "sections": (".text", ".rdata", ".data"),
            "source": "https://sourceforge.net/projects/unxutils/files/unxutils/current/UnxUtilsSrc.zip",
            "folder": "unxutils/fileutils-3.16/"}
# The SAX handlers of mzParser (saxhandler.cpp, saxmzmlhandler.cpp, saxmzxmlhandler.cpp), adapted from X! Tandem,
# whose notices give their terms: the Artistic License for all X! software, in full, and "Artistic License granted
# 3/11/2005". That text is the Artistic License of Perl (Artistic-1.0-Perl) but for its title and "whomever" for
# "whoever", so it is listed as LicenseRef-X-Artistic and given in full.
XTANDEM_SAX = "mzParser SAX handlers from X! Tandem"
XTANDEM_SAX_FILES = {"saxhandler.cpp": ("Ronald C Beavis", "The Artistic License for all X! software"),
                     "saxmzmlhandler.cpp": ("Pedrioli Patrick", "Artistic License granted 3/11/2005"),
                     "saxmzxmlhandler.cpp": ("Pedrioli Patrick", "Artistic License granted 3/11/2005")}
# The controlled vocabularies whose terms ProteoWizard compiles into its cv tables (pwiz/data/common/cv.cpp, made by
# cvgen from the .obo files beside it): a program holds the table when it holds the full name of the PSI-MS
# vocabulary. The .obo files are read from extern/ProteoWizard/pwiz-src/pwiz/data/common/ of TPP's tree at the tag.
CV_TABLE = b"Proteomics Standards Initiative Mass Spectrometry Ontology"
PWIZ_CV = "extern/ProteoWizard/pwiz-src/pwiz/data/common"
PSI_MS = "PSI-MS controlled vocabulary"
CV_LICENSES = {"Creative Commons Attribution 3.0 Unported License": "CC-BY-3.0",
               "Creative Commons Attribution 4.0 International (CC BY 4.0) license": "CC-BY-4.0"}
UO = "Units of Measurement Ontology (UO)"
# unit.obo states no license. The OBO Foundry registry gives UO's license; its entry ontology/uo.md at this commit
# (2018-12-08), from the time of the ProteoWizard that TPP holds, names CC BY 3.0, as the entry did from 2015-10-08
# until 2026; UO's repository (bio-ontology-research-group/unit-ontology) added a LICENSE.md (CC BY 4.0) only on
# 2020-09-23.
UO_REGISTRY = ("OBOFoundry/OBOFoundry.github.io", "0420f0fb08a417c22622b7c86aa1b0ea24124d34", "ontology/uo.md")
UO_REGISTRY_LICENSE = ("http://creativecommons.org/licenses/by/3.0/", "CC-BY-3.0")
# The libraries compiled into the embedded programs: (name, a string their code leaves in a binary, the pattern of
# the version a binary shows or None).
LIBRARY_MARKS = [
    ("Expat", rb"expat_\d", rb"expat_(\d+\.\d+\.\d+)"),
    ("zlib", rb"(?:de|in)flate \d+\.\d+\.\d+ Copyright", rb"(?:de|in)flate (\d+\.\d+\.\d+) Copyright"),
    ("gzstream", rb"gzstreambuf", None),
    ("mzParser", rb"mzpSAX", None),
    (XTANDEM_SAX, rb"mzpSAX(?:Mzml|Mzxml)?Handler", None),  # the classes of mzParser's SAX handlers
    ("MS-Numpress", rb"\[MSNumpress::", None),  # the messages of mzParser's MSNumpress.cpp
    ("ProteoWizard", rb"N4pwiz", None),
    ("Boost", rb"boost_\d+_\d+_\d+", rb"boost_(\d+_\d+_\d+)"),
    ("GSL", rb"gsl: ", rb"gsl-(\d+\.\d+(?:\.\d+)?)/"),
    ("FANN", rb"FANN Error %d", None),
]
GCC_RUNTIME = "GNU C++ library and GCC runtime (libstdc++, libgcc)"
# mzParser: its mzParser.h (TPP's and Comet's, checked in library_texts) says its own code is "open source under the
# FreeBSD License" and points to a LICENSE file that neither tree keeps. The FreeBSD License is the 2-clause BSD
# license (SPDX: BSD-2-Clause; the deprecated BSD-2-Clause-FreeBSD, now BSD-2-Clause-Views, adds only a sentence that
# the views in the software are not the FreeBSD Project's), so the list gives that text (license-texts/) with
# mzParser.h's notice.
LIBRARY_INFO = {  # name -> (license, URL)
    "Expat": ("MIT", "https://libexpat.github.io/"),
    "zlib": ("Zlib", "https://zlib.net/"),
    "gzstream": ("LGPL-2.1-or-later", "https://www.cs.unc.edu/Research/compgeom/gzstream/"),
    "mzParser": ("BSD-2-Clause", "https://github.com/mhoopmann/mstoolkit"),
    XTANDEM_SAX: ("LicenseRef-X-Artistic", "https://www.thegpm.org/TANDEM/"),
    "MS-Numpress": ("Apache-2.0", "https://github.com/ms-numpress/ms-numpress"),
    "MSToolkit": ("Apache-2.0", "https://github.com/mhoopmann/mstoolkit"),
    "ProteoWizard": ("Apache-2.0", "https://proteowizard.sourceforge.io/"),
    "Boost": ("BSL-1.0", "https://www.boost.org/"),
    "GSL": ("GPL-3.0-or-later", "https://www.gnu.org/software/gsl/"),
    "FANN": ("LGPL-2.1-or-later", "https://github.com/libfann/fann"),
    "MinGW-w64 runtime": ("LicenseRef-MinGW-w64-runtime", "https://www.mingw-w64.org/"),
    "MinGW-w64 winpthreads": ("MIT AND BSD-3-Clause", "https://www.mingw-w64.org/"),
    GCC_RUNTIME: (native.GCC_EXCEPTION, "https://gcc.gnu.org/"),
    "glibc": ("LGPL-2.1-or-later", "https://www.gnu.org/software/libc/"),
}
CPP = re.compile(rb"St9exception")

_fetched = {}


def fetch(url):
    """The bytes at {url}, downloaded once per run."""
    if url not in _fetched:
        _fetched[url] = upstream.url_bytes(url)
    return _fetched[url]


def svn_names(url):
    """The entries of the Subversion folder {url}, as its server lists them (folders end in /)."""
    listing = upstream.decode(fetch(url.rstrip("/") + "/"))
    return [n for n in re.findall(r'<li><a href="([^"]+)">', listing) if n != "../"]


def svn_text(url):
    return upstream.decode(fetch(url))


def notice(text, lines=80):
    """The notice at the top of the source file {text}, verbatim: from its first comment that names a copyright to the
    end of its last comment (in its first {lines} lines) that names a license, with what lies between them, and the
    #endif that closes a choice of notices."""
    head = "\n".join(text.splitlines()[:lines])
    blocks = list(re.finditer(r"/\*.*?\*/|(?:^[ \t]*//[^\n]*(?:\n|$))+", head, re.S | re.M))
    starts = [m.start() for m in blocks if re.search(r"(?i)copyright", m.group())]
    ends = [m.end() for m in blocks if re.search(r"(?i)licen[cs]e", m.group())]
    if not starts or not ends or ends[-1] <= starts[0]:
        return None
    end = ends[-1]
    endif = re.match(r"\n#endif\b", head[end:])
    return head[starts[0]:end + (endif.end() if endif else 0)].rstrip()


def flat(text):
    """{text} as one line, without the * and // that start the lines of a comment."""
    return " ".join(re.sub(r"(?m)^[ \t]*(?:\*(?!/)|//)", "", text).split())


def release_tag(version):
    return "release_" + version.replace(".", "-")


def tpp_tag(version):
    """The tag whose tree gives the texts of TPP {version}: its own, or for a version no tag holds (5.2.1-dev,
    6.0.0-rc15) the release of its major and minor version."""
    major, minor = version.split(".")[:2]
    exact = release_tag(version)
    return exact if f"{exact}/" in svn_names(TPP_REPO_SVN) else f"release_{major}-{minor}-0"


def compiled_in(data):
    """{library: the version the program {data} shows, or ""} of the libraries compiled into it."""
    found = {}
    for name, mark, version in LIBRARY_MARKS:
        if re.search(mark, data):
            m = re.search(version, data) if version else None
            found[name] = m.group(1).decode("ascii").replace("_", ".") if m else ""
    return found


def runtimes(data):
    """[(library, version or "")] of the C and C++ runtimes linked into the program {data} (not those it loads): the
    MinGW-w64 runtime and winpthreads, GCC's libstdc++ and libgcc, and glibc."""
    out = []
    gcc = native.gcc_version(data)
    if data[:2] == b"MZ":
        imports = [d.lower() for d in upstream.pe_imports(data)]
        if b"Mingw-w64 runtime failure" in data:
            out.append(("MinGW-w64 runtime", ""))
            if gcc and not any(d.startswith(("libgcc_s", "libstdc++")) for d in imports):
                out.append((GCC_RUNTIME, gcc))
        if b"winpthreads" in data:
            out.append(("MinGW-w64 winpthreads", ""))
    elif data[:4] == b"\x7fELF":
        static = not upstream.elf_interpreter(data)
        if static and b"FATAL: kernel too old" in data:
            m = re.search(rb"GLIBC_PTHREAD_STACKSIZE\x00(\d+\.\d+(?:\.\d+)?)\x00", data)
            out.append(("glibc", m.group(1).decode("ascii") if m else ""))
        if gcc and CPP.search(data) and (static or b"libstdc++.so.6\x00" not in data):
            out.append((GCC_RUNTIME, gcc))
    return out


def embedded(tool, src, work, binaries):
    """The packages of the programs and data philosopher embeds, each listed for the packages of FragPipe whose
    binary (of {binaries}, by release zip) holds its gzip data."""
    assets = {}  # (folder, asset) -> bytes
    keys = {}  # "folder/asset" -> the packages of FragPipe that hold it
    for f in sorted((src / "lib").rglob("bindata.go.zip")):
        folder = f.parent.relative_to(src).as_posix()
        for name, data in bindata_assets(f).items():
            assets[(folder, name)] = data
        for name, data in bindata_assets(f, raw=True).items():
            sample = data[len(data) // 2:len(data) // 2 + 64]
            keys[f"{folder}/{name}"] = set().union(*(tool.keys_of(a) for a, b in binaries.items() if sample in b))
            if not keys[f"{folder}/{name}"]:
                raise SystemExit(f"{folder}/{name}: no binary of the release holds its gzip data; find out how "
                                 "philosopher embeds it now")

    def on(files):
        return set().union(*(keys[f] for f in files))

    tpp = {}  # TPP version -> {program name: [(folder/name, bytes)]}
    tpp_folder = {}  # folder -> TPP version its programs show
    unversioned = []  # (folder, program, file name, bytes) whose binary shows no TPP version
    other = {}  # (package name, version) -> files
    programs = []  # (folder/name, bytes, origin): ("tpp", version), ("comet", version) or None

    def add(key, folder, name):
        other.setdefault(key, set()).add(f"{folder}/{name}")

    for (folder, name), data in assets.items():
        stem = re.sub(r"\.exe$", "", name)
        if stem in TPP_PROGRAMS:
            v = upstream.first_match(r"TPP v(\d+\.\d+\.\d+(?:-\w+)?)", upstream.strings(data))
            if v:
                tpp.setdefault(v, {}).setdefault(stem, []).append((f"{folder}/{name}", data))
                tpp_folder[folder] = v
            else:
                unversioned.append((folder, stem, name, data))
        elif re.match(r"comet\.\d{7}\.", name):
            m = re.match(r"comet\.(\d{4})(\d{2})(\d)", name)
            version = f"{m.group(1)}.{m.group(2)} rev. {m.group(3)}"
            add(("Comet", version), folder, name)
            programs.append((f"{folder}/{name}", data, ("comet", version)))
        elif stem == "cd-hit":
            v = upstream.first_match(r"CD-HIT version (\d+\.\d+(?:\.\d+)?)", upstream.strings(data)) or ""
            add(("CD-HIT", v), folder, name)
            programs.append((f"{folder}/{name}", data, None))
        elif name == "mv.exe":
            add(("GNU fileutils mv", fileutils_version(f"{folder}/{name}", data)), folder, name)
        elif name == "libgcc_s_dw2-1.dll":
            add(("libgcc_s_dw2-1.dll", ""), folder, name)
        elif name == "zlib1.dll":
            v = upstream.first_match(r"inflate (\d+\.\d+\.\d+) Copyright", upstream.strings(data)) or ""
            add(("zlib1.dll", v), folder, name)
        elif name == "unimod.obo":
            add(("Unimod", ""), folder, name)
        elif name.startswith("crap-"):
            add(("cRAP", ""), folder, name)
    for folder, stem, name, data in unversioned:  # batchcoverage: the TPP version of the programs beside it
        v = tpp_folder.get(folder, "")
        tpp.setdefault(v, {}).setdefault(stem, []).append((f"{folder}/{name}", data))
    tags = {version: tpp_tag(version) for version in tpp}
    for version, by_program in tpp.items():
        programs += [(path, data, ("tpp", version)) for files in by_program.values() for path, data in files]

    packages = []
    for version in sorted(tpp):
        package = tpp_package(tool, version, sorted(tpp[version], key=str.lower), tags[version])
        packages += common.ship([package], on(path for files in tpp[version].values() for path, _ in files))
    known = {
        "Comet": ("Apache-2.0", "https://github.com/UWPR/Comet", lambda version: comet_texts(tool, version)),
        "CD-HIT": ("GPL-2.0-only", "https://github.com/weizhongli/cdhit", cdhit_texts),
        "GNU fileutils mv": ("GPL-2.0-or-later", "https://www.gnu.org/software/coreutils/", fileutils_texts),
        "libgcc_s_dw2-1.dll": (native.GCC_EXCEPTION, "https://gcc.gnu.org/",
                               lambda version: native.gcc_texts(LIBGCC_DLL_TEXTS)),
        "zlib1.dll": ("Zlib", "https://zlib.net/", lambda version: [zlib_text(version)]),
        "Unimod": ("LicenseRef-Design-Science-License", "https://www.unimod.org/",
                   lambda version: [unimod_notice(tool) + "\n\n"
                                    + upstream.repo_license_text(tool, "LicenseRef-Design-Science-License")]),
        "cRAP": ("NOASSERTION", "https://www.thegpm.org/crap/", None),
    }
    urls = {"GNU fileutils mv": "https://sourceforge.net/projects/unxutils/"}
    sources = {"GNU fileutils mv": f"{UNXUTILS['source']} (its folder {UNXUTILS['folder']}, the UnxUtils port of "
                                   f"{FILEUTILS['url']})",
               "libgcc_s_dw2-1.dll": "https://ftp.gnu.org/gnu/gcc/"}  # the GCC release of the DLL is unknown
    for (name, version), files in sorted(other.items()):
        license, url, texts_of = known[name]
        if name == "GNU fileutils mv":
            check_fileutils(assets, files)
        texts = list(texts_of(version)) if texts_of else []
        # libgcc_s_dw2-1.dll ships as a file of its own, so its source is offered despite the runtime exception.
        packages += common.ship([upstream.package(name, version, license, urls.get(name, url), texts,
                                                  sources.get(name, ""), library_file=name == "libgcc_s_dw2-1.dll")],
                                on(files))
    for (name, version), files in sorted(other.items()):
        if name == "Comet":
            packages += common.ship([twiddle_package(version)], on(files))
    packages += libraries(tool, programs, tags, on)
    packages += vocabularies(tool, programs, tags, on)
    return packages


def unimod_notice(tool):
    """Unimod's notice, as resources/unimod/NOTICE of FragPipe gives it (the indented paragraph that starts with its
    copyright line), on one line (as rust.py's EMBED_NOTICES gives it), so the list gives it as Unimod's copyright
    line."""
    path = Path(tool.repo_root) / "resources" / "unimod" / "NOTICE"
    m = re.search(r"^[ \t]+(Copyright \(C\) [^\n]*\bUnimod\b[^\n]*(?:\n[ \t]+\S[^\n]*)*)",
                  path.read_text(encoding="utf-8") if path.is_file() else "", re.M)
    if not m:
        raise SystemExit("resources/unimod/NOTICE no longer gives Unimod's notice (an indented paragraph that starts "
                         "\"Copyright (C) ... Unimod\"); check unimod_notice in go.py")
    return " ".join(m.group(1).split())


def tpp_package(tool, version, names, tag):
    """The package of TPP {version}, whose programs {names} are embedded, with the texts of TPP's tree at {tag}: the
    Licensing section of its README, the notice of each program's source file, and the GPL 2 and LGPL 2.1."""
    readme = svn_text(f"{TPP_REPO_SVN}/{tag}/README")
    at = readme.find("Licensing\n")
    if at < 0 or TPP_README not in flat(readme[at:]):
        raise SystemExit(f"TPP {tag}: README no longer says '{TPP_README}'; check the TPP entry of go.py")
    texts = [readme[at:].strip()]
    for program in names:
        path = TPP_SOURCES.get(program)
        if not path:
            raise SystemExit(f"go.py: no source file of TPP's {program} is named in TPP_SOURCES")
        text = notice(svn_text(f"{TPP_REPO_SVN}/{tag}/src/{path}"))
        if not text:
            raise SystemExit(f"TPP {tag}: src/{path} has no copyright and license notice at its top")
        texts.append(text)
    texts += [upstream.repo_license_text(tool, "GPL-2.0"), upstream.repo_license_text(tool, "LGPL-2.1")]
    # the revision TPP {version} was built from is unknown when no tag holds it: then the repository
    source = f"{TPP_REPO_SVN}/{tag}" if tag == release_tag(version) else TPP_SVN
    return upstream.package("Trans-Proteomic Pipeline", version, "GPL-2.0-only AND LGPL-2.1-or-later",
                            "https://sourceforge.net/projects/sashimi/", texts, source)


# --- Libraries compiled into the embedded programs ------------------------------------------------------------

def libraries(tool, programs, tags, on):
    """The packages of the libraries compiled into the embedded {programs} [(path, bytes, origin)]: those their
    strings show, with the versions they show, else those of the source tree they were built from (extern/ of
    TPP's tree at its tag, MSToolkit of Comet's tree at its release tag), and the runtimes linked into them; each
    listed for the packages of FragPipe that hold the programs ({on} of their paths). The libraries a program loads
    at run time (those of the Linux system, and of Windows) are not listed."""
    found = {}  # (name, version) -> {"files": set, "origins": set}
    for path, data, origin in programs:
        libs = compiled_in(data)
        if origin and origin[0] == "comet":
            tree = comet_tree(origin[1])
            for name in ("Expat", "zlib"):  # Comet's Makefile and MSToolkitLite.vcxproj compile them in
                if libs.get(name) and libs[name] != tree[name]:
                    raise SystemExit(f"{path}: {name} {libs[name]}, but Comet's tree holds {tree[name]}")
                libs[name] = tree[name]
            libs.update(MSToolkit=tree["MSToolkit"], mzParser="")
        elif origin and origin[0] == "tpp":
            extern = tpp_extern(tags[origin[1]])
            for name in ("Expat", "GSL", "FANN", "gzstream", "ProteoWizard"):
                if name not in libs:
                    continue
                if libs[name] and extern.get(name) and libs[name] != extern[name]:
                    raise SystemExit(f"{path}: {name} {libs[name]}, but extern/ of TPP's {tags[origin[1]]} holds "
                                     f"{extern[name]}")
                libs[name] = libs[name] or extern.get(name, "")
        for name, version in list(libs.items()) + runtimes(data):
            entry = found.setdefault((name, version), {"files": set(), "origins": set()})
            entry["files"].add(path)
            if origin:
                entry["origins"].add(origin)
    if not found:
        return []

    packages = []
    for (name, version), entry in sorted(found.items(), key=lambda kv: (kv[0][0].lower(),
                                                                        native.version_key(kv[0][1]))):
        texts, source = library_texts(tool, name, version, entry["origins"], tags)
        license, url = LIBRARY_INFO[name]
        packages += common.ship([upstream.package(name, version, license, url, texts, source)], on(entry["files"]))
    check_ramp([(path, data) for path, data, origin in programs if origin and origin[0] == "tpp"],
               sorted(set(tags.values())))
    return packages


def tpp_extern(tag):
    """{library: version} of the archives and trees in extern/ of TPP's tree at {tag}."""
    names = svn_names(f"{TPP_REPO_SVN}/{tag}/extern")
    out = {}
    for name, pattern in (("Expat", r"expat-(\d+\.\d+\.\d+)\.tar\.gz"), ("GSL", r"gsl-(\d+\.\d+(?:\.\d+)?)\.tar\.gz"),
                          ("FANN", r"fann-(\d+\.\d+\.\d+)\.tar\.gz")):
        versions = [m.group(1) for n in names for m in [re.fullmatch(pattern, n)] if m]
        if len(versions) == 1:
            out[name] = versions[0]
    if "gzstream.tgz" in names:
        out["gzstream"] = upstream.tar_text(fetch(f"{TPP_REPO_SVN}/{tag}/extern/gzstream.tgz"),
                                            "gzstream/version").split()[0]
    if "ProteoWizard/" in names:
        version = svn_text(f"{TPP_REPO_SVN}/{tag}/extern/ProteoWizard/pwiz-src/VERSION")
        m = re.search(r"(\d+)[ .](\d+)[ .](\d+)", version)
        if m:
            out["ProteoWizard"] = ".".join(m.groups())
    return out


def comet_tag(version):
    """release_2019011 for Comet 2019.01 rev. 1."""
    m = re.fullmatch(r"(\d{4})\.(\d{2}) rev\. (\d)", version)
    return f"release_{m.group(1)}{m.group(2)}{m.group(3)}"


def comet_tree(version):
    """{"MSToolkit", "Expat", "zlib": version} of the MSToolkit in Comet's tree at the release tag of Comet
    {version}."""
    tag = comet_tag(version)
    readme = svn_text(f"{COMET_SVN}/{tag}/MSToolkit/README.md")
    out = {"MSToolkit": re.search(r"^### Version (\S+),", readme, re.M).group(1)}
    src = svn_names(f"{COMET_SVN}/{tag}/MSToolkit/src")
    for name, prefix in (("Expat", "expat-"), ("zlib", "zlib-")):
        out[name] = next(n[len(prefix):].rstrip("/") for n in src if n.startswith(prefix))
    return out


def library_texts(tool, name, version, origins, tags):
    """(texts, source) of the library {name} {version}, found in programs of {origins}."""
    tpp_tags = sorted({tags[v] for kind, v in origins if kind == "tpp"})
    comet_tags = sorted({comet_tag(v) for kind, v in origins if kind == "comet"})
    at_tpp = native.and_join(tpp_tags)
    extern = f"{TPP_REPO_SVN}/{tpp_tags[0]}/extern" if tpp_tags else None
    if name == "Expat" and extern:
        archive = f"{extern}/expat-{version}.tar.gz"
        return ([upstream.tar_text(fetch(archive), f"expat-{version}/COPYING")], archive)
    if name == "Expat":
        tree = f"{COMET_SVN}/{comet_tags[0]}/MSToolkit/src/expat-{version}"
        return ([svn_text(f"{tree}/COPYING")], tree)
    if name == "zlib":
        return ([zlib_text(version)], "")
    if name == "gzstream":
        archive = fetch(f"{extern}/gzstream.tgz")
        return ([notice(upstream.tar_text(archive, "gzstream/gzstream.h")),
                 upstream.tar_text(archive, "gzstream/COPYING.LIB")],
                f"{extern}/gzstream.tgz, with gzstream.patch beside it")
    if name == "mzParser":
        texts = [notice(svn_text(f"{TPP_REPO_SVN}/{tag}/src/Parsers/mzParser/mzParser.h")) for tag in tpp_tags]
        texts += [notice(svn_text(f"{COMET_SVN}/{tag}/MSToolkit/include/mzParser.h")) for tag in comet_tags]
        where = ([f"src/Parsers/mzParser of TPP's tree at {at_tpp}"] if tpp_tags else []) \
            + ([f"MSToolkit/src/mzParser of Comet's tree at {native.and_join(comet_tags)}"] if comet_tags else [])
        if any("FreeBSD License" not in flat(t or "") for t in texts):
            raise SystemExit("mzParser.h no longer names the FreeBSD License; check the mzParser entry of go.py")
        # the LICENSE file mzParser.h points to is in neither tree: the terms are given by the text of LIBRARY_INFO's id
        return (texts + [upstream.repo_license_text(tool, LIBRARY_INFO["mzParser"][0])], "; ".join(where))
    if name == XTANDEM_SAX:
        folders = [f"{TPP_REPO_SVN}/{tag}/src/Parsers/mzParser" for tag in tpp_tags] \
            + [f"{COMET_SVN}/{tag}/MSToolkit/src/mzParser" for tag in comet_tags]
        texts = []
        for folder in folders:
            for file, marks in XTANDEM_SAX_FILES.items():
                text = native.first_comment(svn_text(f"{folder}/{file}"))
                if not text or any(m not in flat(text) for m in marks):
                    raise SystemExit(f"{folder}/{file} no longer begins with a notice that names "
                                     f"{' and '.join(marks)}; check XTANDEM_SAX_FILES in go.py")
                texts.append(text)
        where = ([f"src/Parsers/mzParser of TPP's tree at {at_tpp}"] if tpp_tags else []) \
            + ([f"MSToolkit/src/mzParser of Comet's tree at {native.and_join(comet_tags)}"] if comet_tags else [])
        return (list(dict.fromkeys(texts)), "; ".join(where))
    if name == "MS-Numpress":
        files = [f"{TPP_REPO_SVN}/{tag}/src/Parsers/mzParser/MSNumpress.cpp" for tag in tpp_tags] \
            + [f"{COMET_SVN}/{tag}/MSToolkit/src/mzParser/MSNumpress.cpp" for tag in comet_tags]
        texts = [native.first_comment(svn_text(f)) for f in files]
        if any(not t or "Copyright 2013 Johan Teleman" not in t or "Apache License, Version 2.0" not in flat(t)
               for t in texts):
            raise SystemExit("MSNumpress.cpp no longer states Johan Teleman's copyright and the Apache License 2.0; "
                             "check the MS-Numpress entry of go.py")
        where = ([f"src/Parsers/mzParser of TPP's tree at {at_tpp}"] if tpp_tags else []) \
            + ([f"MSToolkit/src/mzParser of Comet's tree at {native.and_join(comet_tags)}"] if comet_tags else [])
        return (texts + [upstream.repo_license_text(tool, "Apache-2.0")], "; ".join(where))
    if name == "MSToolkit":
        tree = f"{COMET_SVN}/{comet_tags[0]}/MSToolkit"
        readme = svn_text(f"{tree}/README.md")
        return ([readme[readme.index("### License"):].strip(), upstream.repo_license_text(tool, "Apache-2.0")], tree)
    if name == "ProteoWizard":
        tree = f"{extern}/ProteoWizard/pwiz-src"
        return ([svn_text(f"{tree}/LICENSE"), svn_text(f"{tree}/NOTICE")], tree)
    if name == "Boost":
        ref = f"boost-{version}"
        return ([upstream.github_text(native.BOOST_REPO, ref, "LICENSE_1_0.txt")], "")
    if name == "GSL":
        archive = f"{extern}/gsl-{version}.tar.gz"
        data = fetch(archive)
        if not GPL3_LATER.search(flat(upstream.tar_text(data, f"gsl-{version}/specfunc/gamma.c"))):
            raise SystemExit(f"GSL {version}: specfunc/gamma.c no longer states the GPL version 3 or later")
        rights = gsl_rights(data)
        if not any("Gerard Jungman" in line for line in rights):
            raise SystemExit(f"GSL {version}: no copyright line of its source files was read; check gsl_rights")
        return (["\n".join(rights) + "\n\n" + upstream.tar_text(data, f"gsl-{version}/COPYING")], archive)
    if name == "FANN":
        archive = f"{extern}/fann-{version}.tar.gz"
        data = fetch(archive)
        return ([notice(upstream.tar_text(data, f"fann-{version}/src/fann.c")),
                 upstream.tar_text(data, f"fann-{version}/COPYING")], archive)
    if name == "MinGW-w64 runtime":
        return ([upstream.github_text(MINGW_REPO, MINGW_TAG, MINGW_RUNTIME_TEXT)], "")
    if name == "MinGW-w64 winpthreads":
        return ([upstream.github_text(MINGW_REPO, MINGW_TAG, "mingw-w64-libraries/winpthreads/COPYING")], "")
    if name == GCC_RUNTIME:
        return (native.gcc_texts(version), f"https://ftp.gnu.org/gnu/gcc/gcc-{version}/")
    if name == "glibc":
        if version != "2.12":  # the sentences below are on the glibc 2.12 of RHEL 6 / CentOS 6
            raise SystemExit(f"glibc {version} is linked into an embedded program; check the glibc entry of go.py")
        ref = f"glibc-{version}"
        # upstream glibc {version}, the tag {ref} of https://sourceware.org/git/glibc.git; the program was built on
        # RHEL 6 / CentOS 6, whose patched glibc {version} source release is unknown
        return ([upstream.github_text(GLIBC_REPO, ref, "COPYING.LIB"),
                 upstream.github_text(GLIBC_REPO, ref, "LICENSES")],
                f"https://github.com/{GLIBC_REPO}/tree/{ref}")
    raise SystemExit(f"go.py: no texts for the library {name}")


# A token of C or C++ code that may hold a quote: a comment, a string literal (its text in group 1) or a character
# literal. Read from the start of the code, these keep the text between two literals out of the literals.
C_TOKEN = re.compile(r"""/\*.*?\*/|//[^\n]*|"((?:[^"\\\n]|\\.)*)"|'(?:[^'\\\n]|\\.)*'""", re.S)


def c_strings(code):
    """The string literals of the C or C++ source {code} (bytes), each as the bytes it puts in a program (its escapes
    read)."""
    text = code.decode("latin-1")
    return {m.group(1).encode("latin-1").decode("unicode_escape").encode("latin-1")
            for m in C_TOKEN.finditer(text) if m.group(1) is not None}


def check_ramp(tpp_programs, tags):
    """Checks that the RAMP functions of the TPP programs are mzParser's RAMPface, not TPP's own RAMP (LGPL), which
    would need its own entry: the programs with RAMP functions hold RAMPface's message and none of the messages of
    src/Parsers/ramp/ramp.cpp at {tags} (its string literals of 16 or more characters with a space) that
    src/Parsers/mzParser/RAMPface.cpp does not also have."""
    with_ramp = [(path, data) for path, data in tpp_programs if b"rampOpenFile" in data]
    if not with_ramp:
        return
    messages = set()
    for tag in tags:
        ramp = c_strings(fetch(f"{TPP_REPO_SVN}/{tag}/src/Parsers/ramp/ramp.cpp"))
        face = c_strings(fetch(f"{TPP_REPO_SVN}/{tag}/src/Parsers/mzParser/RAMPface.cpp"))
        messages |= {s for s in ramp - face if len(s) >= 16 and b" " in s}
    for path, data in with_ramp:
        if RAMPFACE not in data or any(m in data for m in messages):
            raise SystemExit(f"{path}: its RAMP functions may be TPP's own RAMP (ramp.cpp); list RAMP in go.py")


def zlib_text(version):
    """The notice of zlib {version}: the first comment of its zlib.h, which holds its license."""
    return native.first_comment(upstream.github_text(ZLIB_REPO, f"v{version}", "zlib.h"))


def fileutils_texts(version):
    archive = fetch(FILEUTILS["url"])
    if hashlib.sha256(archive).hexdigest() != FILEUTILS["sha256"]:
        raise SystemExit(f"{FILEUTILS['url']}: its sha256 is not the one go.py pins")
    return [upstream.tar_text(archive, FILEUTILS["text"])]


def fileutils_version(path, data):
    """The fileutils version of the mv {path}: the VERSION string its --version prints, which must be the version of
    the archive FILEUTILS names."""
    m = re.search(FILEUTILS["version_mark"], data)
    if not m or m.group(1).decode("ascii") != FILEUTILS["version"]:
        found = m.group(1).decode("ascii") if m else "no version"
        raise SystemExit(f"{path} shows {found}, not fileutils {FILEUTILS['version']}; check FILEUTILS in go.py")
    return FILEUTILS["version"]


def check_fileutils(assets, files):
    """Checks that each mv {files} holds the marks of FILEUTILS and is UnxUtils' mv.exe (see UNXUTILS)."""
    archive = fetch(UNXUTILS["zip"])
    if hashlib.sha256(archive).hexdigest() != UNXUTILS["sha256"]:
        raise SystemExit(f"{UNXUTILS['zip']}: its sha256 is not the one go.py pins")
    with zipfile.ZipFile(io.BytesIO(archive)) as z:
        port = pe_section_bytes(z.read(UNXUTILS["member"]))
    for path in files:
        data = assets[tuple(path.rsplit("/", 1))]
        missing = [m.decode() for m in FILEUTILS["marks"] if m not in data]
        if missing:
            raise SystemExit(f"{path} lacks {', '.join(missing)}; check FILEUTILS in go.py")
        sections = pe_section_bytes(data)
        if any(not sections.get(s) or sections.get(s) != port.get(s) for s in UNXUTILS["sections"]):
            raise SystemExit(f"{path}: its sections {', '.join(UNXUTILS['sections'])} are not those of "
                             f"{UNXUTILS['member']} of UnxUtils.zip; find the port it was built by and check UNXUTILS "
                             "in go.py")


def pe_section_bytes(data):
    """{name: bytes} of the sections of the PE file {data}, each as its virtual size gives it (without the padding of
    the file's alignment)."""
    pe = int.from_bytes(data[0x3c:0x40], "little")
    count = int.from_bytes(data[pe + 6:pe + 8], "little")
    table = pe + 24 + int.from_bytes(data[pe + 20:pe + 22], "little")
    out = {}
    for i in range(count):
        s = table + 40 * i
        name = data[s:s + 8].rstrip(b"\0").decode("latin-1")
        vsize, _, rsize, raw = (int.from_bytes(data[s + k:s + k + 4], "little") for k in (8, 12, 16, 20))
        out[name] = data[raw:raw + min(vsize or rsize, rsize)]
    return out


def comet_texts(tool, version):
    """The texts of Comet {version}: the notices of Comet.cpp and of the source files of CometSearch/ in Comet's tree
    at its release tag (which has no license file), the Apache License 2.0 with the copyright of the University of
    Washington, and license-texts/Apache-2.0.txt."""
    tree = f"{COMET_SVN}/{comet_tag(version)}"
    files = ["Comet.cpp"] + [f"CometSearch/{n}" for n in svn_names(f"{tree}/CometSearch")
                             if re.search(r"\.(cpp|h)$", n)]
    notices = {}  # notice -> the files that begin with it
    for f in files:
        text = native.first_comment(svn_text(f"{tree}/{f}"))
        if text and re.search(r"(?i)copyright", text) and "Apache License, Version 2.0" in flat(text):
            notices.setdefault(uncomment(text), []).append(f)
    if not any("Comet.cpp" in fs and "University of Washington" in n for n, fs in notices.items()):
        raise SystemExit(f"{tree}/Comet.cpp no longer begins with the University of Washington's copyright and the "
                         "Apache License 2.0; check comet_texts in go.py")
    return list(notices) + [upstream.repo_license_text(tool, "Apache-2.0")]


TWIDDLE = ("Coded by Matthew Belmonte", "Permission for use and distribution is hereby granted",
           "Algorithm 382: Combinations of M out of N Objects")


def twiddle_package(version):
    """The package of twiddle.c of Matthew Belmonte, which CometSearch/CometSearch.cpp of Comet {version} holds and
    calls, with its notice."""
    path = f"{COMET_SVN}/{comet_tag(version)}/CometSearch/CometSearch.cpp"
    source = svn_text(path)
    m = re.search(r"/\*\s*twiddle\.c.*?\*/", source, re.S)
    if not m or any(mark not in flat(m.group()) for mark in TWIDDLE) or not re.search(r"[^:\w]twiddle\(", source):
        raise SystemExit(f"{path} no longer holds and calls twiddle.c with Matthew Belmonte's notice; check "
                         "twiddle_package in go.py")
    return upstream.package("twiddle.c (Matthew Belmonte)", "", "LicenseRef-twiddle", "", [m.group()], path)


def gsl_rights(archive):
    """The different copyright notices of the first comments of the .c and .h files of the GSL source {archive} (a
    .tar.gz), each on one line (see join_continued), in the order of the files: of the library, not of its tests
    (test*), programs (gsl-*) and documentation."""
    out = []
    with tarfile.open(fileobj=io.BytesIO(archive)) as t:
        for m in sorted(t.getmembers(), key=lambda m: m.name):
            base = m.name.rsplit("/", 1)[-1]
            if not m.isfile() or not re.search(r"\.[ch]$", base) or base.startswith(("test", "gsl-")) \
                    or "/doc/" in m.name:
                continue
            comment = re.search(r"/\*.*?\*/", upstream.decode(t.extractfile(m).read())[:4000], re.S)
            for line in uncomment(comment.group()).split("\n") if comment else []:
                line = " ".join(line.split())
                if common.copyright_line(line) and not re.match(r"(?i)\W*all rights reserved", line) \
                        and line not in out:
                    out.append(line)
    return out


def obo_header(obo):
    """The header of the OBO file {obo}: what comes before its first stanza."""
    return re.split(r"^\[(?:Term|Typedef)\]", obo, maxsplit=1, flags=re.M)[0]


def vocabularies(tool, programs, tags, on):
    """The packages of the controlled vocabularies of the cv tables of ProteoWizard that the TPP {programs} hold (see
    CV_TABLE): the PSI-MS vocabulary and UO, read from the .obo files of PWIZ_CV of TPP's tree at the programs' tags;
    the programs hold each vocabulary's version as text. unit.obo states no license; UO is listed under the license
    that the OBO Foundry registry gives it (UO_REGISTRY). Each comes with the attribution and the marking of an
    extract that CC BY asks for."""
    holders = [(path, data, tags[origin[1]]) for path, data, origin in programs
               if origin and origin[0] == "tpp" and CV_TABLE in data]
    if not holders:
        return []
    obos = {}  # tag -> (psi-ms.obo header fields, its MS ids, unit.obo date, its UO ids)
    for tag in sorted({tag for _, _, tag in holders}):
        base = f"{TPP_REPO_SVN}/{tag}/{PWIZ_CV}"
        psi, unit = (common.normalized(svn_text(f"{base}/{f}")) for f in ("psi-ms.obo", "unit.obo"))
        head = obo_header(psi)
        fields = {k: re.search(rf"^{k}: (.+)$", head, re.M) for k in ("data-version", "remark: publisher")}
        stated = re.search(r"^remark: This work is licensed under the (.+?)\.?$", head, re.M)
        if not stated or stated.group(1) not in CV_LICENSES or not all(fields.values()):
            raise SystemExit(f"{base}/psi-ms.obo: its header does not state a license CV_LICENSES knows, or lacks its "
                             "data-version or publisher")
        date = re.search(r"^date: (\d\d):(\d\d):(\d{4})", obo_header(unit), re.M)
        if not date or re.search(r"(?i)licen[cs]e", obo_header(unit)):
            raise SystemExit(f"{base}/unit.obo: its header has no date, or now states a license; check vocabularies "
                             "in go.py")
        obos[tag] = ({k: v.group(1) for k, v in fields.items()} | {"statement": stated.group(1)},
                     set(re.findall(r"^id: (MS:\d{7})$", psi, re.M)), "-".join(reversed(date.groups())),
                     ":".join(date.groups()), set(re.findall(r"^id: (UO:\d{7})$", unit, re.M)))
    registry = upstream.github_text(*UO_REGISTRY)
    if UO_REGISTRY_LICENSE[0] not in registry:
        raise SystemExit(f"{UO_REGISTRY[2]} of {UO_REGISTRY[0]} at {UO_REGISTRY[1]} does not name "
                         f"{UO_REGISTRY_LICENSE[0]}; check UO_REGISTRY in go.py")
    packages, by_version = [], {}
    for path, data, tag in holders:
        cv, ms_ids, uo_date, uo_mark, uo_ids = obos[tag]
        for mark in (cv["data-version"], uo_mark):
            if b"\0" + mark.encode() + b"\0" not in data:
                raise SystemExit(f"{path} does not hold the version {mark} of the .obo files of {PWIZ_CV} at {tag}; "
                                 "check vocabularies in go.py")
        held_ms = {m.decode() for m in re.findall(rb"MS:\d{7}(?!\d)", data)} & ms_ids
        held_uo = {m.decode() for m in re.findall(rb"UO:\d{7}(?!\d)", data)} & uo_ids
        entry = by_version.setdefault((cv["data-version"], uo_date), {"files": [], "tags": set(), "counts": set(),
                                                                       "cv": cv})
        entry["files"].append(path)
        entry["tags"].add(tag)
        entry["counts"].add((len(held_ms), len(ms_ids), len(held_uo), len(uo_ids)))
    for (version, uo_date), entry in sorted(by_version.items()):
        cv, files = entry["cv"], entry["files"]
        psi_url = "https://github.com/HUPO-PSI/psi-ms-CV"
        uo_url = "https://github.com/bio-ontology-research-group/unit-ontology"
        psi = upstream.package(PSI_MS, version, CV_LICENSES[cv["statement"]], psi_url)
        psi.statements.append(common.attribution(
            psi.license,
            f"Published by the {cv['remark: publisher']} ({psi_url}). The programs hold extracts of it: "
            "ProteoWizard's cv tables."))
        uo = upstream.package(UO, uo_date, UO_REGISTRY_LICENSE[1], uo_url)
        uo.statements.append(common.attribution(
            UO_REGISTRY_LICENSE[1],
            f"From {uo_url}. The programs hold extracts of it: ProteoWizard's cv tables."))
        packages += common.ship([psi, uo], on(files))
    return packages


def cdhit_texts(version):
    """CD-HIT's license.txt at the last 4.6.x tag before the embedded builds (built in March and July 2016; V4.6.6
    has the same file): the GPL version 2 with no statement of later versions, so GPL-2.0-only."""
    tag = "V4.6.5" if version.startswith("4.6") else None
    if not tag:
        return []
    return [upstream.github_text("weizhongli/cdhit", tag, "license.txt")]
