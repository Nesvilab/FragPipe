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

"""Third-party programs whose source code comes as one archive, with the source code of the libraries compiled into
them and the binaries built from it (SAINTexpress).

The archive is the one components.json names as the tool's source; its sha256 is pinned here per version. The
binaries of the release zips must be the ones the archive holds, byte for byte, so that the archive is their source;
the libraries are the ones its build compiles in, at the versions its folders give. The archive and the zips are
read as data; nothing from them is run."""

import hashlib
import re
from pathlib import Path, PurePosixPath

from . import common, native, upstream

# (tool, version) -> (sha256 of the source archive, its top folder).
ARCHIVES = {
    ("saintexpress", "3.6.1"): ("5b14c10620194b76712a3d2be53b48ea9c5f526d37f58b6f7f4a1cf1e9f793bd",
                                "SAINTexpress_v3.6.1__2015-05-03/"),
}

MINGW_REPO = "mingw-w64/mingw-w64"
MINGW_TAG = "v4.0.2"  # the binaries show no MinGW-w64 version; this is its last release before SAINTexpress 3.6.1
MINGW_TEXT = "COPYING.MinGW-w64-runtime/COPYING.MinGW-w64-runtime.txt"
NLOPT_TEXTS = ["COPYING", "direct/COPYING", "cobyla/COPYRIGHT", "bobyqa/COPYRIGHT", "newuoa/COPYRIGHT",
               "slsqp/COPYRIGHT", "luksan/COPYRIGHT"]
# The text of NLopt's C++ part, StoGO, which NLopt's configure builds only --with-cxx: given only when a binary lacks
# the words NLopt's api/general.c names it with when it is not built.
NLOPT_CXX_TEXTS = ["stogo/COPYRIGHT"]
NLOPT_NO_CXX = b"StoGO (NOT COMPILED)"
# NLopt files whose notice is only their first comment: the Mersenne Twister of util/ (BSD-3-Clause).
NLOPT_HEADERS = ["util/mt19937ar.c"]
# The functions of the namespaces of libstdc++ and libsupc++ (std, __cxxabiv1, __gnu_cxx) that a Linux program
# defines as GLOBAL itself: parts of GCC's C++ library linked in statically, not taken from the system's libstdc++.so.6
# (the functions of templates the program instantiates are WEAK).
LIBSTDCXX_NAMES = re.compile(r"^(_ZNK?(St|10__cxxabiv1|9__gnu_cxx)|_ZSt|__cxa_)")
# Where the precompiled binaries of each platform of the release are in the archive.
PRECOMPILED = {"windows": "Precompiled_binaries/Windows64/", "linux": "Precompiled_binaries/Linux64/"}
# SAINTexpress's own source folders (one per program); the files of these that carry a copyright notice must be the
# NOTICED ones, whose notices name its copyright holders and the GPL version 3 or later.
SAINT_FOLDERS = ("SAINT-MRF-int/", "SAINT-MRF-spc/")
NOTICED = ["SAINT-MRF-int/main.cpp", "SAINT-MRF-spc/main.cpp"]
GPL3_LATER = "either version 3 of the License, or (at your option) any later version"


def collect(tool, options, work):
    collectors = {"saintexpress": saintexpress}
    if tool.name not in collectors:
        raise SystemExit(f"archive: no rules for {tool.name}")
    return collectors[tool.name](tool, work)


def source_archive(tool, work):
    """(path of the tool's source archive, its top folder), downloaded into {work} and checked against ARCHIVES."""
    pinned = ARCHIVES.get((tool.name, tool.version))
    if pinned is None:
        raise SystemExit(f"archive: no source archive is pinned for {tool.name} {tool.version}; add its sha256 and "
                         "top folder to ARCHIVES in third_party_licenses/archive.py")
    sha256, root = pinned
    url = tool.source_url + "/download" if "sourceforge.net/projects/" in tool.source_url else tool.source_url
    path = Path(work) / "source" / PurePosixPath(tool.source_url).name
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(upstream.url_bytes(url))
    digest = hashlib.sha256(path.read_bytes()).hexdigest()
    if digest != sha256:
        raise SystemExit(f"{tool.source_url}: sha256 {digest}, but archive.py pins {sha256}")
    return path, root


def saintexpress(tool, work):
    archive, root = source_archive(tool, work)

    def read(member):
        return upstream.zip_read(archive, root + member)

    def text(member):
        return upstream.decode(read(member))

    def header(member):
        found = re.match(r"\s*/\*(.*?)\*/", text(member), re.S)
        if not found or "Redistribution and use" not in found.group(1):
            raise SystemExit(f"archive: {member} no longer starts with the BSD notice archive.py expects")
        return "\n".join(line.strip() for line in found.group(1).strip().splitlines()) + "\n"

    # The binaries of the release zips are the archive's precompiled ones.
    binaries = {}
    for asset in tool.assets:
        zip_path = tool.zip(asset, work)
        for name in upstream.zip_members(zip_path):
            data = upstream.zip_read(zip_path, name)
            ours = PRECOMPILED[asset.platform] + PurePosixPath(name).name
            try:
                same = read(ours) == data
            except KeyError:
                same = False
            if not same:
                raise SystemExit(f"{asset.name}: {name} is not {ours} of the source archive, so the archive is not "
                                 "its source; this list cannot be made from it")
            binaries[f"{asset.platform}/{name}"] = data
    windows = [data for key, data in binaries.items() if key.startswith("windows/")]
    linux = [data for key, data in binaries.items() if key.startswith("linux/")]

    nlopt = re.search(r"AC_INIT\(nlopt, ([\d.]+),", text("nloptsrc/configure.ac")).group(1)
    boost = re.search(r'#define BOOST_LIB_VERSION "(\d+)_(\d+)(?:_(\d+))?"', text("boostsrc/boost/version.hpp"))
    boost = f"{boost.group(1)}.{boost.group(2)}.{boost.group(3) or 0}"
    gcc = native.newest(native.gcc_version(data) for data in windows)
    imports = sorted(set().union(*(native.dll_names(data) for data in windows)))
    system = {"kernel32.dll", "user32.dll", "msvcrt.dll"}
    if set(imports) - system:
        raise SystemExit(f"archive: the Windows binaries load {', '.join(sorted(set(imports) - system))}; "
                         "say which library each is in archive.py")
    mingw = all(b"Mingw-w64 runtime failure" in data for data in windows)
    # Parts of GCC's C++ library that the Linux programs define themselves (see LIBSTDCXX_NAMES), and its version: the
    # newest GCC their strings name, the one that links.
    linux_gcc = native.newest(native.gcc_version(data) for data in linux)
    linux_static = sorted(set().union(*({n for n in native.defined_functions(data) if LIBSTDCXX_NAMES.match(n)}
                                        for data in linux)))
    # StoGO, NLopt's C++ part, when a binary holds it.
    stogo = any(NLOPT_NO_CXX not in data for data in binaries.values())
    if not stogo and "--with-cxx" in text("Makefile"):
        raise SystemExit("archive: the Makefile now builds NLopt --with-cxx, but the programs say StoGO is not "
                         "compiled in; check NLOPT_CXX_TEXTS in archive.py")
    source = f"{tool.source_url} (the source archive)"
    # SAINTexpress's own copyright line, which the GPL asks every copy to carry and no file beside the list gives
    required = [common.Required(f"SAINTexpress {tool.version}", common.Statement(
        "notice", "GPL-3.0-or-later 4 (an appropriate copyright notice on each copy), which 6 applies to object code",
        " ".join(own_notices(archive, root, text))))]

    packages = [
        common.Package(
            "NLopt", nlopt, "LGPL-2.1-or-later AND MIT AND BSD-3-Clause", "https://github.com/stevengj/nlopt",
            [text(f"nloptsrc/{f}") for f in NLOPT_TEXTS + (NLOPT_CXX_TEXTS if stogo else [])]
            + [header(f"nloptsrc/{f}") for f in NLOPT_HEADERS]
            + [upstream.repo_license_text(tool, "LGPL-2.1")],
            source + ", folder nloptsrc"),
        upstream.package("Boost (program_options, and header-only libraries)", boost, "BSL-1.0",
                         "https://www.boost.org/",
                         [upstream.github_text(native.BOOST_REPO, f"boost-{boost}", "LICENSE_1_0.txt")]),
        common.Package("GNU C++ library and GCC runtime (libstdc++, libgcc; Windows)", gcc, native.GCC_EXCEPTION,
                       "https://gcc.gnu.org/", list(native.gcc_texts(gcc)), f"https://ftp.gnu.org/gnu/gcc/gcc-{gcc}/",
                       shipped=tool.on({"windows"})),
    ]
    if linux_static and linux_gcc:
        packages.append(common.Package(
            "GNU C++ library and GCC runtime (libstdc++, libgcc; Linux)", linux_gcc, native.GCC_EXCEPTION,
            "https://gcc.gnu.org/", list(native.gcc_texts(linux_gcc)), f"https://ftp.gnu.org/gnu/gcc/gcc-{linux_gcc}/",
            shipped=tool.on({"linux"})))
    if mingw:
        packages += common.ship([upstream.package(
            "MinGW-w64 runtime (Windows)", "", "LicenseRef-MinGW-w64-runtime", "https://www.mingw-w64.org/",
            [upstream.github_text(MINGW_REPO, MINGW_TAG, MINGW_TEXT)])], tool.on({"windows"}))

    return common.Result(source, packages, required)


def own_notices(archive, root, text):
    """The copyright lines of SAINTexpress's own notices, each once ("Copyright (C) <2011>  <Hyungwon Choi, Damian
    Fermin>"): those of the first comments of NOTICED, which must state the GPL version 3 or later and be the only
    files of SAINT_FOLDERS that name a copyright. The list states them, as SAINTexpress ships no file that holds them
    (COPYING beside the list is the GPL's text)."""
    noticed = sorted(m[len(root):] for m in upstream.zip_members(archive)
                     if m[len(root):].startswith(SAINT_FOLDERS) and re.search(r"(?i)copyright", text(m[len(root):])))
    if noticed != sorted(NOTICED):
        raise SystemExit(f"archive: the files of SAINTexpress that carry a notice are {', '.join(noticed)}, not "
                         f"{', '.join(NOTICED)}; check NOTICED in archive.py")
    lines = []
    for member in NOTICED:
        found = re.match(r"\s*/\*(.*?)\*/", text(member), re.S)
        comment = found.group(1) if found else ""
        line = re.search(r"Copyright \(C\) <\d{4}>\s+<[^>]+>", comment)
        if not line or GPL3_LATER not in " ".join(comment.split()):
            raise SystemExit(f"archive: {member} no longer starts with the GPL notice archive.py expects")
        if line.group() not in lines:
            lines.append(line.group())
    return lines
