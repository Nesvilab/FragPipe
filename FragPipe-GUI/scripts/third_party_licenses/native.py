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

"""Native programs that come as prebuilt binaries (percolator), with libraries of others beside them or
compiled into them.

The release zips are read as data: the version resource of a Windows file and the strings of a binary say what it
is, its version, and which libraries it holds. Every file of a zip is mapped to a package by the rules of its tool
here; a file no rule maps is listed as NOASSERTION and named in a warning, so that a new version that ships other
files shows them. Nothing from a zip is run."""

import difflib
import hashlib
import io
import re
import urllib.error
from pathlib import PurePosixPath

from . import common, upstream

VC_REDIST = "LicenseRef-Microsoft-VC-Redist"
VC_URL = "https://learn.microsoft.com/en-us/cpp/windows/latest-supported-vc-redist"
MSVC_RUNTIME = re.compile(r"^(msvcp|vcruntime|concrt|vcomp|msvcr)\d", re.I)

BOOST_REPO = "boostorg/boost"
BOOST_COMMIT = "f976a2b7b525300c0ff63ace104d2d83793d3153"  # the default branch when this was written, for a binary
# whose Boost version is not recorded; the Boost Software License 1.0 is the same in every Boost release
XERCES_REPO = "apache/xerces-c"
GCC_REPO = "gcc-mirror/gcc"
GCC_EXCEPTION = "GPL-3.0-or-later WITH GCC-exception-3.1"

PERCOLATOR_REPO = "percolator/percolator"
# The Windows binary of percolator's own release: percolator.exe of this asset of its GitHub release at the tag, which
# the build-windows job of its .github/workflows/triggered_build.yml makes with admin/builders/nativew64_build.bat.
# That script builds Boost from the archive that BOOST_BASE and BOOST_URL of PERCOLATOR_URLS name.
PERCOLATOR_WINDOWS_ASSET = "percolator-noxml-windows-portable.zip"
PERCOLATOR_URLS = "admin/builders/_urls_and_file_names_.bat"
# percolator's src/blas: BLAS routines in C, which its src/CMakeLists.txt always builds into a static library and links
# into percolator, for the SVMlin code (src/ssl.cpp calls them). LIBLINEAR_BLAS are the files of the blas folder of
# LIBLINEAR (BSD-3-Clause), each the same as LIBLINEAR's but for white space and at most two lines (percolator added
# them on 2020-04-13, commit a2f4af32; LIBLINEAR's folder is the same, but for white space, from its commit 2969922 of
# 2014 to 2022). The text is LIBLINEAR's COPYRIGHT at v230 (release 2.30, its last before 2020-04-13). dgemv.c of
# src/blas is not LIBLINEAR's.
LIBLINEAR = ("cjlin1/liblinear", "v230", "COPYRIGHT")
LIBLINEAR_BLAS = ("blas.h", "blasp.h", "daxpy.c", "ddot.c", "dnrm2.c", "dscal.c")
BLAS_ROUTINES = ("daxpy", "ddot", "dgemv", "dnrm2", "dscal")
NETLIB_BLAS = "https://www.netlib.org/blas/"
# The terms of the reference BLAS, the Licensing section of its page (NETLIB_BLAS): it "is a freely-available software
# package", and "We only ask that proper credit be given to the authors". That credit is the one condition of its use,
# so the list gives it, with each package that holds C translations of its routines (LIBLINEAR's and dgemv): the
# routines and their authors, as Netlib's Fortran files (NETLIB_BLAS + "<routine>.f") name them; each name is checked
# against percolator's file of the routine or, when that names none (dgemv.c), Netlib's.
NETLIB_CREDIT = "Netlib's terms of the reference BLAS (" + NETLIB_BLAS + ", Licensing): proper credit to its authors"
BLAS_AUTHORS = {
    "daxpy": (("Jack Dongarra",), "LINPACK, 1978"),
    "ddot": (("Jack Dongarra",), "LINPACK, 1978"),
    "dscal": (("Jack Dongarra",), "LINPACK, 1978"),
    "dnrm2": (("Sven Hammarling",), "1982"),
    "dgemv": (("Jack Dongarra", "Jeremy Du Croz", "Sven Hammarling", "Richard Hanson"), "1986"),
}
# Strings that libSVM (src/svm.cpp of percolator) and MSToolkit (src/converters/MSToolkit) leave in a binary that
# holds them: libSVM's messages, MSToolkit's name and its reader class.
LIBSVM_MARKS = (b"optimization finished, #iter", b"nSV = %d, nBSV = %d")
MSTOOLKIT_MARKS = (b"MSToolkit", b"MSReader")
# SVMlin, which percolator's src/ssl.cpp adapts: the archive of its release 1.0 (its ssl.cpp states the GPL version 2
# or later, and it ships the GPL's text as gpl.txt), checked against this sha256.
SVMLIN = {"version": "1.0", "url": "https://vikas.sindhwani.org/svmlin-v1.0.tar.gz",
          "sha256": "2647a23805dd6e6b35bbad47e08c1202446fbd8c8045256993a41b902a2b37e0",
          "notice": "svmlin-v1.0/ssl.cpp", "text": "svmlin-v1.0/gpl.txt"}
# Crux, which percolator's src/picked_protein adapts ("adapted from crux/src/c/..."; namespace PercolatorCrux, added in
# 2016): Crux's license.txt at the commit of crux-toolkit/crux-toolkit that last changed it (2013-09-11).
CRUX = ("crux-toolkit/crux-toolkit", "84c1303005aeb1a6a08fba70796165f4d1a95355", "license.txt")


def collect(tool, options, work):
    collectors = {"percolator": percolator}
    if tool.name not in collectors:
        raise SystemExit(f"native: no rules for {tool.name}")
    return collectors[tool.name](tool, work)


# --- Reading binaries ---------------------------------------------------------------------------------------------

def zips(tool, work):
    """platform -> (path of the release zip, names of its files)."""
    out = {}
    for asset in tool.assets:
        path = tool.zip(asset, work)
        out[asset.platform] = (path, upstream.zip_members(path))
    return out


def find(data, pattern):
    m = re.search(pattern, data)
    return m.group(1).decode("ascii") if m else None


def and_join(items):
    items = list(items)
    return ", ".join(items[:-1]) + " and " + items[-1] if len(items) > 1 else "".join(items)


def dll_names(data):
    """Lower-cased names of the DLLs a PE file names in its strings (its imports among them)."""
    return {m.decode("ascii").lower() for m in re.findall(rb"([\w.-]+\.dll)\x00", data, re.I)}


def file_version(data):
    return upstream.pe_fixed_version(data) or ""


def version_key(version):
    return tuple(int(n) for n in re.findall(r"\d+", version))


def newest(versions):
    """The highest of {versions} (dotted numbers; None and "" are skipped), or None."""
    versions = [v for v in versions if v]
    return max(versions, key=version_key) if versions else None


def gcc_version(data):
    """The newest GCC version that the "GCC: (...) x.y.z" idents of the binary {data} name, or None. A static link
    takes the runtime libraries of the GCC that links, which is the newest of the compilers whose objects it holds."""
    return newest(m.decode("ascii") for m in re.findall(rb"GCC: \([^)]*\) (\d+\.\d+\.\d+)", data))


def gcc_texts(version):
    """COPYING3 (the GPL version 3) and COPYING.RUNTIME (the GCC Runtime Library Exception) of GCC {version}."""
    ref = f"releases/gcc-{version}"
    return [upstream.github_text(GCC_REPO, ref, "COPYING3"), upstream.github_text(GCC_REPO, ref, "COPYING.RUNTIME")]


def first_comment(text):
    """The first C comment ("/* ... */") of {text}, verbatim, or None."""
    m = re.search(r"/\*.*?\*/", text, re.S)
    return m.group() if m else None


def elf_symbols(data):
    """(name, binding, type, defined) of each symbol of the .symtab and .dynsym of the 64-bit little-endian ELF file
    {data}: binding 1 is GLOBAL and 2 WEAK, type 2 is FUNC and 4 FILE; defined means it is in a section of the file."""
    shoff = int.from_bytes(data[0x28:0x30], "little")
    size, count = int.from_bytes(data[0x3a:0x3c], "little"), int.from_bytes(data[0x3c:0x3e], "little")
    sections = []
    for i in range(count):
        s = shoff + i * size
        sections.append(tuple(int.from_bytes(data[s + a:s + b], "little")
                              for a, b in ((4, 8), (0x18, 0x20), (0x20, 0x28), (0x28, 0x2c), (0x38, 0x40))))
    out = []
    for kind, offset, length, link, entry in sections:
        if kind not in (2, 11) or not entry:  # SHT_SYMTAB, SHT_DYNSYM
            continue
        names = sections[link][1]
        for k in range(offset, offset + length, entry):
            start = names + int.from_bytes(data[k:k + 4], "little")
            name = data[start:data.index(b"\0", start)].decode("ascii", "replace")
            out.append((name, data[k + 4] >> 4, data[k + 4] & 0xf, int.from_bytes(data[k + 6:k + 8], "little") != 0))
    return out


def defined_functions(data):
    """The names of the GLOBAL functions that the ELF file {data} defines (its own code, or code linked in
    statically)."""
    return {name for name, binding, kind, defined in elf_symbols(data) if defined and binding == 1 and kind == 2}


BUILTIN_TYPES = {"c": "char", "w": "wchar_t", "a": "signed char", "h": "unsigned char", "i": "int", "j": "unsigned int",
                 "l": "long", "m": "unsigned long", "d": "double", "f": "float", "b": "bool"}


def member_name(symbol):
    """The function the mangled name {symbol} of a member of a namespace or class names, as
    "std::ctype<char>::_M_widen_init" or "__cxxabiv1::__forced_unwind::~__forced_unwind" (template arguments of
    built-in types only), or {symbol} itself when it is of another form."""
    m = re.match(r"_ZNK?", symbol)
    if not m:
        return symbol
    i, parts = m.end(), []
    if symbol.startswith("St", i):
        parts, i = ["std"], i + 2
    while i < len(symbol) and symbol[i] != "E":
        digits = re.match(r"\d+", symbol[i:])
        if digits:
            i += len(digits.group())
            parts.append(symbol[i:i + int(digits.group())])
            i += int(digits.group())
        elif symbol[i] == "I" and parts:
            end = symbol.find("E", i)
            args = [BUILTIN_TYPES.get(c) for c in symbol[i + 1:end]]
            if end < 0 or not args or None in args:
                return symbol
            parts[-1] += "<" + ", ".join(args) + ">"
            i = end + 1
        elif symbol[i] in "CD" and symbol[i + 1:i + 2].isdigit() and parts:
            parts.append(("~" if symbol[i] == "D" else "") + parts[-1].split("<")[0])
            i += 2
        else:
            return symbol
    return "::".join(parts) if i < len(symbol) else symbol


def few_lines_differ(a, b, most=2):
    """Whether the texts {a} and {b} differ, white space aside, in at most {most} lines."""
    def lines(text):
        return [" ".join(line.split()) for line in text.splitlines() if line.strip()]
    return sum(1 for line in difflib.ndiff(lines(a), lines(b)) if line[:2] in ("- ", "+ ")) <= most


# --- percolator ---------------------------------------------------------------------------------------------------

def percolator(tool, work):
    packages, unmapped = [], []
    windows, linux = tool.on({"windows"}), tool.on({"linux"})
    archives = zips(tool, work)
    win_path, win_names = archives["windows"]
    linux_path, linux_names = archives["linux"]
    exe = upstream.zip_read(win_path, "windows/percolator.exe")
    elf = upstream.zip_read(linux_path, "linux/percolator")
    imported = dll_names(exe)
    for name in win_names:
        base = PurePosixPath(name).name
        if base in ("percolator.exe", "license.txt"):
            continue
        data = upstream.zip_read(win_path, name)
        if MSVC_RUNTIME.match(base):
            packages += common.ship([upstream.package(base, file_version(data), VC_REDIST, VC_URL)], windows)
        elif base.lower().startswith("xerces-c"):
            info = upstream.pe_version(data)
            version = find(info.get("ProductName", "").encode(), rb"Version (\d+\.\d+\.\d+)") or \
                file_version(data)
            texts = [upstream.github_text(XERCES_REPO, f"v{version}", "LICENSE"),
                     upstream.github_text(XERCES_REPO, f"v{version}", "NOTICE")]
            packages += common.ship([upstream.package("Apache Xerces-C++", version, "Apache-2.0",
                                                      "https://xerces.apache.org/xerces-c/", texts)], windows)
        else:
            unmapped.append(name)
            packages += common.ship([upstream.package(base, file_version(data), None)], windows)
    unmapped += [n for n in linux_names if PurePosixPath(n).name not in ("percolator", "license.txt")]

    binaries = (("percolator.exe", exe), ("the Linux percolator", elf))
    keys = {"percolator.exe": windows, "the Linux percolator": linux}

    def on(files):
        return set().union(*(keys[f] for f in files))

    tag = "rel-" + "-".join(f"{int(n):02d}" if i else n for i, n in enumerate(tool.version.split(".")))
    cmake = upstream.github_text(PERCOLATOR_REPO, tag, "src/CMakeLists.txt")

    # Boost: the version of percolator.exe is the one percolator's own release builds it with, when it is that file.
    boost_in = [f for f, d in binaries if b"boost" in d]
    release_boost = windows_release_boost(tag, exe) if "percolator.exe" in boost_in else None
    boost_of = {}  # binary -> Boost version ("" when unknown)
    for f in boost_in:
        boost_of[f] = release_boost[0] if f == "percolator.exe" and release_boost else ""
        ref = f"boost-{boost_of[f]}" if boost_of[f] else BOOST_COMMIT
        packages += common.ship([upstream.package("Boost", boost_of[f], "BSL-1.0", "https://www.boost.org/",
                                                  [upstream.github_text(BOOST_REPO, ref, "LICENSE_1_0.txt")])],
                                keys[f])

    # Code of others that percolator's own source tree adapts, which its license.txt does not name; found in the
    # binaries by the strings it leaves (SVMlin's messages, the namespace of the Crux classes).
    svmlin_in = [f for f, d in binaries if b"L2_SVM_MFN" in d]
    ssl = upstream.github_text(PERCOLATOR_REPO, tag, "src/ssl.cpp")
    if svmlin_in:
        adapted = first_comment(ssl) or ""
        if "Vikas Sindhwani" not in adapted:
            raise SystemExit(f"{PERCOLATOR_REPO} at {tag}: src/ssl.cpp no longer starts with SVMlin's notice")
        archive = upstream.url_bytes(SVMLIN["url"])
        if hashlib.sha256(archive).hexdigest() != SVMLIN["sha256"]:
            raise SystemExit(f"{SVMLIN['url']}: sha256 differs from the one native.py pins")
        own = first_comment(upstream.tar_text(archive, SVMLIN["notice"])) or ""
        if "either version 2 of the License, or (at your option) any later version" not in " ".join(own.split()):
            raise SystemExit(f"{SVMLIN['notice']} no longer states the GPL version 2 or later")
        texts = [adapted, own, upstream.tar_text(archive, SVMLIN["text"])]
        for f in svmlin_in:
            # The source code of the program the GPL'd code is part of: all of percolator (src/ssl.cpp and ssl.h adapt
            # SVMlin), and the Boost it compiles in, when its version is known.
            source = f"https://github.com/{PERCOLATOR_REPO}/tree/{tool.commit}"
            if boost_of.get(f):
                source += f", with Boost {boost_of[f]}: {release_boost[1]}"
            packages += common.ship([upstream.package("SVMlin", SVMLIN["version"], "GPL-2.0-or-later", SVMLIN["url"],
                                                      texts, source)], keys[f])

    # The BLAS routines of src/blas, which the SVMlin code calls: the Linux binary defines them (its symbols);
    # percolator.exe has no symbols, so it holds those src/ssl.cpp calls when it holds the SVMlin code and loads no
    # BLAS library.
    called = [r for r in BLAS_ROUTINES if ssl.count(f"{r}_(") > 1]  # its declaration, and calls
    blas_in = {}
    if svmlin_in:
        if "add_subdirectory(blas)" not in cmake or "${BLAS_LIBRARIES}" not in cmake:
            raise SystemExit(f"{PERCOLATOR_REPO} at {tag}: src/CMakeLists.txt no longer builds src/blas into "
                             "percolator; check LIBLINEAR and BLAS_ROUTINES in native.py")
        for f, data in binaries:
            if f not in svmlin_in:
                continue
            if data[:4] == b"\x7fELF":
                defined = defined_functions(data)
                blas_in[f] = [r for r in BLAS_ROUTINES if f"{r}_" in defined]
            elif any("blas" in d for d in imported):
                raise SystemExit("percolator.exe loads a BLAS library; say in native.py which routines it holds")
            else:
                blas_in[f] = called
    if any(blas_in.values()):
        repo, ref, path = LIBLINEAR
        ours = upstream.github_list(PERCOLATOR_REPO, tag, "src/blas")
        linked = sorted({f"{r}.c" for routines in blas_in.values() for r in routines} & set(LIBLINEAR_BLAS))
        for name in LIBLINEAR_BLAS:
            text = upstream.github_text(PERCOLATOR_REPO, tag, f"src/blas/{name}") if name in ours else ""
            credits = name not in linked or "jack dongarra, linpack" in text.lower()
            if not few_lines_differ(text, upstream.github_text(repo, ref, f"blas/{name}")) or not credits \
                    or re.search(r"(?i)copyright|licen[cs]e", text):
                raise SystemExit(f"{PERCOLATOR_REPO} at {tag}: src/blas/{name} is no longer the file of LIBLINEAR's "
                                 "blas folder, without a notice, that native.py describes; check LIBLINEAR")
        others = sorted({r for routines in blas_in.values() for r in routines if f"{r}.c" not in LIBLINEAR_BLAS})
        for r in others:
            text = upstream.github_text(PERCOLATOR_REPO, tag, f"src/blas/{r}.c")
            if "System generated locals" not in text or re.search(r"(?i)copyright|licen[cs]e", text):
                raise SystemExit(f"{PERCOLATOR_REPO} at {tag}: src/blas/{r}.c is no longer a translation by f2c "
                                 "without a notice, as native.py describes it")
        for f, routines in blas_in.items():
            theirs = [r for r in routines if f"{r}.c" in LIBLINEAR_BLAS]
            if theirs:
                package = upstream.package(f"LIBLINEAR BLAS routines ({', '.join(theirs)})", "", "BSD-3-Clause",
                                           f"https://github.com/{repo}", [upstream.github_text(repo, ref, path)])
                package.statements.append(blas_credit(tag, theirs))
                packages += common.ship([package], keys[f])
            for r in routines:
                if r in others:
                    package = upstream.package(f"{r} (reference BLAS, C translation)", "", None, NETLIB_BLAS)
                    package.statements.append(blas_credit(tag, [r]))
                    packages += common.ship([package], keys[f])

    crux_in = [f for f, d in binaries if b"PercolatorCrux" in d]
    if crux_in:
        if "adapted from crux/src/c/" not in upstream.github_text(PERCOLATOR_REPO, tag,
                                                                 "src/picked_protein/Database.cpp"):
            raise SystemExit(f"{PERCOLATOR_REPO} at {tag}: src/picked_protein/Database.cpp no longer says it is "
                             "adapted from Crux; check CRUX in native.py")
        repo, commit, path = CRUX
        texts = [upstream.github_text(repo, commit, path), upstream.repo_license_text(tool, "Apache-2.0")]
        packages += common.ship([upstream.package("Crux (picked-protein code)", "", "Apache-2.0",
                                                  f"https://github.com/{repo}", texts)], on(crux_in))

    # Parts of percolator's source tree that its license.txt names but the binaries do not hold.
    for marks, name in ((LIBSVM_MARKS, "libSVM"), (MSTOOLKIT_MARKS, "MSToolkit")):
        holding = [f for f, d in binaries if any(m in d for m in marks)]
        if holding:
            raise SystemExit(f"{and_join(holding)} now hold strings of {name}; list it in native.py")
    if "svm.cpp" not in cmake or "MSToolkit" in cmake:
        raise SystemExit(f"{PERCOLATOR_REPO} at {tag}: src/CMakeLists.txt no longer builds libSVM and MSToolkit as "
                         "native.py describes")

    if unmapped:
        common.warn("these files of the zips are mapped to no package by the rules of native.py; they are listed as "
                    "NOASSERTION: " + ", ".join(unmapped))
    return common.Result(f"the release zips of percolator {tool.version} ({', '.join(a.name for a in tool.assets)})"
                         ", read as data", packages)


def blas_credit(tag, routines):
    """The Statement of the credit that Netlib's terms ask for (NETLIB_CREDIT) of the reference BLAS routines
    {routines}, which percolator's src/blas at {tag} translates to C: their authors, as BLAS_AUTHORS gives them, each
    checked against percolator's file of the routine or, when that names none of them, Netlib's Fortran file."""
    by_authors = {}  # (authors, when) -> routines
    for r in routines:
        if r not in BLAS_AUTHORS:
            raise SystemExit(f"native.py: BLAS_AUTHORS does not name the authors of the reference BLAS routine {r}")
        names, when = BLAS_AUTHORS[r]
        held = upstream.github_text(PERCOLATOR_REPO, tag, f"src/blas/{r}.c").lower()
        if not any(n.lower() in held for n in names):
            held = upstream.decode(upstream.url_bytes(f"{NETLIB_BLAS}{r}.f")).lower()
        missing = [n for n in names if n.lower() not in held]
        if missing:
            raise SystemExit(f"neither src/blas/{r}.c of {PERCOLATOR_REPO} at {tag} nor {NETLIB_BLAS}{r}.f names "
                             f"{and_join(missing)}; check BLAS_AUTHORS in native.py")
        by_authors.setdefault((names, when), []).append(r)
    credits = [(rs, f"{and_join(names)} ({when})") for (names, when), rs in by_authors.items()]
    text = (f"From the reference BLAS ({NETLIB_BLAS}), by {credits[0][1]}." if len(credits) == 1 else
            f"From the reference BLAS ({NETLIB_BLAS}): " + "; ".join(f"{and_join(rs)} by {who}" for rs, who in credits)
            + ".")
    return common.Statement("attribution", NETLIB_CREDIT, text)


def windows_release_boost(tag, exe):
    """(the Boost version, the URL of its source archive) that percolator's own release builds its percolator.exe
    with, when {exe} is byte for byte that file (see PERCOLATOR_WINDOWS_ASSET); else None."""
    url = f"https://github.com/{PERCOLATOR_REPO}/releases/download/{tag}/{PERCOLATOR_WINDOWS_ASSET}"
    try:
        release = io.BytesIO(upstream.url_bytes(url))
    except urllib.error.HTTPError:
        return None
    member = next((m for m in upstream.zip_members(release) if PurePosixPath(m).name == "percolator.exe"), None)
    if member is None or upstream.zip_read(release, member) != exe:
        return None
    workflow = upstream.github_text(PERCOLATOR_REPO, tag, ".github/workflows/triggered_build.yml")
    builder = upstream.github_text(PERCOLATOR_REPO, tag, "admin/builders/nativew64_build.bat")
    urls = upstream.github_text(PERCOLATOR_REPO, tag, PERCOLATOR_URLS)
    base = re.search(r"(?im)^set BOOST_BASE=boost_(\d+)_(\d+)_(\d+)\s*$", urls)
    source = re.search(r"(?im)^set BOOST_URL=(\S+)\s*$", urls)
    if not (base and source and PERCOLATOR_WINDOWS_ASSET in workflow and "nativew64_build.bat" in workflow
            and "%BOOST_BASE%" in builder):
        raise SystemExit(f"{PERCOLATOR_REPO} at {tag}: its Windows build no longer reads as native.py describes it "
                         "(PERCOLATOR_WINDOWS_ASSET, PERCOLATOR_URLS)")
    return ".".join(base.groups()), source.group(1)
