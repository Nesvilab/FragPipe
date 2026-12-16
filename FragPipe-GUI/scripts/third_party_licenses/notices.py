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

"""The NOTICEs this repository keeps for tools (FragPipe-GUI/licenses/<tool>/NOTICE, lib/licenses/<tool>/NOTICE for a
Java library) whose first line names the version of the tool they were checked against, as "GlycoReporter 0.2.3:
third-party data in its jar, glycoreporter-0.2.3.jar". The package build fails while that version is not the one
components.json pins (Licenses.java, NOTICE_HEADER), so after each bump of the tool the NOTICE must be checked against
the new release and its first line changed.

check() does that when the release changes nothing the NOTICE covers. It compares the release zips of the version the
NOTICE names with those of the pinned version, entry by entry, a jar's entries as "<jar name>!<entry>" and the version
in their paths as {version}. NOTICES below gives for each tool the entries that are its own work (own), which may
change, appear or vanish, and the entries the NOTICE describes (third_party), which must be in both releases, byte for
byte the same. Every other entry must be byte for byte the same too: a new or changed one may be third-party work the
NOTICE does not name; one that vanished is only reported. Then it reads the diff of the tool's source between the two
releases' commits, and a line it adds outside tests, .github/ and Markdown that looks like a license, a copyright or
code taken from elsewhere (MARKERS), or a source file it can only show as binary, needs a person as well. Only when
both pass does move() change the NOTICE's first line, and the file names of the old jar or zip in the others, to the
pinned version."""

import codecs
import hashlib
import io
import json
import os
import re
import shutil
import subprocess
import tempfile
import zipfile
from dataclasses import dataclass, field
from pathlib import Path

# The start of a kept NOTICE's first line that names the version it was checked against: a name, the version.
# NOTICE_HEADER of Licenses.java (FragPipe-GUI/buildSrc), which Java matches with lookingAt and ASCII classes; a change
# here belongs there too.
NOTICE_HEADER = re.compile(r"\S+ (\d[^\s:]*):", re.ASCII)
NOTICE_NAME = "NOTICE"

# For each tool with a versioned NOTICE, what its release zips hold, as globs over the entries ("*" within a folder,
# "**" across folders, a jar's entries after "<jar name>!", {version} for the version in a path):
#   own: the tool's own work, which a release may change, add or drop: the classes of its own packages, its build
#     metadata, and LICENSE-ACADEMIC.pdf, the license the tool comes under, which the zips carry from the tool's
#     repository from glyco-reporter 0.3.1, glyco-shepherd 0.3.2 and batmass-io 1.39.1. Kept narrow: a library
#     shaded into the jar has classes in other packages, which then must not change.
#   third_party: what the NOTICE describes, every file and class of it. Each glob must match in both releases, and what
#     it matches must be byte for byte the same in both, even where it is also own.
# Each comment says what of the NOTICE the third_party globs stand for.
NOTICES = {
    # The NOTICE covers Unimod's glycans in the jar. The other data files beside them are not GlycoReporter's own
    # classes, so they must not change either.
    "glyco-reporter": {
        "own": [
            "glycoreporter-{version}.jar!glycoreporter/**.class",
            "glycoreporter-{version}.jar!META-INF/MANIFEST.MF",
            "LICENSE-ACADEMIC.pdf",
        ],
        "third_party": [
            "glycoreporter-{version}.jar!glycoreporter/glyco/unimod_glycans.txt",
        ],
    },
    # The NOTICE covers the classes of Isotope (packages precise and utils), which hold code of ProteomicsLibrary.
    "glyco-shepherd": {
        "own": [
            "glycoshepherd-{version}.jar!glycoshepherd/**.class",
            "glycoshepherd-{version}.jar!META-INF/MANIFEST.MF",
            "LICENSE-ACADEMIC.pdf",
        ],
        "third_party": [
            "glycoshepherd-{version}.jar!precise/**",
            "glycoshepherd-{version}.jar!utils/**",
        ],
    },
    # The NOTICE covers MannWhitneyUTest, a modified copy of Hipparchus's class, and the five tables of Unimod
    # modifications.
    "ptm-shepherd": {
        "own": [
            "ptmshepherd-{version}.jar!edu/umich/andykong/ptmshepherd/**.class",
            "ptmshepherd-{version}.jar!META-INF/MANIFEST.MF",
        ],
        "third_party": [
            "ptmshepherd-{version}.jar!edu/umich/andykong/ptmshepherd/diagnosticmining/MannWhitneyUTest*.class",
            "ptmshepherd-{version}.jar!unimod.txt",
            "ptmshepherd-{version}.jar!edu/umich/andykong/ptmshepherd/peakpicker/unimod.txt",
            "ptmshepherd-{version}.jar!edu/umich/andykong/ptmshepherd/peakpicker/unimod_20221028.txt",
            "ptmshepherd-{version}.jar!edu/umich/andykong/ptmshepherd/peakpicker/common_mods_20251006.txt",
            "ptmshepherd-{version}.jar!edu/umich/andykong/ptmshepherd/peakpicker/reduced_20200812.txt",
        ],
    },
    # The NOTICE covers batmass-io's own code (umich.ms, from MSFTBX, and com.dmtavt), by the copyright lines its files
    # carry, which the source check holds to; MSNumpress's classes; and JAXBCollection and JaxbUtils, based on a gist.
    # The libraries the jar shades (javolution, Guava, JAXB, ...) and the resources of umich/ms (psi-ms.obo among them)
    # are not its own classes, so they must not change. Nor is umich/ms/external, where batmass-io keeps code from
    # elsewhere (MSNumpress, once a port of Apache Cassandra's I/O), so own names the other packages of umich/ms.
    "batmass-io": {
        "own": [
            "batmass-io-{version}.jar!umich/ms/datatypes/**.class",
            "batmass-io-{version}.jar!umich/ms/fileio/**.class",
            "batmass-io-{version}.jar!umich/ms/glyco/**.class",
            "batmass-io-{version}.jar!umich/ms/logging/**.class",
            "batmass-io-{version}.jar!umich/ms/msfiletoolbox/**.class",
            "batmass-io-{version}.jar!umich/ms/util/**.class",
            "batmass-io-{version}.jar!com/dmtavt/batmass/**.class",
            "batmass-io-{version}.jar!com/dmtavt/utils/**.class",
            "batmass-io-{version}.jar!META-INF/MANIFEST.MF",
            "LICENSE-ACADEMIC.pdf",
        ],
        "third_party": [
            "batmass-io-{version}.jar!umich/ms/external/msnumpress/**.class",
            "batmass-io-{version}.jar!umich/ms/util/jaxb/JAXBCollection*.class",
            "batmass-io-{version}.jar!umich/ms/util/jaxb/JaxbUtils*.class",
        ],
    },
    # The NOTICE covers RawFileReader (ThermoFisher.CommonCore.*.dll), its license (RawFileReader-License.doc) and
    # O-Pair's LICENSE. O-Pair's own work is the two projects of its repository, CMD and PTMLocalization; the other
    # assemblies (mzLib, MathNet and the like) and the glycan databases must not change.
    "opair": {
        "own": [
            "CMD.dll",
            "CMD.pdb",
            "CMD.deps.json",
            "CMD.runtimeconfig.json",
            "PTMLocalization.dll",
            "PTMLocalization.pdb",
        ],
        "third_party": [
            "ThermoFisher.CommonCore.*.dll",
            "RawFileReader-License.doc",
            "LICENSE",
        ],
    },
}

# What a line that the source diff adds looks like when it brings a license, a copyright or code from elsewhere.
# "Adapted from" and the like count whatever follows, as code copied into the tool's own packages is own in the zips and
# only this finds it. "Taken from", "borrowed from" and "lifted from" count too, except before the sources within the
# program that GlycoShepherd 0.3.0 names: "taken from the (pre-built) cache", "taken from it", "taken from a library
# entry's fragments", "borrowed from another glycan's library", "borrowed from other library glycans". A line counted
# wrongly costs a person's check of the NOTICE, which every bump cost before.
MARKERS = re.compile(
    r"\bcopyright\b|\(c\)\s*\d{4}|©|\ball rights reserved\b"
    r"|\blicen[cs](e|ed|es|ing)\b|\bunlicense\b|\bspdx\b|\b(a|l)?gpl(v?\d)?\b|\bpublic domain\b"
    r"|\bpermission is hereby granted\b|\bcreative commons\b|\bcc0\b|\bcc[- ]by\b"
    r"|\b(adapted|derived|copied|ported|translated)\s+from\b"
    r"|\b(taken|borrowed|lifted)\s+from\b(?!\s+((the\s+)?(pre-built\s+)?cache|it|them|a\s+library\s+entry"
    r"|(another|other)\s+(library\s+)?glycans?)\b)"
    r"|\bbased on:?\s+(https?://|www\.|\w+(\.\w+)+/)"
    r"|\bbased on (code|an? (answer|snippet|implementation)|the (code|implementation))\b"
    r"|stackoverflow\.com|stackexchange\.com|superuser\.com|gist\.github\.com|pastebin\.com",
    re.IGNORECASE)
# The folders of the source diff whose added lines are not read, besides GitHub's own files and Markdown documents: the
# tests, at the top of the repository or in a folder src, as GlycoShepherd's and PTM-Shepherd's test/ and
# test-resources/, GlycoReporter's src/test/, batmass-io's batmass-io-java/batmass-io/src/test/ and O-Pair's C# project
# PTMLocalizationTest/. Only there: a package test, stattest or latest of the shipped code is read. A C# test project
# ends in Test or Tests after a lower-case letter or a digit, in that case, which no Java package does.
TEST_FOLDER = re.compile(r"(?i:tests?|test[-_]?(resources|data|files)|testdata)|[A-Za-z0-9]*[a-z0-9]Tests?")
# The files whose names say they are source code or text. git shows one as "Binary files ... differ" when it is saved
# as UTF-16, as Visual Studio does at times, or holds a NUL byte; its lines cannot be read, so a person must.
TEXT_SUFFIXES = {
    ".java", ".kt", ".kts", ".scala", ".groovy", ".gradle", ".cs", ".fs", ".vb", ".csproj", ".fsproj", ".vbproj",
    ".sln", ".props", ".targets", ".resx", ".config", ".c", ".cc", ".cpp", ".cxx", ".h", ".hh", ".hpp", ".rs", ".go",
    ".py", ".r", ".js", ".mjs", ".ts", ".sh", ".bat", ".cmd", ".ps1", ".xml", ".xsd", ".json", ".yml", ".yaml",
    ".toml", ".properties", ".ini", ".cfg", ".txt", ".tsv", ".csv", ".obo", ".html", ".htm", ".css", ".rst", ".tex",
}
TEXT_NAMES = {"LICENSE", "LICENCE", "NOTICE", "COPYING", "COPYRIGHT", "AUTHORS"}


class NeedsPerson(Exception):
    """What keeps the NOTICE from being moved without a person: each of {reasons}."""

    def __init__(self, reasons):
        super().__init__("\n".join(reasons))
        self.reasons = list(reasons)


@dataclass
class Notice:
    """A kept NOTICE: its path, its bytes, and the version its first line names (None when it names none)."""
    path: Path
    data: bytes
    version: str


def notice_path(tool):
    """Where the repository keeps the NOTICE of {tool} (common.Tool): its folder of lib/licenses/ for a Java library,
    else of FragPipe-GUI/licenses/ (Licenses.keptFolder)."""
    kept = Path("lib", "licenses") if tool.library else Path("FragPipe-GUI", "licenses")
    return tool.repo_root / kept / tool.name / NOTICE_NAME


def split_bom(data):
    """{data} as (its UTF-8 byte order mark or b"", the text after it)."""
    bom = codecs.BOM_UTF8 if data.startswith(codecs.BOM_UTF8) else b""
    return bom, data[len(bom):].decode("utf-8")


def first_line(text):
    """The first line of {text} as Licenses.firstLine reads it: up to the first line end, without white space around."""
    return re.split(r"\r\n|\r|\n", text, maxsplit=1)[0].strip()


def header_version(line):
    """The version that the first line {line} of a NOTICE names (NOTICE_HEADER), or None."""
    m = NOTICE_HEADER.match(line)
    return m.group(1) if m else None


def read_notice(tool):
    """The kept NOTICE of {tool}, or None when there is none."""
    path = notice_path(tool)
    if not path.is_file():
        return None
    data = path.read_bytes()
    try:
        _, text = split_bom(data)
    except UnicodeDecodeError:
        raise NeedsPerson([f"{rel(tool, path)} is not UTF-8, as the package build reads it"])
    return Notice(path, data, header_version(first_line(text)))


def rel(tool, path):
    """{path} from the top of the repository, with slashes."""
    try:
        return Path(path).relative_to(tool.repo_root).as_posix()
    except ValueError:
        return Path(path).as_posix()


# The version as a token of its own, not part of a longer number or word ("0.2.2" is not in "10.2.2", "0.2.20",
# "0.2.2.1" or "v0.2.2"): after the tool's name in a NOTICE's first line, in a file name, "glycoreporter-0.2.2.jar".
def _token(version):
    return re.compile(rf"(?<![A-Za-z0-9.]){re.escape(version)}(?![A-Za-z0-9]|\.\d)")


# The other lines name the version only in the file name of the jar or zip, as batmass-io's "batmass-io-1.38.4.jar".
def _file_name(version):
    return re.compile(rf"(?<=[-_]){re.escape(version)}(?=\.(?:jar|zip)\b)")


def move(data, old, new):
    """The bytes {data} of a NOTICE whose first line names {old}, with {new} in its place: in the first line wherever
    {old} is a token of its own, in the others in the file names of the jar or zip only. The byte order mark, the line
    ends and every other byte stay. Returns (the bytes, how many file names of the other lines changed)."""
    bom, text = split_bom(data)
    end = re.search(r"\r\n|\r|\n", text)
    cut = end.start() if end else len(text)
    first, rest = _token(old).sub(new, text[:cut]), text[cut:]
    rest, names = _file_name(old).subn(new, rest)
    if header_version(first.strip()) != new:
        raise NeedsPerson([f"its first line would read \"{first.strip()}\", which does not name {new} as the package "
                           f"build reads it"])
    return bom + (first + rest).encode("utf-8"), names


def write_atomically(path, data):
    """Writes {data} to {path} through a file beside it, which then takes its place, with the mode of {path}."""
    fd, tmp = tempfile.mkstemp(dir=path.parent, prefix=f".{path.name}.", suffix=".tmp")
    try:
        with os.fdopen(fd, "wb") as f:
            f.write(data)
            f.flush()
            os.fsync(f.fileno())
        shutil.copymode(path, tmp)
        os.replace(tmp, path)
    except BaseException:
        Path(tmp).unlink(missing_ok=True)
        raise


def glob_regex(pattern):
    """The regular expression of the glob {pattern}: "**" matches across folders and jars, "*" and "?" within one."""
    out, i = "", 0
    while i < len(pattern):
        if pattern.startswith("**/", i):
            out += "(?:.*/)?"
            i += 3
        elif pattern.startswith("**", i):
            out += ".*"
            i += 2
        elif pattern[i] == "*":
            out += "[^/!]*"
            i += 1
        elif pattern[i] == "?":
            out += "[^/!]"
            i += 1
        else:
            out += re.escape(pattern[i])
            i += 1
    return re.compile(out + r"\Z")


def _gh(args):
    """Runs gh with {args}; its error output becomes a NeedsPerson."""
    result = subprocess.run(["gh"] + args, text=True, encoding="utf-8", errors="replace", capture_output=True)
    if result.returncode != 0:
        raise NeedsPerson([f"gh {' '.join(args)} failed: {(result.stderr or result.stdout).strip()}"])
    return result.stdout


# The clone of the source is partial: git downloads the contents of a file when it first reads it, and a commit it lacks
# when asked for it. It does so with gh's credentials, as gh repo clone does for the clone itself; in GitHub Actions git
# has none of its own for another repository than the workflow's.
GH_CREDENTIALS = ["-c", "credential.helper=", "-c", "credential.helper=!gh auth git-credential"]


def _git(args, check=True):
    """Runs git with {args} and gh's credentials; with {check}, its error output becomes a NeedsPerson."""
    result = subprocess.run(["git"] + GH_CREDENTIALS + args, capture_output=True)
    if check and result.returncode != 0:
        raise NeedsPerson([f"git {' '.join(args)} failed: "
                           f"{result.stderr.decode('utf-8', 'replace').strip()}"])
    return result


@dataclass
class Release:
    """A release of the tool in FragPipe-tools: its version, its commit (build-info.json, or components.json for the
    pinned version), and its zips by the name of the pinned asset each stands for: {pinned name: (its name, path)}."""
    version: str
    commit: str
    zips: dict = field(default_factory=dict)


def _sha256(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def fetch(tool, version, work):
    """The release {version} of {tool} (common.Tool): its build-info.json and SHA256SUMS, and its zips, those of the
    pinned assets with {version} in place of the pinned one in their names. A zip is taken from .tools-cache when
    fetchTools left it there, else downloaded with gh; its sha256 must be the one components.json pins (for the pinned
    version) or the one SHA256SUMS of the release gives."""
    store = tool.store.replace("https://github.com/", "").strip("/")
    tag = f"{tool.name}-{version}"
    dest = Path(work) / tag
    dest.mkdir(parents=True, exist_ok=True)
    _gh(["release", "download", tag, "-R", store, "-p", "build-info.json", "-p", "SHA256SUMS", "-D", str(dest),
         "--clobber"])
    reasons = []
    info, sums = {}, {}
    try:
        info = json.loads((dest / "build-info.json").read_text(encoding="utf-8"))
    except (OSError, ValueError) as e:
        reasons.append(f"release {tag} has no readable build-info.json: {e}")
    try:
        for line in (dest / "SHA256SUMS").read_text(encoding="utf-8").splitlines():
            parts = line.split(None, 1)
            if len(parts) == 2:
                sums[parts[1].strip().lstrip("*")] = parts[0].lower()
    except OSError as e:
        reasons.append(f"release {tag} has no readable SHA256SUMS: {e}")
    if info and (info.get("tool"), info.get("version")) != (tool.name, version):
        reasons.append(f"release {tag}'s build-info.json is for {info.get('tool')} {info.get('version')}")
    commit = info.get("commit") or None
    if version == tool.version and tool.commit:
        commit = tool.commit
    release = Release(version, commit)
    for asset in tool.assets:
        if version == tool.version:
            name, sha = asset.name, asset.sha256
        else:
            name = asset.name.replace(tool.version, version)
            sha = sums.get(name)
            if not sha:
                reasons.append(f"release {tag} has no {name} in its SHA256SUMS (the pinned {asset.name} with "
                               f"{version} in its name)")
                continue
        if not sha:
            reasons.append(f"components.json pins no sha256 for {name}")
            continue
        cached = tool.repo_root / ".tools-cache" / sha
        path = cached if cached.is_file() else dest / name
        if not cached.is_file():
            try:
                _gh(["release", "download", tag, "-R", store, "-p", name, "-D", str(dest), "--clobber"])
            except NeedsPerson as e:
                reasons += e.reasons
                continue
        digest = _sha256(path)
        if digest != sha.lower():
            reasons.append(f"{name} of release {tag} has sha256 {digest}, not {sha}")
            continue
        release.zips[asset.name] = (name, path)
    if reasons:
        raise NeedsPerson(reasons)
    return release


def entries(path, version):
    """The files of the zip {path}, by name with {version} written {version} (where it is a token of its own), each
    with its sha256: a jar's files as "<jar name>!<file>"."""
    out = {}
    token = _token(version)

    def key(name):
        return token.sub("{version}", name)

    with zipfile.ZipFile(path) as z:
        for info in z.infolist():
            if info.is_dir():
                continue
            data = z.read(info)
            if info.filename.lower().endswith(".jar"):
                try:
                    with zipfile.ZipFile(io.BytesIO(data)) as jar:
                        for inner in jar.infolist():
                            if not inner.is_dir():
                                out[key(info.filename) + "!" + key(inner.filename)] = \
                                    hashlib.sha256(jar.read(inner)).hexdigest()
                    continue
                except zipfile.BadZipFile:
                    pass
            out[key(info.filename)] = hashlib.sha256(data).hexdigest()
    return out


@dataclass
class Comparison:
    """What compare() found: the entries the NOTICE covers that are the same in both releases, the own entries that
    changed, are new or vanished, the other entries that are the same, those that vanished, and the reasons a person
    must check the NOTICE."""
    covered: list = field(default_factory=list)
    own_changed: list = field(default_factory=list)
    own_new: list = field(default_factory=list)
    own_vanished: list = field(default_factory=list)
    other_same: list = field(default_factory=list)
    vanished: list = field(default_factory=list)
    reasons: list = field(default_factory=list)


def compare(tool, rules, old, new):
    """Compares the zips of the releases {old} and {new} (Release) of {tool} by the {rules} of NOTICES."""
    own = [glob_regex(g) for g in rules["own"]]
    covers = {g: glob_regex(g) for g in rules["third_party"]}
    found = Comparison()
    hit = {g: {"old": 0, "new": 0} for g in covers}
    for pinned, (name, path) in new.zips.items():
        a = entries(old.zips[pinned][1], old.version)
        b = entries(path, new.version)
        label = (lambda e: f"{name}: {e}") if len(new.zips) > 1 else (lambda e: e)
        for e in sorted(set(a) | set(b)):
            covered_by = [g for g, r in covers.items() if r.match(e)]
            for g in covered_by:
                hit[g]["old"] += e in a
                hit[g]["new"] += e in b
            if covered_by:
                if e not in a:
                    found.reasons.append(f"{label(e)}, which the NOTICE covers, is new in {new.version}")
                elif e not in b:
                    found.reasons.append(f"{label(e)}, which the NOTICE covers, is not in {new.version}")
                elif a[e] != b[e]:
                    found.reasons.append(f"{label(e)}, which the NOTICE covers, changed in {new.version}")
                else:
                    found.covered.append(label(e))
            elif any(r.match(e) for r in own):
                if e not in a:
                    found.own_new.append(label(e))
                elif e not in b:
                    found.own_vanished.append(label(e))
                elif a[e] != b[e]:
                    found.own_changed.append(label(e))
            elif e not in a:
                found.reasons.append(f"{label(e)} is new in {new.version}, and is not {tool.name}'s own work: check "
                                     f"whether the NOTICE must name it")
            elif e not in b:
                found.vanished.append(label(e))
            elif a[e] != b[e]:
                found.reasons.append(f"{label(e)} changed in {new.version}, and is not {tool.name}'s own work: check "
                                     f"whether the NOTICE must say so")
            else:
                found.other_same.append(label(e))
    for g, n in hit.items():
        for side, version in (("old", old.version), ("new", new.version)):
            if not n[side]:
                found.reasons.append(f"the third_party glob {g} of NOTICES matches nothing in {tool.name} {version}: "
                                     f"change NOTICES (FragPipe-GUI/scripts/third_party_licenses/notices.py) to what "
                                     f"the NOTICE covers")
    return found


def _path_skipped(path):
    """Whether the added lines of the file {path} of the source diff are not read: tests (TEST_FOLDER at the top or in
    a folder src), .github/, Markdown."""
    parts = path.split("/")
    folders = parts[:-1]
    return (parts[0] == ".github" or path.lower().endswith(".md")
            or any(TEST_FOLDER.fullmatch(p) and (i == 0 or folders[i - 1].lower() == "src")
                   for i, p in enumerate(folders)))


def _unquote(path):
    """A path as git diff writes it: quoted, with escapes, when it holds unusual characters."""
    if path.startswith('"') and path.endswith('"'):
        raw = path[1:-1].encode("latin-1", "backslashreplace").decode("unicode_escape")
        return raw.encode("latin-1", "replace").decode("utf-8", "replace")
    return path


def added_markers(diff):
    """The lines that the unified diff {diff} (git diff -U0) adds and MARKERS matches, outside the paths _path_skipped
    leaves out: (path, line number in the new file, marker, line)."""
    out = []
    lines = diff.split("\n")
    path, i = None, 0
    while i < len(lines):
        line = lines[i]
        i += 1
        if line.startswith("diff --git "):
            path = None
        elif line.startswith("+++ ") and path is None:
            target = line[4:].rstrip("\t")
            path = "" if target == "/dev/null" else _unquote(target)[2:] if _unquote(target).startswith("b/") \
                else _unquote(target)
        elif line.startswith("@@ "):
            m = re.match(r"@@ -\d+(?:,(\d+))? \+(\d+)(?:,(\d+))? @@", line)
            if not m:
                continue
            removed = int(m.group(1)) if m.group(1) is not None else 1
            number = int(m.group(2))
            added = int(m.group(3)) if m.group(3) is not None else 1
            while (removed > 0 or added > 0) and i < len(lines):
                body = lines[i]
                i += 1
                if body.startswith("\\"):
                    continue
                if body.startswith("-"):
                    removed -= 1
                elif body.startswith("+"):
                    added -= 1
                    text = body[1:]
                    if path and not _path_skipped(path):
                        hit = MARKERS.search(text)
                        if hit:  # to the end of its last word, as "derived from the RepoRT"
                            end = hit.end() + re.match(r"[^\s,;:)\]]*", text[hit.end():]).end()
                            out.append((path, number, text[hit.start():end], text.strip()))
                    number += 1
                else:  # a context line, which -U0 does not write
                    removed -= 1
                    added -= 1
                    number += 1
    return out


def binary_texts(diff):
    """The files that the unified diff {diff} adds or changes as "Binary files ... differ" although their names say they
    are source code or text (TEXT_SUFFIXES, TEXT_NAMES), outside the paths _path_skipped leaves out."""
    out = []
    for line in diff.split("\n"):
        m = re.fullmatch(r"Binary files (.+) and (.+) differ", line.rstrip("\r"))
        if not m or m.group(2) == "/dev/null":  # deleted
            continue
        target = _unquote(m.group(2))
        path = target[2:] if target.startswith("b/") else target
        name = path.rsplit("/", 1)[-1]
        if not _path_skipped(path) and (Path(name).suffix.lower() in TEXT_SUFFIXES
                                        or name.split(".")[0].upper() in TEXT_NAMES):
            out.append(path)
    return out


def source_check(tool, old, new, work):
    """The reasons a person must read the diff of the tool's source from the commit of release {old} to that of {new}:
    a line it adds that MARKERS matches, a source or text file it shows as binary, or a diff that cannot be read.
    Returns (the reasons, the commits compared)."""
    if not tool.github_repo:
        return [f"{tool.name}'s source {tool.source_url} is not a GitHub repository, so its diff cannot be read"], None
    reasons = [f"{tool.name} {r.version} names no commit of its source, so the diff cannot be read"
               for r in (old, new) if not r.commit]
    if reasons:
        return reasons, None
    dest = Path(work) / "src"
    try:
        if not dest.exists():
            _gh(["repo", "clone", tool.github_repo, str(dest), "--", "--filter=blob:none", "--no-checkout",
                 "--quiet"])
        for r in (old, new):
            if _git(["-C", str(dest), "cat-file", "-e", f"{r.commit}^{{commit}}"], check=False).returncode != 0:
                _git(["-C", str(dest), "fetch", "--quiet", "--filter=blob:none", "origin", r.commit], check=False)
            if _git(["-C", str(dest), "cat-file", "-e", f"{r.commit}^{{commit}}"], check=False).returncode != 0:
                reasons.append(f"{tool.github_repo} has no commit {r.commit}, that of {tool.name} {r.version}")
        if reasons:
            return reasons, None
        # Without rename or copy detection (which a user's diff.renames may turn on), so that a file moved, from a test
        # folder or another, shows each of its lines as added, its license header and copyright lines among them.
        diff = _git(["-C", str(dest), "-c", "core.quotepath=false", "diff", "-U0", "--no-renames", "--no-color",
                     "--no-ext-diff", "--no-textconv", old.commit, new.commit]).stdout.decode("utf-8", "replace")
    except NeedsPerson as e:
        return e.reasons, None
    span = f"{tool.github_repo} {old.commit[:9]}..{new.commit[:9]}"
    for path, number, marker, text in added_markers(diff):
        shown = text if len(text) <= 160 else text[:157] + "..."
        reasons.append(f"{path}:{number} of {tool.github_repo} at {new.commit[:9]} adds \"{marker}\" ({shown}): "
                       f"check whether it brings third-party work the NOTICE must name")
    for path in binary_texts(diff):
        reasons.append(f"{path} of {tool.github_repo} at {new.commit[:9]} is new or changed, and git shows it as "
                       f"binary (UTF-16 or a NUL byte), so its lines cannot be read: check whether it brings "
                       f"third-party work the NOTICE must name")
    return reasons, span


def plural(n, one, many=None):
    """{n} with {one}, or with {many} (default {one}s) when {n} is not 1."""
    return f"{n} {one if n == 1 else (many or one + 's')}"


def check(tool, old_version, new_version, work, log=print):
    """Checks that release {new_version} of {tool} changes nothing the NOTICE covers since {old_version}, logging what
    it compares: raises NeedsPerson with every reason it finds, else returns the evidence, what it compared in one
    sentence, for the pull request and the commit."""
    rules = NOTICES.get(tool.name)
    if rules is None:
        raise NeedsPerson([f"NOTICES (FragPipe-GUI/scripts/third_party_licenses/notices.py) has no rules for "
                           f"{tool.name}: check its NOTICE against {new_version} by hand, or add them"])
    reasons = []
    releases = {}
    for version in (old_version, new_version):
        try:
            releases[version] = fetch(tool, version, work)
        except NeedsPerson as e:
            reasons += e.reasons
    if reasons:
        raise NeedsPerson(reasons)
    old, new = releases[old_version], releases[new_version]
    log(f"  compared {', '.join(n for n, _ in old.zips.values())} with {', '.join(n for n, _ in new.zips.values())}")
    found = compare(tool, rules, old, new)
    reasons += found.reasons
    source_reasons, span = source_check(tool, old, new, work)
    reasons += source_reasons
    details = [f"entries the NOTICE covers, the same in both: {len(found.covered)}"]
    details += [f"    {e}" for e in found.covered]
    details += [f"other entries that are not {tool.name}'s own work, the same in both: {len(found.other_same)}",
                f"own entries changed: {len(found.own_changed)}, new: {len(found.own_new)}, "
                f"vanished: {len(found.own_vanished)}",
                f"other entries that vanished: {len(found.vanished)}"]
    details += [f"    {e}" for e in found.vanished]
    if span:
        details.append(f"source diff {span}: "
                       + ("adds no license or copyright line" if not source_reasons
                          else f"{plural(len(source_reasons), 'line')} to check"))
    for d in details:
        log(f"  {d}")
    if reasons:
        raise NeedsPerson(reasons)
    one = len(found.other_same) == 1
    others = (f"; the {plural(len(found.other_same), 'other entry', 'other entries')} that "
              f"{'is' if one else 'are'} not {tool.name}'s own work {'is' if one else 'are'} too"
              if found.other_same else "")
    vanished = (f"; {plural(len(found.vanished), 'other entry', 'other entries')} vanished: "
                + ", ".join(f"`{e}`" for e in found.vanished) if found.vanished else "")
    return (f"the {plural(len(found.covered), 'entry', 'entries')} of its release zips that the NOTICE covers "
            f"{'is' if len(found.covered) == 1 else 'are'} byte for byte as in {old_version}{others}; of "
            f"{tool.name}'s own entries, {len(found.own_changed)} changed, {len(found.own_new)} are new and "
            f"{len(found.own_vanished)} vanished{vanished}; the source diff from {old.commit[:9]} to {new.commit[:9]} "
            f"adds no license or copyright line.")
