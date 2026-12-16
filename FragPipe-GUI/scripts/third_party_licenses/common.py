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

"""What every kind of tool shares: the tool as components.json pins it, its release zips, its repository at the
pinned commit, and the file this script writes."""

import contextlib
import difflib
import hashlib
import importlib
import os
import re
import shutil
import stat
import subprocess
import sys
import tempfile
import textwrap
import zipfile
from dataclasses import dataclass, field
from pathlib import Path

OUTPUT_NAME = "THIRD-PARTY-LICENSES.txt"
# The width the statements of the lists are wrapped at.
WIDTH = 116
SCRIPT = "FragPipe-GUI/scripts/third-party-licenses.py"
PLATFORMS = ("windows", "linux")
PLATFORM_NAMES = {"windows": "Windows", "linux": "Linux"}


def header_line(name, version):
    """The first line of a tool's file; writeLicenses<Platform> (Licenses.java) reads it back."""
    return f"Third-party licenses of {name} {version}"


@dataclass(frozen=True)
class Asset:
    """A release zip of the tool: its file name, sha256, the edition it belongs to (None when the tool has none) and
    its platform key (any, windows or linux)."""
    name: str
    sha256: str
    edition: str
    platform: str


@dataclass
class Tool:
    name: str
    version: str
    license: str
    source_url: str
    commit: str
    store: str
    assets: list
    repo_root: Path
    library: bool = False

    @staticmethod
    def of(manifest, name, repo_root):
        entry = next((c for c in manifest["components"] if c["name"] == name), None)
        if entry is None:
            raise SystemExit(f"components.json has no {name}")
        assets = []
        if "assets" in entry:
            assets += [Asset(a["name"], a.get("sha256"), None, key) for key, a in entry["assets"].items()]
        for edition, spec in entry.get("editions", {}).items():
            assets += [Asset(a["name"], a.get("sha256"), edition, key) for key, a in spec.get("assets", {}).items()]
        source = entry.get("source", {})
        return Tool(name, entry["version"], entry.get("license"), source.get("url"), source.get("commit"),
                    manifest["store"], assets, Path(repo_root), entry.get("category") == "library")

    def keys(self):
        """The packages of FragPipe that hold the tool, as (platform, edition): windows or linux, and the edition of
        the release zip (None when the tool has none). A zip for any platform is in both packages."""
        out = set()
        for asset in self.assets:
            out |= self.keys_of(asset)
        return sorted(out, key=lambda k: (k[0], k[1] or ""))

    def keys_of(self, asset):
        """The packages of FragPipe that hold the release zip {asset}."""
        platforms = PLATFORMS if asset.platform == "any" else (asset.platform,)
        return {(p, asset.edition) for p in platforms}

    def on(self, platforms=None, editions=None):
        """The packages of the tool on {platforms} and of {editions} (all when None), for Package.shipped."""
        return frozenset(k for k in self.keys() if (platforms is None or k[0] in platforms)
                         and (editions is None or k[1] in editions))

    def keys_of_member(self, member):
        """The packages that hold "zip name/member", as rust.release_programs and the like name a file of a zip."""
        asset = next(a for a in self.assets if member.startswith(a.name + "/"))
        return self.keys_of(asset)

    @property
    def github_repo(self):
        """owner/name of the tool's source repository on GitHub, or None."""
        prefix = "https://github.com/"
        if not self.source_url or not self.source_url.startswith(prefix):
            return None
        return self.source_url[len(prefix):].strip("/")

    def zip(self, asset, work):
        """The release zip of {asset}: from .tools-cache when fetchTools left it there, else downloaded with gh into
        {work}. Its sha256 is checked either way."""
        cached = self.repo_root / ".tools-cache" / asset.sha256
        if cached.is_file():
            return cached
        dest = Path(work) / "assets"
        dest.mkdir(parents=True, exist_ok=True)
        store = self.store.replace("https://github.com/", "")
        run(["gh", "release", "download", f"{self.name}-{self.version}", "-R", store, "-p", asset.name,
             "-D", str(dest), "--clobber"])
        path = dest / asset.name
        digest = hashlib.sha256(path.read_bytes()).hexdigest()
        if digest != asset.sha256:
            raise SystemExit(f"{asset.name}: sha256 {digest}, but components.json pins {asset.sha256}")
        return path

    def checkout(self, work):
        """The tool's repository at its pinned commit (the default branch when none is pinned), cloned into {work}."""
        if not self.github_repo:
            raise SystemExit(f"{self.name}: source {self.source_url} is not a GitHub repository")
        dest = Path(work) / "src"
        if not dest.exists():
            run(["gh", "repo", "clone", self.github_repo, str(dest), "--", "--quiet"])
            if self.commit:
                run(["git", "-C", str(dest), "checkout", "--quiet", self.commit])
        return dest


@dataclass
class Package:
    """A bundled package: {license} is an SPDX expression where one is known, else the name its metadata gives;
    {texts} are its license files, verbatim (empty when it publishes none); {source} is where the source code of this
    version is, when the kind module knows better than {source_of} would tell; {library_file} marks a runtime library
    shipped as a file of its own (a DLL beside the programs), which a linking exception does not spare from the source
    offer (needs_source); {shipped} are the packages of FragPipe that hold it (Tool.keys), None for all of them;
    {statements} are the Statements its license or agreement requires whoever distributes it to make, printed under
    "Statements their licenses require". A list prints nothing else about a package but its row, its source and its
    texts."""
    name: str
    version: str
    license: str
    url: str = ""
    texts: list = field(default_factory=list)
    source: str = ""
    library_file: bool = False
    shipped: frozenset = None
    statements: list = field(default_factory=list)


def ship(packages, shipped):
    """{packages}, each marked as held by the packages of FragPipe {shipped} (see Package.shipped)."""
    for p in packages:
        p.shipped = frozenset(shipped)
    return packages


# The kinds of Statement a list makes: each a duty that a license or agreement puts on whoever distributes the work,
# beyond giving its copyright lines and license texts, with the clauses that put it. A list says nothing else, so a
# statement of another kind fails (Statement), and no note comes back through the statements.
STATEMENT_KINDS = {
    "attribution": "the credit to the author, title or source of the work that its license asks every copy to give: "
                   "CC BY and CC BY-SA (2.0 to 3.0: 4(b), BY-SA 3.0: 4(c); 4.0: 3(a)), an acknowledgment a notice "
                   "asks for (ColorBrewer's), Netlib's terms of the reference BLAS (\"proper credit\")",
    "modified": "the marking of a copy as changed from the original, which its license asks a changed copy to carry: "
                "Apache-2.0 4(b), the ACM Software Copyright and License Agreement (a) and (d)",
    "notice": "a copyright line that the license asks every copy to carry and that no text of the list gives: the GPL "
              "(GPL-3.0 4, which 6 applies to object code), the MIT, BSD and Apache-2.0 4(c) notices",
    "restriction": "a term that the license asks whoever distributes the work to impose on those who receive it: "
                   "RawFileReader's license 3.3, Adobe's Color Profile Bundling Agreement",
    "license": "where the license is that comes with the work, when the list does not give its text: a license or "
               "EULA that is a document, the license files of a folder",
}


@dataclass(frozen=True)
class Statement:
    """What a list says because a license or agreement requires it: {kind} is one of STATEMENT_KINDS; {clause} names
    the license or agreement and its clause that require it, such as "CC-BY-SA-3.0 4(c)", for whoever reads this
    script (the list does not print it); {text} is what the list prints."""
    kind: str
    clause: str
    text: str

    def __post_init__(self):
        if self.kind not in STATEMENT_KINDS:
            raise TypeError(f"a statement is one of {', '.join(STATEMENT_KINDS)}, not {self.kind!r}: {self.text!r}")
        if not isinstance(self.clause, str) or not self.clause.strip():
            raise TypeError(f"a statement names the license clause that requires it: {self.text!r}")
        if not isinstance(self.text, str) or not self.text.strip():
            raise TypeError(f"a statement must be a sentence, not {self.text!r}")


# The clause of each Creative Commons license that asks for the credit (and, from 3.0, the marking of an adaptation).
CC_ATTRIBUTION = {"CC-BY-2.0": "4(b)", "CC-BY-2.5": "4(b)", "CC-BY-3.0": "4(b)", "CC-BY-4.0": "3(a)",
                  "CC-BY-SA-3.0": "4(c)", "CC-BY-SA-4.0": "3(a)"}


def attribution(license, text):
    """The Statement of the credit that the Creative Commons license {license} (an SPDX id) asks for, saying {text}."""
    if license not in CC_ATTRIBUTION:
        raise SystemExit(f"{license} is not a Creative Commons license of CC_ATTRIBUTION, for the credit {text!r}")
    return Statement("attribution", f"{license} {CC_ATTRIBUTION[license]}", text)


@dataclass(frozen=True)
class Required:
    """The Statement {statement} that a license or agreement requires of whoever distributes {subject}, something of
    the tool that no package of the list stands for (the tool itself, or a folder of its zip that comes under license
    files of its own), printed under "Statements their licenses require" in the lists of the packages of FragPipe
    {shipped} (see Package.shipped; None for all of them)."""
    subject: str
    statement: Statement
    shipped: frozenset = None

    def __post_init__(self):
        if not isinstance(self.statement, Statement):
            raise TypeError(f"{self.subject}: Required takes a Statement, not {self.statement!r}")


def warn(message):
    """Tells whoever runs this script {message}, on stderr: what it found that the list does not show, such as a file
    no rule maps. The list itself prints no notes."""
    print(f"warning: {message}", file=sys.stderr)


# Licenses that let whoever distributes a binary do so only when they make its source code available: by SPDX id, or
# by the words POMs and other metadata give them, as a package's license here is what its metadata names when it gives
# no SPDX id. SOURCE_LICENSE of LicenseTexts.java (FragPipe-GUI/buildSrc) names the same licenses, by SPDX id only, as
# the build reads SPDX expressions alone; a change here belongs there too.
COPYLEFT = re.compile(r"(?i)\b(CDDL|EPL|L?GPL|MPL|Eclipse Public|(Lesser |Library )?General Public|Mozilla Public)")
# Exceptions that let a program linked with the compiled library be distributed without restriction coming from the
# library (the GCC Runtime Library Exception, and the older exception of glibc's and libgcc's files): a term WITH one
# of them asks for no source code. LINKING_EXCEPTION of LicenseTexts.java names the same exceptions.
# Every kind module is held to this alike, as source_block decides from the license alone: a package under such a term
# that is linked into a program gets no source line, whatever its {source} says. So glibc's start files and
# libc_nonshared.a, which Zig links into the Rust programs (rust.zig_glibc, LGPL-2.1-or-later WITH
# GCC-exception-2.0-note: "unlimited permission to link the compiled version of this file with other programs, and to
# distribute those programs without any restriction coming from the use of this file"), need no source offer, nor do
# libstdc++ and libgcc linked statically (WITH GCC-exception-3.1, in archive.py, go.py and jar.py). Only a runtime
# library shipped as a file of its own (Package.library_file: philosopher's libgcc_s_dw2-1.dll) gets one, as the
# exceptions cover the library combined into a program, not the library by itself.
LINKING_EXCEPTION = re.compile(r"\s+WITH\s+GCC-exception-(2\.0|2\.0-note|3\.1)\s*$")
MAVEN_MODULE = re.compile(r"^[\w.\-]+:[\w.\-]+$")


def split_outside_parentheses(expression, operator):
    """The terms that {operator} (OR or AND) joins outside parentheses in {expression}."""
    depth, current, terms = 0, "", []
    for token in re.split(rf"(\(|\)|\s+{operator}\s+)", expression):
        if token == "(":
            depth += 1
        elif token == ")":
            depth -= 1
        elif depth == 0 and token.strip() == operator:
            terms.append(current)
            current = ""
            continue
        current += token
    return terms + [current]


def license_choices(expression):
    """The terms that the ORs outside parentheses join in {expression}."""
    return split_outside_parentheses(expression, "OR")


def needs_source(license, linked=True):
    """Whether every choice {license} gives includes a CDDL, EPL, GPL, LGPL or MPL license, as FragPipe's build decides
    for its own Java libraries. A term in parentheses counts only when every choice it gives does; a term WITH a GCC
    linking exception does not count. LicenseTexts.needsSourceOffer (FragPipe-GUI/buildSrc) is the build's rule; a
    change to one belongs in the other. This one differs in that it matches license names as well as ids, in any case
    (see COPYLEFT), takes AND and OR in capitals only, and takes the exception only after WITH at the end of a term,
    where SPDX puts it. With {linked} false, for a runtime library shipped as a file of its own, the exception does not
    count either: it covers the library's code combined into a program, not the library distributed by itself."""
    if not license:
        return False
    for choice in license_choices(license):
        terms = [term.strip() for term in split_outside_parentheses(choice, "AND")]
        if not any(needs_source(term[1:-1], linked) if term.startswith("(") and term.endswith(")")
                   else COPYLEFT.search(term) and not (linked and LINKING_EXCEPTION.search(term)) for term in terms):
            return False
    return True


def source_of(package):
    """Where the source code of {package} at its version is: its {source}; the sources jar of a Maven module in Maven
    Central; else its URL. A package with none of these stops the run."""
    if package.source:
        return package.source
    if MAVEN_MODULE.match(package.name) and package.version:
        group, artifact = package.name.split(":")
        return (f"https://repo1.maven.org/maven2/{group.replace('.', '/')}/{artifact}/{package.version}/"
                f"{artifact}-{package.version}-sources.jar")
    if not package.url:
        raise SystemExit(f"{package.name} {package.version}: its license asks for its source code, and no source or URL "
                         f"of it is known; say where it is")
    return package.url


def source_block(packages):
    """The lines that name where the source code is of the packages whose licenses ask for it."""
    offers = [p for p in packages if needs_source(p.license, linked=not p.library_file)]
    if not offers:
        return []
    lines = ["", "Source code of the packages under CDDL, EPL, GPL, LGPL or MPL only"]
    for p in offers:
        lines.append(f"  {p.name} {p.version}".rstrip() + f": {source_of(p)}")
    return lines


STATEMENTS = "Statements their licenses require"


def statement_block(packages, required=()):
    """The lines that make the statements of {packages} (Package.statements) and the {required} statements (Required),
    each wrapped at WIDTH. Fails on anything but a Statement, so that the lists hold no free notes."""
    said = [(f"{p.name} {p.version}".rstrip(), s) for p in packages for s in p.statements]
    said += [(r.subject, r.statement) for r in required]
    if not said:
        return []
    lines = ["", STATEMENTS]
    for subject, statement in said:
        if not isinstance(statement, Statement):
            raise SystemExit(f"{subject}: a statement must be a Statement of a kind of STATEMENT_KINDS, not "
                             f"{statement!r}")
        lines += textwrap.wrap(f"{subject}: {' '.join(statement.text.split())}", WIDTH, initial_indent="  ",
                               subsequent_indent="    ", break_long_words=False, break_on_hyphens=False)
    return lines


@dataclass
class Result:
    """What a kind module found: {source} says what the list was made from (for whoever runs this script; the list does
    not print it), {packages} what it holds, {required} the statements of Required. A list holds no free notes: what a
    license requires to be said about a package is one of its statements (Package.statements), where its source code is
    its {source}."""
    source: str
    packages: list
    required: list = field(default_factory=list)
    files: dict = field(default_factory=dict)  # the license files of the release zips (shipped_files)
    files_heading: str = ""  # the heading of the list's section of those files, if not "License files in X's folder"

    def __post_init__(self):
        if any(not isinstance(r, Required) for r in self.required):
            raise TypeError("Result.required takes Required statements only; a list prints no free notes")


def kind_module(kind):
    return importlib.import_module(f"third_party_licenses.{kind}")


def _clear_read_only(function, path, _exc_info):
    """Retries a removal that failed on a read-only file, as git's object files are on Windows."""
    os.chmod(path, stat.S_IWRITE)
    function(path)


@contextlib.contextmanager
def workspace(name):
    path = Path(tempfile.mkdtemp(prefix=f"third-party-{name}-"))
    try:
        yield path
    finally:
        try:
            shutil.rmtree(path, onerror=_clear_read_only)
        except OSError as e:
            print(f"could not delete {path}: {e}")


def run(cmd, cwd=None, capture=False):
    result = subprocess.run(cmd, cwd=cwd, check=True, text=True, encoding="utf-8",
                            stdout=subprocess.PIPE if capture else None)
    return result.stdout if capture else None


TRAILING_BLANKS = re.compile(r"[^\S\f]+$")  # white space at the end of a line, but for a form feed


def normalized(text):
    """{text} with LF line ends and no trailing blanks, as texts are compared and written. A form feed (the page break
    of the GNU licenses' texts) is kept."""
    lines = [TRAILING_BLANKS.sub("", line) for line in text.replace("\r\n", "\n").replace("\r", "\n").split("\n")]
    return "\n".join(lines).strip("\n")


# The line of a list that names the standard license texts it gives by reference, not in full: those of the
# repository's license-texts/, which every package holds at its top. MasterLicense (FragPipe-GUI/buildSrc) reads it
# back (ThirdPartyLists.STANDARD_TEXTS) and puts these texts in the package; a change here belongs there too.
STANDARD_TEXTS = "Standard license texts, in license-texts/ at the top of FragPipe: "

_COPYRIGHT = re.compile(r"(?i)^\W*(portions\s+)?(copyright\b|\(c\)|©)")
_RIGHTS_RESERVED = re.compile(r"(?i)^\W*all rights reserved\W*$")
_MARKED = re.compile(r"(?i)^\W*(portions\s+)?copyright\s*(\(c\)|©)|^\W*(\(c\)|©)\s*\d")
_NAMED = re.compile(r"^\W*(Portions\s+)?(Copyright|COPYRIGHT)\s+(by\s+)?[A-Z]")
_CLAUSE = re.compile(r"(?i)\b(licen[cs]e\w*|notices?|permission|shall|must|holders?|owners?|laws?|above|and)\b")
_TEMPLATE = re.compile(r"(?i)[\[{<]\s*(yyyy|year)|\byyyy\b|\byear\s+name\b|name of (the )?(author|copyright owner)")
_APACHE_URL = re.compile(r"(?i)^\s*https?://www\.apache\.org/licenses/(license-2\.0(\.txt)?)?\s*$")
_SPDX = re.compile(r"(?i)^\W*spdx-license-identifier")
# What copies of a license word differently and that sets no terms, in words (see _words): the address of the FSF,
# which the GNU licenses give in three versions; the templates of copyright lines in their appendices; the last
# paragraph of the GPL-2.0's appendix, which SPDX's text leaves out; the address of the GCC Runtime Library
# Exception's page, which copies leave out; the sentence that newer copies of the Creative Commons licenses add to
# the notice after their terms, and the addresses of the considerations before them, which SPDX's texts leave out;
# and the Lesser or Library of the LGPL's name, which the GPL-2.0 gives in either.
_NOISE = re.compile(
    r"\b(675 mass ave(nue)? cambridge ma 02139|59 temple place( suite 330)? boston ma 02111 1307"
    r"|51 franklin st(reet)? fifth floor boston ma 02110 13(01|35))( usa)?\b"
    r"|\bcopyright( c)? (yyyy|year)( name of (the )?(author|copyright owner)| copyright holders?| owner)?\b"
    r"|\bthis general public license does not permit incorporating your program into proprietary programs\b.*?"
    r"\binstead of this license\b"
    r"|\bgeneral information http www gnu org licenses gcc exception html\b"
    r"|\bthe text of the creative commons public licenses is dedicated to the public domain under the cc0 public"
    r" domain dedication\b"
    r"|\bwiki creativecommons org considerations for (licensors|licensees)\b"
    r"|\b(lesser|library)(?= general public license\b)")
_NOT_TITLE = re.compile(r"(?i)[,:;]|\b(except|exception|unless|but|follow\w*|portions?|parts?|files?|under)\b")
_END_OF_TERMS = ("end", "of", "terms", "and", "conditions")
# The comment markers that a copyright line taken from a source file starts or ends with ("/*", " * ", "//", "#").
_COMMENT = re.compile(r"^\s*(/\*+!?|\*+|//+!?|#+|--+|;+|%+)\s*|\s*\*+/\s*$")
# What sets copies of one copyright line apart that does not tell holders apart: the address in angle brackets or a
# URL after the holder (the FSF's in its three forms, Michael Stutz's e-mail).
_ADDRESS = re.compile(r"<[^>]*>|\b(https?://|www\.)\S+")
# The licenses whose texts in license-texts/ hold the copyright line of the license document itself, not of the work
# under it: the GNU licenses and the GCC Runtime Library Exception (the FSF's), the Design Science License (Michael
# Stutz's) and the WTFPL (Sam Hocevar's); by id without -only or -or-later. A copy of one of these lines is never a
# package's copyright line. The copyright lines of the other texts, such as those of LicenseRef-MinGW-w64-runtime,
# X11-swapped, xpp, Unicode-3.0 and BSD-3-Clause-Sun, are those of the software they come from, and are kept.
DOCUMENT_COPYRIGHT = ("GPL-2.0", "GPL-3.0", "LGPL-2.1", "LGPL-3.0", "GCC-exception-3.1",
                      "LicenseRef-Design-Science-License", "WTFPL")


def copyright_line(line):
    """Whether {line} is a copyright line ("Copyright (c) 2020 X", "(c) 2020 X", "Copyright The X Authors", "All
    rights reserved."), not a clause of a license that starts with the word, as "(c) You must retain" or "copyright
    license to reproduce"."""
    if _RIGHTS_RESERVED.match(line):
        return True
    if not _COPYRIGHT.match(line):
        return False
    return bool(re.search(r"\d{4}", line) or _MARKED.match(line) or _NAMED.match(line)
                and not _CLAUSE.search(line.split(None, 1)[-1]))


def _words(text):
    # ^L stands for the form feed of the GNU licenses in some copies
    text = text.replace("^L", " ").lower().replace("https://", "http://")
    text = text.replace("gnu.org/philosophy/why-not", "gnu.org/licenses/why-not")
    return re.sub(r"[^a-z0-9]+", " ", text).split()


def uncommented(line):
    """The copyright line {line} without white space and the comment markers it starts or ends with in a source file."""
    return _COMMENT.sub("", line).strip()


def _rights_key(line):
    """The words of the copyright line {line} that copies of it share: without its (C) or ©, its address or URL, the
    FSF's postal address (see _NOISE) and punctuation, so that a copy's "Copyright (C) 1989, 1991 Free Software
    Foundation, Inc.," and "Copyright (C) 2007 Free Software Foundation, Inc. <http://fsf.org/>" have the key of
    the lines of license-texts/GPL-2.0.txt and GPL-3.0.txt."""
    words = " ".join(w for w in _words(_ADDRESS.sub(" ", line)) if w != "c")
    return tuple(_NOISE.sub(" ", words).split())


def base_id(license_id):
    """{license_id} without -only, -or-later or + at its end: the id of license-texts/ that holds its text."""
    return re.sub(r"(-only|-or-later|\+)$", "", license_id)


def text_id(license_id, standard):
    """The id of the text of license-texts/ ({standard}, by id) that {license_id} takes, or None."""
    if license_id in standard:
        return license_id
    return next((i for i in standard if base_id(i) == base_id(license_id)), None)


def group_id(license_id):
    """{license_id} as a list names a group of packages under a standard text: as it is, but an id ending in + (the
    deprecated GPL-2.0+) as the -or-later id."""
    return license_id[:-1] + "-or-later" if license_id.endswith("+") else license_id


def group_ids(standard_id, license):
    """The ids that name the group of the packages under the standard text {standard_id} for a package under
    {license}: the ids of {license} that take that text, such as GPL-2.0-or-later for the text of GPL-2.0, so that a
    package is not listed under the -only id that the bare GPL-2.0 stands for; else {standard_id} itself, as for a
    package whose license names no version of it (a part's text, or a license given by its name)."""
    own = [group_id(i) for i in _spdx_ids(license) if base_id(i) == base_id(standard_id)]
    return list(dict.fromkeys(own)) or [standard_id]


def document_rights(repo_root):
    """The copyright lines of the license documents themselves (see DOCUMENT_COPYRIGHT), as _rights_key gives them."""
    keys = set()
    for f in Path(repo_root, "license-texts").glob("*.txt"):
        if base_id(f.stem) in DOCUMENT_COPYRIGHT:
            keys |= {_rights_key(line) for line in f.read_text(encoding="utf-8").split("\n")
                     if copyright_line(line) and re.search(r"\d{4}", line) and not _TEMPLATE.search(line)}
    return keys


def _title(line):
    """Whether {line} is a title, such as "The MIT License (MIT)": a few words, one of them license."""
    return len(_words(line)) <= 6 and re.search(r"(?i)licen[cs]e", line) and not _NOT_TITLE.search(line)


def _line_words(text, started=False):
    """The words of each line of {text} that a standard text of it shares: none of copyright and SPDX lines, of the
    title lines it starts with (unless {started}: it is the rest of a text after words) and of headings (in capitals,
    after a blank line: not the end of a wrapped line, as "LICENSE (CDDL)" of CDDL 1.1's notice pursuant to its section
    9), and none of what copies of a license word differently and that sets no terms (see _NOISE), nor the numbers and
    letters of list items (see _NUMBERING)."""
    per_line, after_blank = [], True
    for line in text.split("\n"):
        heading = after_blank and line.strip().isupper()
        after_blank = not line.replace("^L", "").strip()  # a page break, as some copies give it, is blank too
        if copyright_line(line) or _SPDX.match(line) or _title(line) and (not started or heading):
            per_line.append([])
        elif _APACHE_URL.match(line):  # the Apache License's address at its head, which copies give in four forms
            per_line.append(["http", "www", "apache", "org", "licenses"])
        else:
            per_line.append(_words(line))
            started = started or bool(per_line[-1])
    flat = [(w, i) for i, words in enumerate(per_line) for w in words]
    starts, n = [], 0
    for w, _ in flat:
        starts.append(n)
        n += len(w) + 1
    joined = " ".join(w for w, _ in flat)
    noise = set()
    for m in _NOISE.finditer(joined):
        noise.update(k for k, s in enumerate(starts) if m.start() <= s < m.end())
    out = [[] for _ in per_line]
    for k, (w, i) in enumerate(flat):
        if k not in noise and not _NUMBERING.match(w):
            out[i].append(w)
    return out


def license_body(text):
    """The words of {text} that a standard text of it shares (see {_line_words}), joined by spaces."""
    return " ".join(w for line in _line_words(text) for w in line)


def standard_texts(repo_root):
    """The texts of the repository's license-texts/: for each id, the forms of its words that a copy may have, the
    longest first. The Apache License and the GNU licenses end their terms with END OF TERMS AND CONDITIONS, which a
    copy may leave out, with the appendix after it; the appendix comes in older wordings too, so a copy matches with any
    appendix close to it. A text that holds another (the LGPL-3.0's holds the GPL-3.0's after its own) may come
    without it. A Creative Commons 4.0 text may start at its title, without the notice and considerations before it,
    or at that notice, without the line that names the license above it, and end with its terms, without the notice
    after them. A CC0 text may start at its Statement of Purpose, without its heading and the notice before it (as
    PDFBox's LICENSE.txt gives it), or at that notice, without the heading (as the THIRD-PARTY-NOTICES.TXT of the .NET
    runtime gives it). A copy may keep the title that the text starts with on the line where its terms
    start ("SIL OPEN FONT LICENSE Version 1.1")."""
    texts, titles = {}, {}
    for f in sorted(Path(repo_root, "license-texts").glob("*.txt")):
        text = f.read_text(encoding="utf-8")
        if re.fullmatch(r"same as \S+", text.strip()) or text.startswith("DRAFT"):
            continue
        texts[f.stem] = tuple(license_body(text).split())
        first = next((line for line in text.split("\n") if line.strip()), "")
        if _title(first):
            titles[f.stem] = tuple(w for w in _words(first) if not _NUMBERING.match(w))
    forms = {}
    for sid, words in texts.items():
        bare = [words[:-len(other)] for o, other in texts.items()
                if o != sid and len(other) < len(words) and words[-len(other):] == other]
        terms = _index(words, _CC_TERMS)
        if terms is not None:
            title = max((i for i in range(terms) if words[i:i + 2] == ("creative", "commons")), default=None)
            end = _index(words, _CC_NOTICE)
            bare += [w for w in (words[title:] if title is not None else None, words[:end] if end else None,
                                 words[title:end] if title is not None and end else None) if w]
            lead = _index(words, _CC_LEAD)
            if lead and lead < terms:
                bare += [w for w in (words[lead:], words[lead:end] if end else None) if w]
        purpose = _index(words, _CC0_PURPOSE)
        if purpose:
            lead = _index(words, _CC_LEAD)
            bare += [w for w in (words[lead:] if lead and lead < purpose else None, words[purpose:]) if w]
        for w in [words] + bare:
            forms.setdefault(sid, []).append((w, ()))
            for i in range(len(w) - len(_END_OF_TERMS) + 1):
                if w[i:i + len(_END_OF_TERMS)] == _END_OF_TERMS:
                    appendix = w[i + len(_END_OF_TERMS):]
                    forms[sid] += [(w[:i + len(_END_OF_TERMS)], appendix), (w[:i], appendix)]
                    break
        if sid in titles:
            forms[sid] += [(titles[sid] + w, appendix) for w, appendix in forms[sid]]
    return forms


# Where the terms of a Creative Commons 4.0 license start, after its title, and where Creative Commons' notice after
# them starts, in words (without the a of "is not a party", see _NUMBERING).
_CC_TERMS = ("by", "exercising", "the", "licensed", "rights")
_CC_NOTICE = ("creative", "commons", "is", "not", "party", "to", "its", "public", "licenses")
# Where Creative Commons' notice before the title of a 4.0 license, or after the heading of CC0, starts, and where the
# terms of CC0 start, after its heading and its notice, in words.
_CC_LEAD = ("creative", "commons", "corporation")
_CC0_PURPOSE = ("statement", "of", "purpose")


def _index(words, phrase):
    """Where {phrase}, a tuple of words, first starts in {words}, or None."""
    return next((i for i in range(len(words) - len(phrase) + 1) if words[i:i + len(phrase)] == phrase), None)


def _close(words, appendix):
    """Whether {words} are the appendix {appendix} in another wording: most of its words, not many others, and
    nothing after its end (such as an exception to the license, which a copy may add there)."""
    if not appendix:
        return False
    blocks = [b for b in difflib.SequenceMatcher(None, words, appendix, autojunk=False).get_matching_blocks() if b.size]
    matched = sum(b.size for b in blocks)
    return (matched >= 0.8 * len(appendix) and len(words) - matched <= 0.5 * len(appendix)
            and len(words) - (blocks[-1].a + blocks[-1].size) <= 3
            and blocks[-1].b + blocks[-1].size >= len(appendix) - 3)


# The words a copy of a short permissive license may put in place of the standard text's words for its holder ("the
# copyright holder", "the copyright holders and contributors"), as BSD texts name the holder: "Neither the name of
# Google Inc. nor", "THE REGENTS AND CONTRIBUTORS". Only words of these may be replaced, by at most _NAME_WORDS words of
# which none is one of _TERMS, so that a copy that changes a term (adds a "not", a condition) is not taken for the
# standard text.
_HOLDER = {"the", "copyright", "holder", "holders", "owner", "owners", "author", "authors", "and", "or", "its",
           "contributors", "of", "regents", "university", "california", "x", "consortium", "s"}
_TERMS = {"not", "no", "never", "without", "except", "unless", "only", "shall", "must", "may", "provided", "if",
          "license", "licence", "permission", "permitted", "prohibited", "warranty", "liable", "conditions"}
_NAME_WORDS = 8
# The numbers and letters of a list's items, which copies give or leave out ("1.", "(a)", "*"): ignored on both sides,
# as are other single letters and the numbers of versions ("1.1"), which then go too.
_NUMBERING = re.compile(r"^(\d{1,2}|[a-z]|i{1,3}|iv|vi{0,3}|ix)$")
# A standard text of at most this many words is looked for with holders' names in it (see _HOLDER); longer ones, such
# as the GNU, Apache and Mozilla licenses, name no holder.
_SHORT = 400


def _fuzzy_end(words, s, form):
    """Where a copy of {form} that names its holder ends, when {words} hold one from {s}: the index after its last
    word; else None. See _HOLDER."""
    window = words[s:s + len(form) + 4 * _NAME_WORDS]
    matcher = difflib.SequenceMatcher(None, window, form, autojunk=False)
    blocks = [b for b in matcher.get_matching_blocks() if b.size]
    if not blocks or blocks[0].a != 0 or blocks[0].b != 0 or blocks[-1].b + blocks[-1].size != len(form):
        return None
    end = blocks[-1].a + blocks[-1].size
    for op, a1, a2, b1, b2 in difflib.SequenceMatcher(None, window[:end], form, autojunk=False).get_opcodes():
        if op == "equal":
            continue
        theirs = [w for w in window[a1:a2] if not _NUMBERING.match(w)]
        ours = [w for w in form[b1:b2] if not _NUMBERING.match(w)]
        if theirs and not ours or not set(ours) <= _HOLDER or len(theirs) > _NAME_WORDS or set(theirs) & _TERMS:
            return None
    return s + end


def standard_forms(standard):
    """The forms of {standard} (see standard_texts) as (words, id, appendix), the longest first."""
    return sorted(((form, sid, appendix) for sid, forms in standard.items() for form, appendix in forms if form),
                  key=lambda f: -len(f[0]))


def _longest_standard(text, forms, started=False):
    """The longest standard text that {text} holds anywhere, its first and last line whole: (id, the lines before it,
    its lines, the lines after it); None when it holds none. It may start after a title on its first line (see
    _LEAD_WORDS). A copy may name its holder where the standard text says "the copyright holder" (see _fuzzy_end); the
    appendix of a GNU or Apache license after its terms may be worded differently (see _close). {started}: as for
    _line_words."""
    per_line = _line_words(text, started)
    lines = text.split("\n")
    words = tuple(w for line in per_line for w in line)
    starts, ends, n = {}, {}, 0  # by word count: the line at which it starts, the line after the one it ends
    for i, line in enumerate(per_line):
        if line:
            starts.setdefault(n, i)
            n += len(line)
            ends[n] = i + 1
    by_first, line_start = {}, {}
    for s0, i in starts.items():
        heading = i == 0 or not lines[i - 1].strip()
        for s in range(s0, s0 + min(len(per_line[i]), _LEAD_WORDS + 1 if heading else 1)):
            if s == s0 or not set(words[s0:s]) & _TERMS - {"license", "licence"}:
                by_first.setdefault(words[s], []).append(s)
                line_start[s] = s0
    for form, sid, appendix in forms:
        k = len(form)
        if k > len(words):
            continue
        for s in by_first.get(form[0], ()):
            e = s + k if words[s:s + k] == form else _fuzzy_end(words, s, form) if k <= _SHORT else None
            if e is None:
                continue
            if appendix and e < len(words) and _close(words[e:], appendix):
                e = len(words)
            if e in ends:
                first = starts[line_start[s]]
                return sid, lines[:first], lines[first:ends[e]], lines[ends[e]:]
    return None


# How many words of its first line may come before a standard text: a title that names it ("The GNU General Public
# License (GPL) Version 2, June 1991", where the standard text starts with "Version 2"), of no word of _TERMS but
# license, on a line after a blank one, as a heading is, not the end of a sentence that the line before starts.
_LEAD_WORDS = 8


def split_all(text, forms, started=False):
    """{text} cut into the standard texts it holds and the rest, in order: [(id, lines)], id None for the rest. The
    lines after a standard text are read as the rest of a text that has started (see _line_words), as in {text}: a
    title there, such as "MIT License" before a copy of the MIT License's terms, is then one with them."""
    found = _longest_standard(text, forms, started)
    if found is None:
        return [(None, text.split("\n"))]
    sid, before, own, after = found
    head = split_all("\n".join(before), forms, started) if any(line.strip() for line in before) else []
    tail = split_all("\n".join(after), forms, True) if any(line.strip() for line in after) else []
    return head + [(sid, own)] + tail


def _spdx_ids(expression):
    return [w for w in re.findall(r"[\w.+-]+", expression or "") if w not in ("AND", "OR", "WITH")]


def _wrap_names(names, indent="  ", width=100):
    lines, line = [], indent
    for i, name in enumerate(names):
        item = name + ("," if i < len(names) - 1 else "")
        if line.strip() and len(line) + 1 + len(item) > width:
            lines.append(line)
            line = indent
        line += ("" if not line.strip() else " ") + item
    return lines + [line] if line.strip() else lines


def held(shipped, key):
    """Whether the package of FragPipe {key} holds what {shipped} marks (see Package.shipped); a {key} of None
    holds all."""
    return key is None or shipped is None or key in shipped


def cell(text):
    """{text} as a cell of the table of packages: on one line, its words one space apart, as MasterLicense
    (FragPipe-GUI/buildSrc) tells the cells apart by two spaces."""
    return " ".join((text or "").split())


# The licenses that ask no copyright line of a copy distributed in binary form: Apache-2.0 asks for its text and the
# NOTICE file (which the list gives as an other text), BSL-1.0 spares machine-executable object code, Zlib and MPL-2.0
# ask for the notices in source form only, the EPL asks for its text, and the others ask for nothing. By id of
# license-texts/ (base_id); a package's copyright lines under one of these are left out.
NO_NOTICE = {"Apache-2.0", "BSL-1.0", "Zlib", "MPL-2.0", "EPL-1.0", "EPL-2.0", "CC0-1.0", "Unlicense", "MIT-0", "0BSD",
             "WTFPL", "LicenseRef-Public-Domain", "LicenseRef-NCBI-Public-Domain"}


def _no_notice(expression):
    """Whether the SPDX expression {expression} can be met by licenses of NO_NOTICE alone: one of its choices, each
    license that the choice joins with AND (an exception after WITH changes nothing)."""
    expression = expression.strip()
    choices = license_choices(expression)
    if len(choices) > 1:
        return any(_no_notice(c) for c in choices)
    terms = split_outside_parentheses(expression, "AND")
    if len(terms) > 1:
        return all(_no_notice(t) for t in terms)
    if expression.startswith("(") and expression.endswith(")"):
        return _no_notice(expression[1:-1])
    return base_id(re.split(r"\s+WITH\s+", expression)[0].strip()) in NO_NOTICE


def taken_under(expression):
    """The choice of the SPDX expression {expression} that FragPipe takes its packages under: the first whose licenses
    all ask a binary copy for no copyright line (NO_NOTICE), when another choice asks for one; else None, as when every
    choice asks for one or none does. A choice of the MPL or the EPL asks a binary's distributor to say where the source
    code is, so it is taken only when the list says where anyway, as every choice asks for that (needs_source), as for
    "EPL-2.0 OR LGPL-2.1-only"; "EPL-1.0 OR BSD-3-Clause" keeps BSD's copyright lines instead."""
    choices = [c.strip() for c in license_choices(expression or "")]
    if all(_no_notice(c) for c in choices):
        return None
    free = [c[1:-1] if c.startswith("(") and c.endswith(")") else c for c in choices if _no_notice(c)]
    plain = [c for c in free if not needs_source(c)]
    if plain:
        return plain[0]
    return free[0] if free and needs_source(expression) else None


# The files of a release zip that may hold license texts, by name, which a list names by path instead of copying.
_LICENSE_FILE = re.compile(r"(?i)(licen[cs]e|notice|copying|copyright|third[-_ ]?party|3rd[-_ ]?party|eula|patents)"
                           r"[^/]*$")


def shipped_files(tool, work):
    """The license files of the tool's release zips, as {normalized text: [(the packages of FragPipe that hold it (see
    Tool.keys), its path in the tool's folder)]}, so that a list names a text that the package already holds by its
    path (render)."""
    files = {}
    for asset in tool.assets:
        with zipfile.ZipFile(tool.zip(asset, work)) as z:
            license_files(z, tool.keys_of(asset), files)
    return files


def license_files(z, keys, files, prefix=""):
    """Adds the license files of the open zip {z}, which the packages of FragPipe {keys} hold, to {files} (see
    shipped_files), each at {prefix} and its path in {z}."""
    from . import upstream
    for info in z.infolist():
        if info.is_dir() or info.file_size > 4_000_000 or not _LICENSE_FILE.search(info.filename):
            continue
        data = z.read(info)
        if b"\x00" in data:
            continue
        text = normalized(upstream.decode(data))
        if text:
            files.setdefault(text, []).append((keys, prefix + info.filename))


def render(tool, result, key=None, standalone=False):
    """The list for the package of FragPipe {key} (see Tool.keys; None for all): the packages it holds, each once under
    its license, with the copyright lines its license asks a binary copy to carry (none under NO_NOTICE, nor under a
    license that gives a choice of one, which FragPipe takes, see taken_under); where the
    source code is of those whose licenses ask for it; the statements their licenses require (Package.statements); the
    standard texts of license-texts/ it names; and the other texts. A text, or a part of one, that is a standard text
    of license-texts/ but for its copyright lines and holder's name is given by its id; a text that a file of the
    package holds, by that file's path (shipped_files); every other text in full, once, with the standard texts it
    holds given by their ids. A {standalone} list, which goes with a download of the tool outside FragPipe, holds every
    text itself: the standard texts in full at its end, each once under the ids that take it (and the GPL-3.0's with
    the LGPL-3.0's, which supplements it), and no text by the path of a file."""
    packages = sorted((p for p in result.packages if held(p.shipped, key)), key=lambda p: (p.name.lower(), p.version))
    required = [r for r in result.required if held(r.shipped, key)]
    forms = standard_forms(standard_texts(tool.repo_root))
    standard = {sid for _, sid, _ in forms}
    documents = document_rights(tool.repo_root)
    named = set()  # the ids of license-texts/ that the list names
    by_license = {}  # license expression -> {package: its copyright lines}
    others = {}  # body of an other text -> {package: its copyright lines}
    first = {}  # the first text of each body
    in_files = {}  # path of a file of the package -> [packages]

    def rights_of(lines):
        """The copyright lines of {lines} that name the holders of a package: not templates, and not the copyright
        lines of the license documents themselves (see DOCUMENT_COPYRIGHT), which a copy of the GPL holds whoever
        the holder of the work is."""
        return [uncommented(line) for line in lines if copyright_line(line) and not _TEMPLATE.search(line)
                and _rights_key(line) not in documents]

    def shipped(text):
        if standalone:
            return None
        for keys, path in result.files.get(text, ()):
            if key is None or key in keys:
                return path
        return None

    for p in packages:
        name = f"{p.name} {p.version}".strip()
        expression = cell(p.license) or "NOASSERTION"
        under = taken_under(expression)
        if under:
            expression += f", taken under {under}"
        own = {base_id(i) for i in _spdx_ids(p.license)}
        rights = []
        for i in _spdx_ids(p.license):
            if text_id(i, standard):
                named.add(group_id(i))
        for text in (normalized(t) for t in p.texts):
            if not text:
                continue
            parts = split_all(text, forms)
            ids = [sid for sid, _ in parts if sid]
            rest = [lines for sid, lines in parts if not sid]
            if not any(license_body("\n".join(lines)) for lines in rest):
                # standard texts, with copyright lines and titles beside them, or copyright lines alone (under the
                # package's license). A text of a license the package's own does not name, as one of code it holds,
                # keeps them.
                if any(base_id(i) not in NO_NOTICE and not (under and base_id(i) in own)
                       for i in ids or _spdx_ids(p.license) or ["NOASSERTION"]):
                    rights += [r for r in rights_of(text.split("\n")) if r not in rights]
                for sid in ids:
                    named.update(group_ids(sid, p.license))
                continue
            path = shipped(text)
            if path:
                in_files.setdefault(path, []).append(name)
                continue
            out = []
            for sid, lines in parts:
                if sid:
                    named.add(sid)
                    out += [uncommented(line) for line in lines if copyright_line(line)
                            and not _TEMPLATE.search(line) and _rights_key(line) not in documents]
                    out.append(f"[{sid}, under {STANDALONE_TEXTS}]" if standalone else f"[license-texts/{sid}.txt]")
                else:
                    out += lines
            body_text = "\n".join(out).strip("\n")
            body = license_body(body_text)
            first.setdefault(body, body_text)
            kept = others.setdefault(body, {}).setdefault(name, [])
            kept += [r for r in rights_of(body_text.split("\n")) if r not in kept]
        by_license.setdefault(expression, {})[name] = rights

    def covered(by_name):
        """The packages, those without copyright lines first, then the others, those with the same lines together."""
        by_rights = {}
        for name, rights in by_name.items():
            by_rights.setdefault(tuple(rights), []).append(name)
        lines = _wrap_names(by_rights.pop((), []))
        for rights, names in by_rights.items():
            lines += _wrap_names(names[:-1] + [names[-1] + ":"]) + ["    " + r for r in rights]
        return lines

    lines = [header_line(tool.name, tool.version), "", "Packages by license"]
    for expression in sorted(by_license, key=str.lower):
        lines += [f"[{expression}]"] + covered(by_license[expression])
    lines += source_block(packages)
    lines += statement_block(packages, required)
    if named and not standalone:
        lines += ["", STANDARD_TEXTS + ", ".join(sorted(named, key=str.lower))]
    if in_files:
        lines += ["", result.files_heading or f"License files in {tool.name}'s folder"]
        lines += [f"  {path}: " + ", ".join(names) for path, names in sorted(in_files.items())]
    if others:
        lines += ["", "Other license texts"]
    for n, (body, by_name) in enumerate(others.items(), 1):
        text = first[body]
        # the copyright lines of the texts differ, between packages or between texts of one: given for each package
        if any(r != rights_of(text.split("\n")) for r in by_name.values()):
            text = "\n".join(line for line in text.split("\n") if not rights_of([line])).strip("\n")
            names = covered(by_name)
        else:
            names = _wrap_names(list(by_name))
        lines += ["", "=" * 100, f"[{n}]"] + names + ["-" * 100, text]
    if named and standalone:
        # the LGPL-3.0 supplements the GPL-3.0, whose text license-texts/LGPL-3.0.txt does not hold (a package of
        # FragPipe holds it in COPYING, at its top)
        if any(base_id(sid) == "LGPL-3.0" for sid in named):
            named.add("GPL-3.0")
        # a text of several ids (GPL-2.0 and GPL-2.0-or-later) once, under all of them
        by_text = {}
        for sid in sorted(named, key=str.lower):
            by_text.setdefault(standard_text(tool.repo_root, sid), []).append(sid)
        lines += ["", STANDALONE_TEXTS]
        for text, sids in by_text.items():
            lines += ["", "=" * 100, ", ".join(sids), "-" * 100, text]
    return "\n".join(lines) + "\n"


# The heading of the standard texts that a standalone list (render) gives in full at its end.
STANDALONE_TEXTS = "Standard license texts"


def standard_text(repo_root, sid):
    """The text of {sid} in the repository's license-texts/, the text of the id without -only or -or-later where it has
    none of its own (as the build takes it), following a file that says "same as <id>"."""
    seen = []
    while sid not in seen:
        seen.append(sid)
        path = Path(repo_root, "license-texts", f"{sid}.txt")
        if not path.is_file():
            path = Path(repo_root, "license-texts", f"{base_id(sid)}.txt")
        if not path.is_file():
            raise SystemExit(f"license-texts/ holds no {sid}.txt or {base_id(sid)}.txt, which a list names")
        text = normalized(path.read_text(encoding="utf-8"))
        alias = re.fullmatch(r"same as (\S+)", text.strip())
        if not alias:
            return text
        sid = alias.group(1)
    raise SystemExit(f"license-texts/: {' -> '.join(seen + [sid])} refer to each other")


def package_label(platform, edition=None):
    """The line under the header of a list that holds for one package of FragPipe only."""
    return (f"For FragPipe's {PLATFORM_NAMES[platform]} package"
            + (f", {edition} edition" if edition else "") + ".")


def write(tool, result):
    """Writes the tool's lists and returns [(path, number of packages)]: one list at the top of its folder when every
    package of FragPipe holds the same; else one in a folder per platform (windows/, linux/), or per platform and
    edition (windows-academic/ ...) where the editions of a platform differ. The build copies the files at the top of
    the folder and those of the package's own folder (Licenses.java)."""
    # where the repository keeps the tool's license texts: lib/licenses/ for a Java library
    kept = Path("lib", "licenses") if tool.library else Path("FragPipe-GUI", "licenses")
    folder = tool.repo_root / kept / tool.name
    for old in [folder / OUTPUT_NAME] + list(folder.glob(f"*/{OUTPUT_NAME}")):
        old.unlink(missing_ok=True)
        if old.parent != folder and not any(old.parent.iterdir()):
            old.parent.rmdir()
    keys = tool.keys()
    bodies = {k: render(tool, result, k) for k in keys}
    lists = []  # (folder, key or None, label)
    if len(set(bodies.values())) <= 1:
        lists.append((folder, keys[0] if keys else None, None))
    else:
        for platform in PLATFORMS:
            on = [k for k in keys if k[0] == platform]
            if len({bodies[k] for k in on}) == 1:
                lists.append((folder / platform, on[0], package_label(platform)))
            else:
                lists += [(folder / f"{platform}-{k[1]}", k, package_label(platform, k[1])) for k in on]
    written = []
    for where, key, label in lists:
        text = bodies[key] if key else render(tool, result)
        if label:
            first, rest = text.split("\n", 1)
            text = f"{first}\n{label}\n{rest}"
        out = where / OUTPUT_NAME
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(text, encoding="utf-8", newline="\n")
        written.append((out, sum(held(p.shipped, key) for p in result.packages)))
    return written


# Where the repository keeps the lists of the tools that are also downloaded outside FragPipe (standalone in TOOLS of
# third-party-licenses.py), a folder for each. Not in FragPipe-GUI/licenses/, whose files go into the packages.
STANDALONE_FOLDER = Path("FragPipe-GUI", "licenses-standalone")
STANDALONE_LABEL = ("For the downloads of the tool outside FragPipe, every platform and edition, with every license "
                    "text in full.")


def write_standalone(tool, result):
    """Writes the tool's standalone list (render), which publish_release.py of FragPipe-upgrader puts into its
    downloads, and returns (path, number of packages)."""
    text = render(tool, result, standalone=True)
    first, rest = text.split("\n", 1)
    out = tool.repo_root / STANDALONE_FOLDER / tool.name / OUTPUT_NAME
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(f"{first}\n{STANDALONE_LABEL}\n{rest}", encoding="utf-8", newline="\n")
    return out, len(result.packages)
