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

"""Java programs whose jar bundles libraries (a fat or shaded jar).

The bundled modules are found from the jar itself and from the build at the pinned commit: every
META-INF/maven/<group>/<artifact>/pom.properties in the jar names one, and the dependency tree of the build (its
pom.xml, or build.gradle, resolved with the POMs of Maven Central) names the rest, each kept when classes of its jar
are in the tool's jar. Classes left over that are neither the tool's own (the packages of its sources, and the
classes ProGuard moved to the root) nor a Nesvilab module are named in a warning. A module's license is the one its POM
(or a parent POM) declares; its texts are the license files of its jar in Maven Central, else of its -sources.jar,
else those at the root of its GitHub or Bitbucket repository at the tag of its version. A module under the Apache
License 2.0 alone whose files only name that license also gets its full text, from apache.org, as FragPipe's lib/
folders do (Licenses.java).

What no POM says is pinned here and checked, so that a change fails rather than goes unlisted: the published terms
of modules whose POM names none or another license than their files give (colt, isorelax, xsdlib, xmlpull, javaml),
third-party code that a module's repository names inside it (the kotlin.time and MathJVM code of Kotlin), modules
that a module shades into its jar without all of their license files (FastDoubleParser in jackson-core, Thrift in
parquet-format-structures), code in a module's sources under its own notice (Schubfach in jackson-core, the
javax.annotation.concurrent annotations in jsr305, JSON.simple in jfreechart), the code that natives of a module are
built from (Netty, netty-tcnative and APR in grpc-netty-shaded; Zstandard; Snappy and BitShuffle; DuckDB's
third-party code, in its vendored folders and in files of its own tree), the runtimes that natives link statically
(the MinGW-w64 runtime, GCC's libstdc++ and libgcc, the Microsoft C runtime), data compiled into a module from another
project (the Public Suffix List in okhttp 5 and Guava), the third-party code of Nesvilab modules whose license is not
decided (ProteomicsLibrary in Isotope), code found in the files beside the jar (liblzf and Eigen in MSFragger's
ext/bruker, LTTng-UST and libunwind in its Linux ext/thermo), third-party code the
tool keeps in its own repository (DIA-Umpire's ExternalPackages), data files of other projects in the jar (the
ontologies of dia-umpire, AlphaBase and Koina files in MSBooster), and the programs beside the jar in the zip that
another component builds (MSFragger's ext/thermo, from batmass-io), whose files must be those of that component's
repository at the commit components.json pins, with the list it keeps of what they bundle."""

import gzip
import hashlib
import html
import io
import json
import os
import re
import subprocess
import sys
import tarfile
import tomllib
import zipfile
from dataclasses import dataclass, field
from pathlib import Path

from . import common, maven, upstream

DEBUG = bool(os.environ.get("THIRD_PARTY_DEBUG"))

# Groups of Nesvilab's own modules, which the list leaves out.
NESVILAB_GROUPS = {"org.nesvilab", "umich.nesvilab", "edu.umich.andykong", "io.github.fcyu", "FragNovo",
                   "com.github.chhh"}

# Nesvilab modules that are fat jars themselves: the packages of their own code (for batmass-io, those of
# batmass-io-java/batmass-io/src/main/java in Nesvilab/batmass-io). Their other classes are the third-party modules
# they bundle, which are found like any other.
NESVILAB_PACKAGES = {
    ("com.github.chhh", "batmass-io"): ["com/dmtavt/batmass/", "com/dmtavt/utils/", "umich/ms/", "javolution/",
                                        "javax/realtime/"],
}

# Third-party code that is part of a Nesvilab module's own sources: (module, packages, what it is).
NESVILAB_COPIES = [
    (("com.github.chhh", "batmass-io"), ["javolution/", "javax/realtime/"],
     "Javolution, whose source is part of batmass-io's (packages javolution and javax.realtime)"),
]

# Listed although Nesvilab's: batmass-io has its own row in FragPipe's FRAGPIPE-COMPONENTS-AND-LICENSES.md and in
# lib/THIRD-PARTY-LICENSES.txt.
LISTED_NESVILAB = {("com.github.chhh", "batmass-io"): "LicenseRef-FragPipe-Supporting-Tools-Binary"}

# What the build of a tool needs beyond its pom.xml, by tool:
#   gradle: the folder of the Gradle project that makes the jar, in the repository
#   own: packages of the tool's own code that its sources at the pinned commit do not show
#   programs: folders of the zip that hold programs another component of components.json builds: folder ->
#     (component, the folder of its repository that keeps them, the TOML there that lists what they bundle). Every file
#     of the folder must be that of the repository at the commit components.json pins, byte for byte (by its Git LFS
#     sha256 for a program), but for those the repository no longer keeps (SUPERSEDED_PROGRAM_FILES), and the list's
#     libraries are listed, with the texts it names.
#   repo_parts: third-party code that the tool keeps in its own repository: its folder there and the package of its
#     classes in the jar (which must hold some), its name, license and texts (see XPP3_ARCHIVE; ("repo", path[, part])
#     reads the repository at the pinned commit), a phrase its files say ("says"; none saying it fails), a pattern none
#     of them may match ("absent"), and a file the folder must not hold ("missing").
#   data: data files of other projects in the jar: the file, which must hold "holds" or be byte for byte "same" (a file
#     of a GitHub repository at a ref), its name, version, license, homepage and texts; "now" names a GitHub
#     repository of the project and the license GitHub finds in it, which must still be that.
#   copies: files of the jar that are byte for byte files of another Maven module's jar: the module, the files (jar
#     entry -> entry of the module's jar), what the package is called after ("where"), its name, version, license,
#     homepage and texts.
TOOL_CONFIG = {
    "dia-umpire": {
        "gradle": "DIA_Umpire_SE",
        "repo_parts": [
            {"folder": "DIA-Umpire/src/ExternalPackages/JAligner", "package": "ExternalPackages/JAligner/",
             "name": "JAligner", "license": "GPL-2.0-or-later", "texts": [("fragpipe", "GPL-2.0")],
             "says": "either version 2 of the License, or (at your option) any later version"},
            {"folder": "DIA-Umpire/src/ExternalPackages/org/systemsbiology",
             "package": "ExternalPackages/org/systemsbiology/", "name": "org.systemsbiology", "license": "Apache-2.0",
             "texts": [("repo", "DIA-Umpire/src/ExternalPackages/org/systemsbiology/apps/tramlcreator/"
                                "TraMLCreator.java", "head"), ("fragpipe", "Apache-2.0")],
             "says": "Copyright (c) 2010 Institute for Systems Biology Licensed under the Apache License, Version 2.0"},
            {"folder": "DIA-Umpire/src/ExternalPackages/org/hupo", "package": "ExternalPackages/org/hupo/",
             "name": "org.hupo.psi.ms.traml", "license": "NOASSERTION", "texts": [],
             "says": "generated by the JavaTM Architecture for XML Binding", "absent": r"(?i)copyright|licen[cs]e"},
            {"folder": "DIA-Umpire/src/ExternalPackages/SortedListLib", "package": "ExternalPackages/SortedListLib/",
             "name": "SortedListLib", "license": "NOASSERTION", "texts": [], "absent": r"(?i)copyright|licen[cs]e"},
            {"folder": "DIA-Umpire/src/ExternalPackages/jMEF", "package": "ExternalPackages/jMEF/",
             "name": "jMEF", "license": "NOASSERTION", "texts": [], "says": "See file LICENSE.txt",
             "missing": "LICENSE.txt"},
        ],
        "data": [
            {"file": "cv/gene_ontology.obo", "holds": "date: 19:08:2005", "name": "Gene Ontology",
             "version": "2005-08-19", "license": "NOASSERTION", "url": "https://geneontology.org/", "texts": [],
             "now": ("geneontology/go-ontology", "CC-BY-4.0")},
            {"file": "cv/psi-mi25.obo", "holds": "date: 25:10:2005", "name": "PSI-MI controlled vocabulary",
             "version": "2005-10-25", "license": "NOASSERTION", "url": "https://github.com/HUPO-PSI/psi-mi-CV",
             "texts": [],
             "now": ("HUPO-PSI/psi-mi-CV", "CC-BY-4.0")},
            {"file": "ontologies/so-20090901.obo", "holds": "date: 01:09:2009", "name": "Sequence Ontology",
             "version": "2009-09-01", "license": "NOASSERTION",
             "url": "https://github.com/The-Sequence-Ontology/SO-Ontologies", "texts": [],
             "now": ("The-Sequence-Ontology/SO-Ontologies", "CC-BY-4.0")},
        ],
        "copies": [
            {"module": ("net.java.linoleum", "jlfgr", "1_0"),
             "files": {f"ExternalPackages/JAligner/ui/images/gifs/{ours}.gif": f"toolbarButtonGraphics/general/{theirs}"
                       for ours, theirs in [("about", "About16.gif"), ("close", "Stop16.gif"),
                                            ("copy", "Copy16.gif"), ("cut", "Cut16.gif"),
                                            ("delete", "Delete16.gif"), ("open", "Open16.gif"),
                                            ("paste", "Paste16.gif"), ("print", "Print16.gif"),
                                            ("save", "SaveAs16.gif")]}
                      | {"jsc/swt/menu/images/print24.gif": "toolbarButtonGraphics/general/Print24.gif"},
             "where": "icons of JAligner and jsc",
             "name": "Java Look and Feel Graphics Repository", "version": "1.0",
             "license": "LicenseRef-Sun-JLF-Graphics",
             "url": "https://repo1.maven.org/maven2/net/java/linoleum/jlfgr/1_0/",
             "texts": [("module", ("net.java.linoleum", "jlfgr", "1_0"), "LICENSE")]},
        ],
    },
    # its own third-party code and data are in BATMASS_IO_OWN; com/dmtavt/batmass/ holds the classes its build
    # generates from its .proto files
    "batmass-io": {"gradle": "batmass-io-java/batmass-io", "own": ["com/dmtavt/batmass/"]},
    "msfragger": {
        "data": [
            {"file": "unimod.obo", "holds": "date: 17:06:2025", "name": "Unimod", "version": "2025-06-17",
             "license": "LicenseRef-Design-Science-License", "url": "https://www.unimod.org/",
             "texts": [("literal", "UNIMOD_NOTICE"), ("fragpipe", "LicenseRef-Design-Science-License")]},
        ],
        "programs": {"ext/thermo/": ("batmass-io", "batmass-io-java/ext/thermo/",
                                     "batmass-io-csharp/BatmassIoThermoServer-3RD-PARTY-LICENSES.toml")},
    },
    "msbooster": {
        "data": [
            {"file": "ptm_resources/unimod.obo", "holds": "date: 17:06:2025", "name": "Unimod",
             "version": "2025-06-17", "license": "LicenseRef-Design-Science-License", "url": "https://www.unimod.org/",
             "texts": [("literal", "UNIMOD_NOTICE"), ("fragpipe", "LicenseRef-Design-Science-License")]},
            {"file": "ptm_resources/koina_unimod_compositions.tsv",
             "holds": "models/Deeplc/Deeplc_Preprocess_AC/1/unimod.obo (dated 20:10:2022 14:06)", "name": "Unimod",
             "version": "2022-10-20", "license": "LicenseRef-Design-Science-License", "url": "https://www.unimod.org/",
             "texts": [("literal", "UNIMOD_NOTICE"), ("fragpipe", "LicenseRef-Design-Science-License")]},
            {"file": "ptm_resources/alphapept_koina.csv", "name": "Koina",
             "same": ("wilhelm-lab/koina", "d17616997e45f6684a41a898c598e85d06130397",
                      "models/AlphaPept/AlphaPept_Preprocess_ProForma/1/mod_df.csv"),
             "license": "Apache-2.0", "url": "https://github.com/wilhelm-lab/koina",
             "texts": [("github", "wilhelm-lab/koina", "d17616997e45f6684a41a898c598e85d06130397", "LICENSE")]},
            {"file": "ptm_resources/modification_alphapeptdeep.tsv", "name": "AlphaBase", "version": "1.6.2",
             "same": ("MannLabs/alphabase", "v1.6.2", "alphabase/constants/const_files/modification.tsv"),
             "license": "Apache-2.0", "url": "https://github.com/MannLabs/alphabase",
             "texts": [("github", "MannLabs/alphabase", "v1.6.2", "LICENSE.txt")]},
            {"file": "ptm_resources/koina_prosit_ptm.tsv", "holds": "from wilhelm-lab/koina commit d176169",
             "name": "Koina", "license": "Apache-2.0", "url": "https://github.com/wilhelm-lab/koina",
             "texts": [("github", "wilhelm-lab/koina", "d17616997e45f6684a41a898c598e85d06130397", "LICENSE")]},
        ],
    },
}

APACHE_TEXT_URL = "https://www.apache.org/licenses/LICENSE-2.0.txt"
APACHE_TEXT_MARKERS = ["Apache License", "Version 2.0, January 2004",
                       "TERMS AND CONDITIONS FOR USE, REPRODUCTION, AND DISTRIBUTION"]

# The names POMs give licenses, mapped to SPDX ids. A name not matched here is kept as the POM gives it.
SPDX_NAMES = [
    (r"(the )?apache( software)?( license)?(,| -)?( version| v)?[ -]?2(\.0)?( license)?", "Apache-2.0"),
    (r"apache-2\.0|asf 2\.0", "Apache-2.0"),
    # the MIT License with Bouncy Castle's copyright notice (https://www.bouncycastle.org/about/license/)
    (r"bouncy castle licence", "MIT"),
    (r"(the )?mit( license)?( \(mit\))?", "MIT"),
    (r"mit-0", "MIT-0"),
    (r"eclipse public license( -)?( v| version)? ?1\.0|epl[ -]?(v)?1\.0", "EPL-1.0"),
    (r"eclipse public license(,| -)?( v| version| \(epl\))? ?2\.0|epl[ -]?(v)?2\.0", "EPL-2.0"),
    (r"eclipse distribution license( -)?( v| version)?\.? ?1\.0|edl[ -]?(v)?1\.0", "BSD-3-Clause"),
    (r"(the )?(new )?bsd[ -]3[ -]clause( license)?|(the )?3-clause bsd license|(the )?new bsd license|"
     r"revised bsd( license)?|bsd license 3", "BSD-3-Clause"),
    # re2j: the license of Go, a 3-clause BSD license
    (r"(the )?go license", "BSD-3-Clause"),
    (r"(the )?bsd[ -]2[ -]clause( license)?|(the )?2-clause bsd license|simplified bsd license", "BSD-2-Clause"),
    (r"mozilla public license(,)?( version| v)? ?2\.0|mpl[ -]?2\.0", "MPL-2.0"),
    (r"mozilla public license(,)?( version| v)? ?1\.1|mpl[ -]?1\.1", "MPL-1.1"),
    (r"gnu general public license(,)? version 2(\.0)?(,)? with (the )?classpath exception|"
     r"gpl2 w/ cpe|gpl-2\.0-with-classpath-exception", "GPL-2.0-only WITH Classpath-exception-2.0"),
    (r"(cddl|common development and distribution license)( \(cddl\))?(,)?( version| v)? ?1\.0", "CDDL-1.0"),
    (r"(cddl|common development and distribution license)( \(cddl\))?(,)?( version| v)? ?1\.1", "CDDL-1.1"),
    (r"(the )?json license", "JSON"),
    (r"(the )?unlicense", "Unlicense"),
    (r"cc0( 1\.0)?( universal)?|creative commons zero|public domain, per creative commons cc0", "CC0-1.0"),
    (r"(the )?zlib license|zlib", "Zlib"),
    (r"isc( license)?", "ISC"),
    (r"lgpl-2\.1-or-later|gnu lesser general public license,? v(ersion)? ?2\.1 or later", "LGPL-2.1-or-later"),
    (r"lgpl-2\.1-only", "LGPL-2.1-only"),
    (r"gpl-2\.0-only", "GPL-2.0-only"),
    (r"gpl-3\.0-only|(gnu )?general public license, version 3 \(gpl-3\.0\)", "GPL-3.0-only"),
    (r"gnu lesser general public license, version 3 \(lgpl-3\.0\)", "LGPL-3.0-only"),
    (r"gpl-3\.0-or-later", "GPL-3.0-or-later"),
    (r"epl-1\.0", "EPL-1.0"),
    (r"epl-2\.0", "EPL-2.0"),
    (r"bsd-3-clause", "BSD-3-Clause"),
    (r"bsd-2-clause", "BSD-2-Clause"),
    (r"mpl-2\.0", "MPL-2.0"),
    (r"unicode-3\.0", "Unicode-3.0"),
    (r"public domain", "LicenseRef-Public-Domain"),
]
SPDX_PATTERNS = [(re.compile("(?i)" + p), i) for p, i in SPDX_NAMES]

# Names that say no version of the license, mapped by module, by what the module's own files say (as BY_MODULE of
# PomLicenses.java, FragPipe-GUI/buildSrc, does for the GUI's libraries): (group, artifact) -> {the name in lower case:
# (SPDX id, a pattern the license's URL in the POM must match, or None)}. A URL that no longer matches fails.
JFREE_LGPL = {"gnu lesser general public licence": ("LGPL-2.1-or-later", None)}  # "version 2.1 ... or any later"
LOGBACK_LGPL = {"gnu lesser general public license": ("LGPL-2.1-only", r"lgpl-2\.1")}
MODULE_LICENSE_NAMES = {
    ("ch.qos.logback", "logback-classic"): LOGBACK_LGPL,
    ("ch.qos.logback", "logback-core"): LOGBACK_LGPL,
    ("org.jfree", "jfreechart"): JFREE_LGPL,
    ("jfree", "jfreechart"): JFREE_LGPL,
    ("org.jfree", "jcommon"): JFREE_LGPL,
    ("jfree", "jcommon"): JFREE_LGPL,
    # its LICENSE.txt: CDDL 1.1, or the GPL 2 with the Classpath Exception
    ("javax.activation", "javax.activation-api"): {
        "cddl/gplv2+ce": ("CDDL-1.1 OR GPL-2.0-only WITH Classpath-exception-2.0", None)},
    # "CDDL License"; the text the repository keeps for it is the CDDL 1.0
    ("javax.ws.rs", "jsr311-api"): {"cddl license": ("CDDL-1.0", None)},
    # "The BSD License"; its jar's LICENSE says the 2-clause BSD license
    ("org.codehaus.woodstox", "stax2-api"): {"the bsd license": ("BSD-2-Clause", None)},
    # its sources: "SPDX-License-Identifier: EPL-2.0 OR LGPL-2.1-or-later"
    ("org.jgrapht", "jgrapht-core"): {
        "gnu lesser general public license version 2.1, february 1999": ("LGPL-2.1-or-later", None)},
    # their jars carry the CDDL 1.0 as LICENSE.txt, but their sources name the CDDL 1.1 (CDDL+GPL-1.1 and
    # CDDL+GPL_1_1), as does the LICENSE of javax.annotation-api's source at its tag 1.3.2
    ("javax.annotation", "javax.annotation-api"): {
        "cddl + gplv2 with classpath exception": ("CDDL-1.1 OR GPL-2.0-only WITH Classpath-exception-2.0", None)},
    ("javax.servlet", "javax.servlet-api"): {
        "cddl + gplv2 with classpath exception": ("CDDL-1.1 OR GPL-2.0-only WITH Classpath-exception-2.0", None)},
    # its sources: "either version 3 of the License, or (at your option) any later version"
    ("de.erichseifert.vectorgraphics2d", "VectorGraphics2D"): {
        "gnu library or lesser general public license (lgpl)": ("LGPL-3.0-or-later", None)},
    # its License.html: "the GNU Lesser General Public License Version 2.1 or later"
    ("org.javassist", "javassist"): {"lgpl 2.1": ("LGPL-2.1-or-later", r"lgpl-2\.1")},
}
# JLine's modules: "The BSD License"; their LICENSE.txt is a 3-clause BSD license
MODULE_LICENSE_NAMES.update({("org.jline", a): {"the bsd license": ("BSD-3-Clause", None)} for a in (
    "jline", "jline-builtins", "jline-reader", "jline-remote-ssh", "jline-remote-telnet", "jline-style",
    "jline-terminal", "jline-terminal-jansi", "jline-terminal-jna")})

# Texts given with a module beside its own license files: (group, artifact) -> specs (see XPP3_ARCHIVE). Logback's
# files only say that it is under the EPL 2.0 or the LGPL 2.1.
MODULE_TEXTS = {
    ("ch.qos.logback", "logback-classic"): [("fragpipe", "EPL-2.0"), ("fragpipe", "LGPL-2.1")],
    ("ch.qos.logback", "logback-core"): [("fragpipe", "EPL-2.0"), ("fragpipe", "LGPL-2.1")],
}

# POM license names this run mapped to SPDX ids, for the report.
MAPPED = {}
SPDX_TOKEN = re.compile(r"[A-Za-z0-9][A-Za-z0-9.+-]*")


def is_spdx_expression(expression):
    """Whether {expression} is an SPDX expression (ids that AND, OR and WITH join), as MasterLicense.spdxIds reads
    one."""
    want_id = True
    for token in (expression or "").replace("(", " ").replace(")", " ").split():
        operator = token in ("AND", "OR", "WITH")
        if operator == want_id or not operator and not SPDX_TOKEN.fullmatch(token):
            return False
        want_id = operator
    return not want_id


def spdx_of(name, url="", key=None):
    clean = re.sub(r"\s+", " ", name or "").strip().rstrip(".")
    by_module = MODULE_LICENSE_NAMES.get(key, {}).get(clean.lower())
    if by_module:
        spdx, url_pattern = by_module
        if url_pattern and not re.search(url_pattern, url or "", re.I):
            raise SystemExit(f"{module_name(*key)}: its POM names the license \"{clean}\" with the URL {url}, not one "
                             f"that MODULE_LICENSE_NAMES of third_party_licenses/jar.py expects ({url_pattern})")
        MAPPED[clean] = spdx
        return spdx
    for pattern, spdx in SPDX_PATTERNS:
        if pattern.fullmatch(clean):
            if clean != spdx:
                MAPPED[clean] = spdx
            return spdx
    return clean


def license_expression(licenses, key=None):
    """The SPDX expression of the licenses a POM declares: several are a choice (Maven's meaning), so OR."""
    ids = []
    for name, url in licenses:
        if not name and url:
            name = url
        spdx = spdx_of(name, url, key)
        if spdx and spdx not in ids:
            ids.append(spdx)
    if not ids:
        return None
    if len(ids) == 1:
        return ids[0]
    return " OR ".join(f"({i})" if re.search(r" (OR|AND) ", i) else i for i in ids)


# ---------------------------------------------------------------------------------------------------------------
# License files in a jar, by the rules of Licenses.isJarLicenseText (FragPipe-GUI/buildSrc), so that a module's
# texts here are the ones FragPipe's lib/ folders would carry.

OTHER_LICENSE_NAME = re.compile(r"(?i)copyright.*|(a[sp]?l|l?gpl|epl|mpl|cddl)-?v?\d[\w.-]*")
NESTED_LICENSE_NAME = re.compile(r"(?i)(licen[cs]e|notice|copying)(\.(txt|md|html?))?")


def is_license_file(file_name):
    name = file_name.lower()
    return "license" in name or "licence" in name or "notice" in name or name.startswith("copying")


def is_jar_license_text(name):
    file_name = name.rsplit("/", 1)[-1]
    if not file_name or file_name.endswith(".class") or file_name == "DEPENDENCIES":
        return False
    path = name[len("META-INF/"):] if name.startswith("META-INF/") else name
    if "/" in path and is_license_file(path.split("/", 1)[0]):
        return True
    if "/" not in path or name.startswith("META-INF/"):
        return is_license_file(file_name) or bool(OTHER_LICENSE_NAME.fullmatch(file_name))
    return bool(NESTED_LICENSE_NAME.fullmatch(file_name))


def is_notice(name):
    low = name.rsplit("/", 1)[-1].lower()
    return "notice" in low and "licen" not in low and "copying" not in low


def decode(data):
    for encoding in ("utf-8-sig", "cp1252"):
        try:
            return data.decode(encoding)
        except UnicodeDecodeError:
            pass
    return data.decode("latin-1")


def jar_license_texts(path_or_zip, prefix=""):
    """(entry name, text) of the license files in a jar; with {prefix}, only those under it (a folder of a jar)."""
    if not isinstance(path_or_zip, zipfile.ZipFile):
        with zipfile.ZipFile(path_or_zip) as z:
            return jar_license_texts(z, prefix)
    out = []
    for info in path_or_zip.infolist():
        if info.is_dir() or not info.filename.startswith(prefix):
            continue
        name = info.filename
        if prefix:
            if "/" in name[len(prefix):] or not is_license_file(name.rsplit("/", 1)[-1]):
                continue
        elif not is_jar_license_text(name):
            continue
        text = decode(path_or_zip.read(info))
        if common.normalized(text):
            out.append((name, text))
    return out


def has_license(texts):
    return any(not is_notice(n) for n, _ in texts)


def has_full_apache(texts):
    for _, t in texts:
        folded = re.sub(r"\s+", " ", t)
        if all(m in folded for m in APACHE_TEXT_MARKERS):
            return True
    return False


# ---------------------------------------------------------------------------------------------------------------

@dataclass
class Scan:
    """A jar of a release zip: its classes (name -> CRC-32), its other entries, and the modules its pom.properties
    name."""
    asset: object
    zip_name: str
    jar_name: str
    path: Path
    classes: dict
    files: dict
    poms: dict  # (g, a) -> version
    zip_extras: list = field(default_factory=list)
    modules: dict = field(default_factory=dict)  # (g, a) -> version, the third-party modules found in it


@dataclass
class Candidate:
    group: str
    artifact: str
    version: str
    jar: Path = None
    classes: dict = None  # name -> CRC-32
    files: set = None
    exact: bool = True  # whether {jar} is the module's own version
    local: bool = False  # a jar of the build's own lib folder, no Maven module

    @property
    def key(self):
        return self.group, self.artifact


def class_entries(z):
    classes, files = {}, {}
    for info in z.infolist():
        if info.is_dir():
            continue
        name = info.filename
        if name.endswith(".class"):
            if name.rsplit("/", 1)[-1] != "module-info.class":
                classes[name] = info.CRC
        else:
            files[name] = info.CRC
    return classes, files


def read_props(data):
    props = {}
    for line in decode(data).splitlines():
        line = line.strip()
        if line and not line.startswith("#") and "=" in line:
            k, v = line.split("=", 1)
            props[k.strip()] = v.strip()
    return props


def scan_jar(asset, zip_name, jar_name, path, extras):
    with zipfile.ZipFile(path) as z:
        classes, files = class_entries(z)
        poms = {}
        for name in files:
            m = re.fullmatch(r"META-INF/maven/([^/]+)/([^/]+)/pom\.properties", name)
            if m:
                props = read_props(z.read(name))
                g, a = props.get("groupId", m.group(1)), props.get("artifactId", m.group(2))
                poms[(g, a)] = props.get("version", "")
    return Scan(asset, zip_name, jar_name, path, classes, files, poms, extras)


def is_native(name):
    """Whether the jar entry {name} is a native library, by its name: a .so, .dll, .dylib or .jnilib, or an AIX
    library (a .a under a folder named for AIX, as JNA and snappy-java keep their XCOFF libraries)."""
    low = name.lower()
    return bool(re.search(r"\.(so|dll|dylib|jnilib)$", low) or re.search(r"\.so[._]", low.rsplit("/", 1)[-1])
                or low.endswith(".a") and any("aix" in part for part in low.split("/")[:-1]))


def package_of(class_name):
    return class_name.rsplit("/", 1)[0] + "/" if "/" in class_name else ""


def source_packages(src):
    """The packages (a/b/) that the .java and .kt files of the repository {src} declare."""
    out = set()
    if src is None:
        return out
    pattern = re.compile(r"^\s*package\s+([\w.]+)", re.M)
    for root, dirs, files in os.walk(src):
        dirs[:] = [d for d in dirs if d != ".git"]
        for f in files:
            if f.endswith((".java", ".kt")):
                try:
                    head = Path(root, f).read_text(encoding="utf-8", errors="replace")[:5000]
                except OSError:
                    continue
                m = pattern.search(head)
                out.add(m.group(1).replace(".", "/") + "/" if m else "")
    return out


# ---------------------------------------------------------------------------------------------------------------
# The build: a root Model with the dependencies of the tool's pom.xml or build.gradle.

GRADLE_DEP = re.compile(
    r"^\s*(implementation|api|runtimeOnly|compileOnly|testImplementation|testRuntimeOnly|compile|runtime)"
    r"\s*\(?\s*(?:group:\s*['\"]([^'\"]+)['\"]\s*,\s*name:\s*['\"]([^'\"]+)['\"]\s*,\s*version:\s*['\"]([^'\"]+)['\"]"
    r"|['\"]([^'\"]+)['\"]|project\s*\(\s*['\"]:?([^'\"]+)['\"]\s*\)|fileTree\s*\(\s*dir:\s*['\"]([^'\"]+)['\"])")


GRADLE_VARIABLE = re.compile(r"^\s*def\s+(\w+)\s*=\s*['\"]([^'\"$]+)['\"]\s*$", re.M)


def gradle_build(src, project):
    """The root Model of the Gradle project {project} of the repository {src}: its dependencies and those of the
    projects it includes, as Gradle's runtime classpath has them, and the jars its file trees name. A version given by
    a variable that the build file defines as a string (def jnaVersion = '5.17.0') is that string."""
    deps, local = [], []
    seen = set()

    def read(project_dir):
        if project_dir in seen:
            return
        seen.add(project_dir)
        text = (project_dir / "build.gradle").read_text(encoding="utf-8")
        variables = dict(GRADLE_VARIABLE.findall(text))
        for line in text.splitlines():
            if line.strip().startswith("//"):
                continue
            line = re.sub(r"\$\{(\w+)\}|\$(\w+)",
                          lambda v: variables.get(v.group(1) or v.group(2), v.group(0)), line)
            if re.search(r"\$\{?\w+", line) and GRADLE_DEP.match(line):
                raise SystemExit(f"{project_dir / 'build.gradle'}: a dependency names a variable that the file does "
                                 f"not define as a string: {line.strip()}")
            m = GRADLE_DEP.match(line)
            if not m:
                continue
            conf = m.group(1)
            if conf == "compileOnly":
                continue
            scope = "test" if conf.startswith("test") else ("runtime" if conf.startswith("runtime") else "compile")
            if m.group(2):
                deps.append(maven.Dep(m.group(2), m.group(3), m.group(4), scope))
            elif m.group(5):
                parts = m.group(5).split(":")
                if len(parts) >= 3:
                    deps.append(maven.Dep(parts[0], parts[1], parts[2], scope))
            elif m.group(6):
                read((project_dir.parent / m.group(6)).resolve())
            elif m.group(7) and scope != "test":
                folder = (project_dir / m.group(7)).resolve()
                local.extend(sorted(folder.glob("*.jar")))

    read((src / project).resolve())
    return maven.Model("", project, "", "jar", project, "", "", [], {}, deps), local


def local_jar_coordinates(repo, path):
    """(group, artifact, version) of a jar of the build's lib folder: from the single pom.properties it holds, else
    from Maven Central's SHA-1 search; None when neither names it."""
    with zipfile.ZipFile(path) as z:
        props = [n for n in z.namelist() if re.fullmatch(r"META-INF/maven/[^/]+/[^/]+/pom\.properties", n)]
        poms = {}
        for n in props:
            p = read_props(z.read(n))
            poms[(p.get("groupId"), p.get("artifactId"))] = p.get("version")
        stem = re.sub(r"\.jar$", "", path.name)
        for (g, a), v in poms.items():
            if len(poms) == 1 or stem.startswith(a):
                pom = f"META-INF/maven/{g}/{a}/pom.xml"
                if pom in z.namelist():
                    repo.fallback_poms.setdefault((g, a, v), z.read(pom))
                return g, a, v
    return repo.search_sha1(path)


# ---------------------------------------------------------------------------------------------------------------
# License texts of a module.

# Modules whose POM names another repository than the one their code and tags are in.
REPOSITORY_OVERRIDES = {
    ("org.duckdb", "duckdb_jdbc"): "github.com/duckdb/duckdb-java",  # the POM names duckdb/duckdb, the database
    # older JFree POMs name only jfree.org; the code is in JFree's repositories on GitHub
    ("org.jfree", "jfreechart"): "github.com/jfree/jfreechart",
    ("jfree", "jfreechart"): "github.com/jfree/jfreechart",
    ("org.jfree", "jcommon"): "github.com/jfree/jcommon",
    ("jfree", "jcommon"): "github.com/jfree/jcommon",
}

# Modules whose repository's license files are not taken as their texts (package_of_module), so that the list names
# the licenses their POM gives by id: (group, artifact) -> why.
REPOSITORY_TEXTS_LEFT_OUT = {
    ("com.google.j2objc", "j2objc-annotations"):
        "the LICENSE at the root of google/j2objc is J2ObjC's, with the licenses of the third-party code of its "
        "translator and its JRE emulation; the sources of the annotations carry the Apache License 2.0 alone",
    ("com.github.pjfanning", "jersey-json"):
        "the LICENSE.html of its repository is the CDDL 1.1 and the GPL 2.0, the licenses its POM names, as HTML",
    ("com.github.albfernandez", "juniversalchardet"):
        "the LICENSE of its repository is the MPL 1.1, one of the three licenses its POM names, in an older wording "
        "(\"Section 3.2, 3.3, 3.4 and\" in 3.1, \"NPL\" in Exhibit A)",
}

# Modules whose tags do not carry their Maven version: the tag of a version.
TAG_OVERRIDES = {
    # protobuf-java 4.36.2 is protobuf release 36.2
    ("com.google.protobuf", "protobuf-java"): lambda v: "v" + v.split(".", 1)[1],
    # javassist 3.21.0-GA is rel_3_21_0_ga
    ("org.javassist", "javassist"): lambda v: "rel_" + re.sub(r"[.-]", "_", v).lower(),
}


def source_repo(*urls):
    """(host, owner/name) of the first GitHub or Bitbucket repository that {urls} name, or None."""
    for url in urls:
        m = re.search(r"(github\.com|bitbucket\.org)[/:]([\w.-]+)/([\w.-]+?)(?:\.git)?(?:[/#?].*)?$", url or "")
        if m:
            return m.group(1), f"{m.group(2)}/{m.group(3)}"
    return None


def github_repo(*urls):
    found = source_repo(*urls)
    return found[1] if found and found[0] == "github.com" else None


def gh_api(path, raw=False):
    cmd = ["gh", "api", path]
    if raw:
        cmd += ["-H", "Accept: application/vnd.github.raw"]
    try:
        out = subprocess.run(cmd, check=True, stdout=subprocess.PIPE, stderr=subprocess.DEVNULL)
    except (subprocess.CalledProcessError, OSError):
        return None
    return out.stdout


def http_get(url):
    import urllib.error
    import urllib.request
    request = urllib.request.Request(url, headers={"User-Agent": maven.USER_AGENT})
    try:
        with urllib.request.urlopen(request, timeout=120) as response:
            return response.read()
    except (urllib.error.URLError, TimeoutError):
        return None


_TAGS = {}
_REPO_TEXTS = {}


def repository_tags(host, slug):
    """The tags of the repository {slug} on {host}, from git ls-remote (public repositories need no login)."""
    if (host, slug) not in _TAGS:
        env = {**os.environ, "GIT_TERMINAL_PROMPT": "0"}
        try:
            out = subprocess.run(["git", "ls-remote", "--tags", f"https://{host}/{slug}.git"], check=True,
                                 stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, env=env, text=True,
                                 encoding="utf-8", timeout=600).stdout
        except (subprocess.CalledProcessError, subprocess.TimeoutExpired, OSError):
            out = ""
        _TAGS[(host, slug)] = [line.split("refs/tags/", 1)[1] for line in out.splitlines()
                               if "refs/tags/" in line and not line.endswith("^{}")]
    return _TAGS[(host, slug)]


PRERELEASE = re.compile(r"(?i)[-._]?(rc|beta|alpha|m|cr|snapshot|pre|dev)\.?\d*$")


def version_tag(host, slug, artifact, version, override=None):
    """The tag of {version} of {artifact} in the repository {slug}: {override} when given, else one of the usual
    forms, else the one tag (not a release candidate) that has the version as a whole token; None when there is
    none."""
    tags = repository_tags(host, slug)
    if not tags:
        return None
    if override:
        return override if override in tags else None
    name = slug.split("/")[1]
    versions = [version]
    plain = re.sub(r"[-.](jre|android|GA|Final|RELEASE)$", "", version)
    if plain != version:
        versions.append(plain)
    for v in versions:
        for tag in [f"v{v}", v, f"{artifact}-{v}", f"{artifact}-v{v}", f"{name}-{v}", f"{name}-v{v}",
                    f"release-{v}", f"release-{v.replace('.', '-')}", f"{artifact}-parent-{v}", f"parent-{v}",
                    f"r{v}", f"rel/{v}", f"v_{v}", f"{artifact}_{v.replace('.', '_')}",
                    f"{name}-{v.replace('.', '_')}"]:
            if tag in tags:
                return tag
    for v in versions:
        token = re.compile(r"(?<![\d.])" + re.escape(v) + r"(?![\d]|\.\d)")
        hits = [t for t in tags if token.search(t)]
        final = [t for t in hits if not PRERELEASE.search(t[token.search(t).end():])]
        if len(final) == 1:
            return final[0]
    return None


def repository_texts(host, slug, artifact, version, override=None):
    """(path, text) of the license files at the root of the repository {slug} on {host} at the tag of {version} (or,
    when the root has none, in a folder there named like one, as Kotlin keeps license/), and the tag; ([], None) when
    no tag of that version is found."""
    import json
    tag = version_tag(host, slug, artifact, version, override)
    if tag is None:
        return [], None
    if (host, slug, tag) in _REPO_TEXTS:
        return _REPO_TEXTS[(host, slug, tag)], tag

    def files(path):
        """(name, path, is_dir) of the entries of folder {path} at the tag."""
        if host == "github.com":
            listing = gh_api(f"repos/{slug}/contents/{path}?ref={tag}")
            try:
                return [(e["name"], e["path"], e["type"] == "dir") for e in json.loads(listing)] if listing else []
            except (ValueError, KeyError, TypeError):
                return []
        listing = http_get(f"https://api.bitbucket.org/2.0/repositories/{slug}/src/{tag}/{path}?pagelen=100")
        try:
            return [(e["path"].rsplit("/", 1)[-1], e["path"], e["type"] == "commit_directory")
                    for e in json.loads(listing)["values"]] if listing else []
        except (ValueError, KeyError, TypeError):
            return []

    def read(path):
        if host == "github.com":
            return gh_api(f"repos/{slug}/contents/{path}?ref={tag}", raw=True)
        return http_get(f"https://bitbucket.org/{slug}/raw/{tag}/{path}")

    root = files("")
    picked = [e for e in root if not e[2] and is_license_file(e[0])]
    if not picked:
        for d in root:
            if d[2] and is_license_file(d[0]):
                picked += [e for e in files(d[1]) if not e[2] and is_license_file(e[0])]
    out = []
    for _, path, _ in picked:
        data = read(path)
        if data and common.normalized(decode(data)):
            out.append((f"{host}/{slug}@{tag}/{path}", decode(data)))
    _REPO_TEXTS[(host, slug, tag)] = out
    return out, tag


# ---------------------------------------------------------------------------------------------------------------
# What no POM says, pinned here and checked.

# colt 1.2.0, whose POM names no license. Its site publishes its terms (license.html); its corejava.Format is under
# the LGPL 2.1 or later, whose text its distribution keeps; the distribution holds the source code of its classes.
COLT_VERSION = "1.2.0"
COLT_TERMS_URL = "https://dst.lbl.gov/ACSSoftware/colt/license.html"
COLT_TERMS_SHA256 = "7d5f2e1caaf23d0574a970d614a94f86b546f1bbd8db3462e9f32587eb0720a0"
COLT_ZIP_URL = "https://dst.lbl.gov/ACSSoftware/colt/colt-download/releases/colt-1.2.0.zip"
COLT_ZIP_SHA256 = "e00c9d22a1c7527af680ce9626ebb1acc99c95ea7b93cb1ae21032b43530f0c4"
COLT_LICENSE = ("LicenseRef-Colt (CERN notice; hep.aida: LGPL with a ban on military use; corejava: "
                "LGPL-2.1-or-later)")

# Third-party code inside a module, under another license than the module's, that the module's jar does not say: as a
# file of its repository names it at the tag of the module's version. (group, artifact) -> (GitHub repository, the
# file, [(the folder or file of the code there, what the jar holds of it: the package of the classes built from a
# folder, or the classes built from a file, its SPDX id, its text there)]). A part is listed when the file names its
# folder or file and the tool's jar holds classes of it. Kotlin's MathJVM.kt (package kotlin.math) compiles to the
# part MathKt__MathJVMKt of the facade class MathKt and to its private object Constants.
THIRD_PARTY_PARTS = {
    ("org.jetbrains.kotlin", "kotlin-stdlib"): ("JetBrains/kotlin", "license/README.md", [
        ("libraries/stdlib/src/kotlin/time", "kotlin/time/", "BSD-3-Clause",
         "license/third_party/threetenbp_license.txt"),
        ("libraries/stdlib/jvm/src/kotlin/util/MathJVM.kt",
         ("kotlin/math/MathKt__MathJVMKt.class", "kotlin/math/Constants.class"), "BSL-1.0",
         "license/third_party/boost_LICENSE.txt"),
    ]),
}
README_ENTRY = re.compile(r"- Path: (\S+)[ \t]*\n\s*- License: ([^\n]*)\n\s*- Origin: ([^\n]*)")

# okhttp 5 compiles the Public Suffix List (MPL-2.0) into PublicSuffixDatabase.list of its jar, with
# PublicSuffixListGenerator, from public_suffix_list.dat of its test resources; neither that file nor its NOTICE is in
# the jar. OkHttp's repository was square/okhttp, which GitHub now sends to lysine-dev/okhttp.
OKHTTP_REPO = "lysine-dev/okhttp"
OKHTTP_MODULES = [("com.squareup.okhttp3", "okhttp-jvm"), ("com.squareup.okhttp3", "okhttp")]
PUBLIC_SUFFIX_FOLDER = "okhttp3/internal/publicsuffix/"
PUBLIC_SUFFIX_RESOURCE = PUBLIC_SUFFIX_FOLDER + "PublicSuffixDatabase.list"
PUBLIC_SUFFIX_SOURCES = "okhttp/src/jvmTest/resources/okhttp3/internal/publicsuffix/"
PUBLIC_SUFFIX_REPO = "publicsuffix/list"
# okhttp 4 gzips the same compiled list into publicsuffixes.gz, beside a NOTICE of its own, from public_suffix_list.dat
# of okhttp/src/test/resources/, whose header names no VERSION or COMMIT of the list
PUBLIC_SUFFIX_GZ = PUBLIC_SUFFIX_FOLDER + "publicsuffixes.gz"
PUBLIC_SUFFIX_NOTICE = PUBLIC_SUFFIX_FOLDER + "NOTICE"
PUBLIC_SUFFIX_SOURCES_4 = "okhttp/src/test/resources/okhttp3/internal/publicsuffix/"

# What the list says of a library of programs (TOOL_CONFIG "programs") beside its row and texts, as its license or
# agreement requires: library -> [(words the note of the program's list must still hold, the common.Statement)].
# RawFileReader's license (its clause 3.3) asks whoever distributes it to have users agree not to redistribute it;
# ThermoRawFileParser's code is adapted and modified (the marking of changes of the Apache License 2.0).
PROGRAM_STATEMENTS = {
    "RawFileReader": [("RawFileReader reading tool", common.Statement(
        "restriction", "RawFileReader License 3.3",
        "As that license requires, users of FragPipe may not redistribute RawFileReader to others."))],
    "ThermoRawFileParser": [("Adapted and modified for batmass-io", common.Statement(
        "modified", "Apache-2.0 4(b)",
        "Code of its Writer/SpectrumWriter.cs and Writer/MzMlSpectrumWriter.cs, by CompOmics (Ghent University) and "
        "contributors, adapted and modified for batmass-io's BatmassIoThermo."))],
}

# Folders of the zip that are one vendor's product, under its own license files (FOLDER_PARTS lists the code of others
# it holds): folder -> (its name, a pattern whose groups in the name of a file of the folder give its version, its
# license, its homepage).
FOLDER_PRODUCTS = {"ext/bruker/": ("Bruker TDF-SDK", r"^timsdata-(\d+)-(\d+)-(\d+)\.dll$", "LicenseRef-Bruker-TDF-SDK",
                                   "https://www.bruker.com/")}

# Where the source code is of the libraries of programs (TOOL_CONFIG "programs") whose licenses ask for it: library ->
# (host, repository, tag). OpenMcdf's repository was ironfede/openmcdf, which GitHub now sends to openmcdf/openmcdf.
PROGRAM_SOURCES = {"OpenMcdf": ("github.com", "openmcdf/openmcdf", "v{version}")}

# Parent POMs that only a repository no POM of the build names has: (group, artifact, version) -> (url, sha256).
# psidev's ontology-manager and validator (dia-umpire's libs/) name master-pom 4, which is in EBI's repository.
PINNED_POMS = {
    ("psidev.psi.tools", "master-pom", "4"): (
        "https://www.ebi.ac.uk/Tools/maven/repos/content/repositories/pst-release/psidev/psi/tools/master-pom/4/"
        "master-pom-4.pom", "7d3a19acc5c0e84486cd676b552ceeb11f24de454cb4443cb71043900ac5e0d9"),
}

# Texts named by where they are read (pinned_text): ("github", repository, ref, path[, part]) a file of a GitHub
# repository; ("archive", url, sha256, member[, part]) a file of an archive, checked against its sha256; ("sources",
# path, part) a file of the module's -sources.jar; ("module", (group, artifact, version), entry) a file of another
# module's jar; ("fragpipe", id) the text FragPipe keeps in license-texts/; ("transcribed", url, sha256, id) the text
# FragPipe keeps in license-texts/ of a document that is no text (a PDF), which must still have that sha256;
# ("literal", name) a text of this file (LITERAL_TEXTS); ("apache",) the Apache License 2.0 of APACHE_TEXT_URL. A part
# "head" or "tail" is the first or last /* */ comment of the file, without its comment marks; a part (first, last) is
# those lines of the file, the notice of a file that holds more than its notice (javastat's readme).
XPP3_ARCHIVE = ("https://web.archive.org/web/20040306175329id_/http://www.extreme.indiana.edu:80/dist/java-repository/"
                "xpp3/distributions/xpp3-1.1.3.4d_b4_src.tgz",
                "3838d8e6dbf1f94b502bdd9550a28f14684f59c1d02dc537f3d1eee702cc80cc")
JAVAML_ARCHIVE = ("https://downloads.sourceforge.net/project/java-ml/java-ml/0.1.5/javaml-0.1.5.zip",
                  "a37ea2b0f0acfbc8a982163529c59d1232e7f3aefb76178fb4b8b468cc26355e")
JAVASTAT_ARCHIVE = ("https://downloads.sourceforge.net/project/javastat/javastat_statgraphics/"
                    "javastat_statgraphics_beta1.4/javastat_statgraphics_beta1.4.00.zip",
                    "25182c5e2589f6e80849a15c95df2be2129dadb1967cb5b2637814bfd06af293")
JFREECHART_1012_ARCHIVE = ("https://downloads.sourceforge.net/project/jfreechart/1.%20JFreeChart/1.0.12/"
                           "jfreechart-1.0.12.zip",
                           "fc42f2b3d2115c06fc279b499bd6495f8932b70daba6be62a393c23a93f4426d")
# The technology license from Sun to Doug Lea for the JDK code in util.concurrent, a PDF that the POM of
# concurrent:concurrent links; license-texts/LicenseRef-Sun-util-concurrent.txt is its text.
SUN_UTIL_CONCURRENT = ("https://gee.cs.oswego.edu/dl/classes/EDU/oswego/cs/dl/util/sun-u.c.license.pdf",
                       "b518711aa4c956978c78616a8ebd0410581bb56abbeb01fd51d6993f1aaa5739")

# Texts no file holds alone. Unimod's notice is the comment at the head of Unimod's unimod.xml; its unimod.obo carries
# none.
LITERAL_TEXTS = {
    "UNIMOD_NOTICE": "Copyright (C) 2002-2006 Unimod; this information may be copied, distributed and/or\n"
                     "modified under certain conditions, but it comes WITHOUT ANY WARRANTY; see the\n"
                     "accompanying Design Science License for more details",
}

# Modules whose POM names no license, or another one than their files give: (group, artifact) -> (version, license,
# texts, the archive member (url, sha256, member) the module's jar must be byte for byte, or None, where the source
# code is, why). A version other than the one pinned fails.
LICENSE_OVERRIDES = {
    ("com.sun.xml.bind.jaxb", "isorelax"): (
        "20090621", "MIT",
        [("sources", "org/iso_relax/dispatcher/SchemaProvider.java", "head"),
         ("sources", "org/iso_relax/dispatcher/Dispatcher.java", "head"),
         ("sources", "org/iso_relax/dispatcher/IslandSchema.java", "head"),
         ("module", ("isorelax", "isorelax", "20030108"), "COPYING.txt")],
        None, "",
        "its POM declares no license. It is a build of ISO-RELAX (package org.iso_relax): files of its -sources.jar "
        "carry the MIT License under three copyright lines, and ISO-RELAX's own release, isorelax:isorelax 20030108, "
        "keeps the MIT License with the project's copyright line as COPYING.txt. All four are given here."),
    ("net.java.dev.msv", "xsdlib"): (
        "2022.7", "BSD-3-Clause-Sun AND Apache-1.1",
        [("github", "xmlark/msv", "msv-2022.7", "docs/xsdlib/license.txt"),
         ("github", "xmlark/msv", "msv-2022.7", "docs/xsdlib/Apache-LICENSE-1.1.txt")],
        None, "",
        "its POM names the license \"BSD\". docs/xsdlib/README.md of github.com/xmlark/msv at msv-2022.7 says that "
        "most of its code is under docs/xsdlib/license.txt there (the terms of BSD-3-Clause-Sun; its copyright line "
        "reads \"2002-@@YEAR@@ Sun Microsystems, Inc.\"), and the code taken from Apache (package "
        "com.sun.msv.datatype.regexp) under the Apache Software License 1.1. Both texts are given here."),
    ("xmlpull", "xmlpull"): (
        "1.1.3.4d_b4_min", "LicenseRef-Public-Domain AND LicenseRef-Indiana-University-Extreme-Lab-1.1.1 AND xpp",
        [("archive", *XPP3_ARCHIVE, "xpp3-1.1.3.4d_b4/src/java/api/LICENSE.txt"),
         ("archive", *XPP3_ARCHIVE, "xpp3-1.1.3.4d_b4/LICENSE.txt"),
         ("archive", *XPP3_ARCHIVE, "xpp3-1.1.3.4d_b4/src/java/mxp1_min/org/xmlpull/mxp1/MXParser.java", "tail")],
        (*XPP3_ARCHIVE, "xpp3-1.1.3.4d_b4/xpp3-1.1.3.4d_b4_min.jar"), "",
        "its POM names the license \"Public Domain\", the terms of the XMLPULL API (package org.xmlpull.v1). The jar "
        "is byte for byte xpp3-1.1.3.4d_b4_min.jar of XPP3's 1.1.3.4d_b4 source release (xpp3-1.1.3.4d_b4_src.tgz of "
        "www.extreme.indiana.edu, as the Internet Archive keeps it), so it also holds XPP3's MXParser (package "
        "org.xmlpull.mxp1). That release gives the API's terms in src/java/api/LICENSE.txt and the Indiana University "
        "Extreme! Lab Software License 1.1.1 in LICENSE.txt; MXParser.java ends with version 1.2 of that license, "
        "which matches SPDX's template of the XPP License (xpp). All three are given here."),
    ("", "javaml"): (
        "0.1.5", "GPL-2.0-or-later",
        [("archive", *JAVAML_ARCHIVE, "javaml-0.1.5/license.txt")],
        (*JAVAML_ARCHIVE, "javaml-0.1.5/javaml-0.1.5.jar"), JAVAML_ARCHIVE[0],
        "a jar of the build's libs/ folder (packages libsvm, net.sf.javaml, nz.ac.waikato), is byte for byte "
        "javaml-0.1.5.jar of Java-ML's 0.1.5 release. Every .java file of javaml-0.1.5-src.zip in that release says it "
        "is under the GNU GPL version 2 or later, and the release's license.txt, given here, is the GPL 2.0."),
    ("", "javastat"): (
        "beta1.4", "GPL-3.0-only AND GPL-2.0-or-later",
        [("archive", *JAVASTAT_ARCHIVE, "javastat_statgraphics_beta1.4.00/readme", (1, 11)),
         ("archive", *JAVASTAT_ARCHIVE, "javastat_statgraphics_beta1.4.00/license.txt"),
         ("archive", *JAVASTAT_ARCHIVE, "javastat_statgraphics_beta1.4.00/src/javastat/util/StatRandom.java", 1),
         ("fragpipe", "GPL-2.0")],
        None, JAVASTAT_ARCHIVE[0],
        "a jar of the build's libs/ folder (package javastat, with JSci and Jama), is Wen Hsiang Wei's JavaStat (Tunghai "
        "University), beta 1.4: it holds the 58 javastat classes of javastat_statgraphics_1.4.jar of the "
        "javastat_statgraphics_beta1.4.00 release on SourceForge (by name; both jars were built on 2010-02-04, 17 of "
        "the classes byte for byte the same) and five more (javastat.algorithm, four of javastat.probability). The "
        "release's readme says it \"is licensed under the terms of the GNU General Public License (GPL)\" and names "
        "no version; the copy it includes (license.txt) is the GPL 3.0, so the list names GPL-3.0-only, as it names the version a license's own text gives when a "
        "module's files name none (MODULE_LICENSE_NAMES). Its javastat.util.StatRandom is based on DistLib (Copyright "
        "(C) 1998 Ross Ihaka), under the GPL version 2 or later. The notice of the readme (its lines 1 to 11: the "
        "copyright line and the sentence that names the GPL; the rest is documentation and a change log), "
        "license.txt, StatRandom's notice of DistLib and the GPL 2.0 are given."),
    ("concurrent", "concurrent"): (
        "1.3.4", "LicenseRef-Public-Domain AND LicenseRef-Sun-util-concurrent",
        [("fragpipe", "LicenseRef-Public-Domain"),
         ("transcribed", *SUN_UTIL_CONCURRENT, "LicenseRef-Sun-util-concurrent"),
         ("sources", "EDU/oswego/cs/dl/util/concurrent/CopyOnWriteArrayList.java", "head"),
         ("sources", "EDU/oswego/cs/dl/util/concurrent/ConcurrentHashMap.java", "head")],
        None, "",
        "Doug Lea's util.concurrent. Its POM names the license \"Public domain, Sun Microsoystems\" and says: \"All "
        "classes are released to the public domain ... Portions of the CopyOnWriteArrayList and ConcurrentReaderHashMap "
        "classes are adapted from Sun JDK source code. These are copyright of Sun Microsystems, Inc, and are used with "
        "their kind permission\", under the technology license from Sun to Doug Lea it links (" + SUN_UTIL_CONCURRENT[0]
        + ", checked against its sha256), which asks that redistributions carry Sun's copyright notice, that license "
        "and its disclaimers. Its -sources.jar says that CopyOnWriteArrayList (from JDK 1.2's ArrayList.java), "
        "ConcurrentHashMap and ConcurrentReaderHashMap (from JDK 1.2's HashMap.java and Hashtable.java) are adapted "
        "from Sun's code, \"Copyright 1997 by Sun Microsystems, Inc.\"; the notices of CopyOnWriteArrayList.java and "
        "ConcurrentHashMap.java (that of ConcurrentReaderHashMap.java is the same) and the text of Sun's license are "
        "given. The rest of the package is in the public domain."),
    ("com.github.rwl", "optimization"): (
        "1.3", "LicenseRef-Public-Domain (corejava.Console: Sun's notice of 1996, for non-commercial use)",
        [("fragpipe", "LicenseRef-Public-Domain"),
         ("sources", "optimization/Uncmin_f77.java", "head"),
         ("sources", "corejava/Console.java", "head")],
        None, "",
        "its POM names the license \"Custom FPL License\" (\"Public domain with no warranty\", "
        "http://www1.fpl.fs.fed.us/optimization.html). Its packages optimization and linear_algebra are Steve "
        "Verrill's (USDA Forest Products Laboratory) translations of public-domain FORTRAN routines (UNCMIN, MINPACK, "
        "FMIN, ZEROIN, BLAS), which the head of each translated file says are in the public domain, as a US "
        "government employee made them on official time, with a disclaimer of warranties; that of Uncmin_f77.java is "
        "given. The module also holds corejava.Console of Gary Cornell and Cay S. Horstmann's Core Java, \"Copyright "
        "(C) 1996 Sun Microsystems Inc.\", whose notice, given here, permits use, copying, modification and "
        "distribution only \"for NON-COMMERCIAL purposes and without fee\"."),
    ("jfree", "jfreechart"): (
        "1.0.12", "LGPL-2.1-or-later",
        [("archive", *JFREECHART_1012_ARCHIVE, "jfreechart-1.0.12/licence-LGPL.txt"),
         ("archive", *JFREECHART_1012_ARCHIVE, "jfreechart-1.0.12/source/org/jfree/chart/renderer/xy/"
                                               "XYSplineRenderer.java", "head")],
        (*JFREECHART_1012_ARCHIVE, "jfreechart-1.0.12/lib/jfreechart-1.0.12.jar"), JFREECHART_1012_ARCHIVE[0],
        "its POM names the license \"GNU Lesser General Public Licence\". Its jar is byte for byte "
        "lib/jfreechart-1.0.12.jar of JFreeChart's 1.0.12 release on SourceForge (" + JFREECHART_1012_ARCHIVE[0]
        + "), which holds its source code; the heads of its source files say it is under the LGPL version 2.1 or "
        "(at your option) any later version. The release's licence-LGPL.txt and the head of "
        "XYSplineRenderer.java are given."),
}

# Modules that a module shades into its jar, under other names, without all of their license files: (group, artifact) ->
# [(the module shaded, its packages and where the jar moves them, the SPDX ids its code adds, what they are, whose
# copyright lines the list gives when its texts lack them)]. Its version is the one the module's POM (or, when that
# names none, the pom.xml its jar keeps) gives; every class of the moved packages in the tool's jar must be one of that
# module's jar, and its license files are the texts.
# An entry may also name texts to give when the shaded module's jar holds none (see XPP3_ARCHIVE; a "sources" text is
# read from its -sources.jar), with what they are.
SHADED_RIGHTS = re.compile(r"Copyright (?:\([cC]\) )?[^()]+")
MSV_CORE_PACKAGES = ["reader", "grammar", "verifier", "relaxns", "scanner", "writer", "util", "driver"]
SHADED_MODULES = {
    ("com.fasterxml.woodstox", "woodstox-core"): [
        (("net.java.dev.msv", "msv-core"),
         {f"com/sun/msv/{p}/": f"com/ctc/wstx/shaded/msv_core/{p}/" for p in MSV_CORE_PACKAGES},
         ["BSD-3-Clause-Sun"], "msv-core is under docs/core/license.txt of github.com/xmlark/msv (BSD-3-Clause-Sun, "
                               "Copyright (c) 2001-2009 Sun Microsystems, Inc.)",
         [("github", "xmlark/msv", "msv-2022.7", "docs/core/license.txt")],
         "docs/core/license.txt of github.com/xmlark/msv at msv-2022.7"),
        (("relaxngDatatype", "relaxngDatatype"),
         {"org/relaxng/datatype/": "com/ctc/wstx/shaded/msv/relaxng_datatype/"},
         ["BSD-3-Clause"], "relaxngDatatype is under the BSD license that heads its source files (Copyright (c) 2001, "
                           "Thai Open Source Software Center Ltd)",
         [("sources", "org/relaxng/datatype/helpers/DatatypeLibraryLoader.java", "head")],
         "the head of org/relaxng/datatype/helpers/DatatypeLibraryLoader.java of its -sources.jar"),
    ],
    ("org.apache.parquet", "parquet-column"): [
        (("it.unimi.dsi", "fastutil"), {"it/unimi/dsi/": "shaded/parquet/it/unimi/dsi/"}, ["Apache-2.0"],
         "fastutil is under the Apache License 2.0 (Copyright (C) 2002-2020 Sebastiano Vigna), as the LICENSE of "
         "parquet-column also says"),
    ],
    ("com.fasterxml.jackson.core", "jackson-core"): [
        (("ch.randelshofer", "fastdoubleparser"),
         {"ch/randelshofer/fastdoubleparser/": "com/fasterxml/jackson/core/io/doubleparser/"}, ["MIT", "BSD-2-Clause"],
         "The LICENSE of fastdoubleparser is the MIT License (Copyright (c) 2023 Werner Randelshofer), and its NOTICE "
         "names code derived from fast_float and fast_double_parser (Apache-2.0) and from bigint (BSD-2-Clause)"),
    ],
    ("org.apache.parquet", "parquet-format-structures"): [
        (("org.apache.thrift", "libthrift"), {"org/apache/thrift/": "shaded/parquet/org/apache/thrift/"},
         ["Apache-2.0"], "libthrift is Apache Thrift, under the Apache License 2.0"),
    ],
}

# Third-party code in a module's own sources whose notice its jar does not carry: (group, artifact) -> [part]: the
# package of its classes ("package"), the file of the -sources.jar whose first comment is its notice ("file"; every
# other .java file of the package but package-info.java must start with the same comment), its SPDX id ("license") and
# name ("words"), words the notice must hold ("says"), what the code is ("what"), and texts given with the notice
# ("texts", see XPP3_ARCHIVE).
# A part with "only" covers that one class of the package (and its inner classes), not every file of it; one whose
# notice has no SPDX id has "license" None and names it in words ("named"), after the module's license. A part with
# "comment" n (counted from 0) takes the file's n-th /* */ comment as its notice, not its first.
SOURCE_PARTS = {
    ("commons-codec", "commons-codec"): [
        {"package": "org/apache/commons/codec/digest/", "only": "PureJavaCrc32C",
         "file": "org/apache/commons/codec/digest/PureJavaCrc32C.java", "comment": 1,
         "license": None, "named": "PureJavaCrc32C: Intel Corporation's notice, \"the BSD license\"",
         "words": "BSD license (the notice does not say which BSD license)",
         # 1.15 spells it "Intel Corportation"
         "says": "Some portions of this file Copyright (c) 2004-2006 Intel Corpor", "texts": [],
         "what": "in part Intel Corporation's code (Copyright (c) 2004-2006 Intel Corporation), copied from Apache "
                 "Hadoop"},
    ],
    ("com.madgag", "animated-gif-lib"): [
        {"package": "com/madgag/gif/fmsware/", "only": "NeuQuant", "file": "com/madgag/gif/fmsware/NeuQuant.java",
         "license": None, "named": "NeuQuant: Anthony Dekker's notice", "words": "notice of Anthony Dekker",
         "says": "with the only requirement being that this copyright notice remain intact", "texts": [],
         "what": "NeuQuant, Anthony Dekker's neural-net colour quantization (Copyright (c) 1994 Anthony Dekker), as "
                 "K. Weiner ported it to Java"},
    ],
    ("com.fasterxml.jackson.core", "jackson-core"): [
        {"package": "com/fasterxml/jackson/core/io/schubfach/",
         "file": "com/fasterxml/jackson/core/io/schubfach/DoubleToDecimal.java", "license": "MIT",
         "words": "MIT License", "says": "Permission is hereby granted, free of charge", "texts": [],
         "what": "Schubfach, by Raffaello Giulietti"},
    ],
    ("com.google.code.findbugs", "jsr305"): [
        {"package": "javax/annotation/concurrent/", "file": "javax/annotation/concurrent/GuardedBy.java",
         "license": "CC-BY-2.5", "words": "Creative Commons Attribution License 2.5",
         "says": "Released under the Creative Commons Attribution License (http://creativecommons.org/licenses/by/2.5)",
         "texts": [("fragpipe", "CC-BY-2.5")],
         "what": "the annotations GuardedBy, Immutable, NotThreadSafe and ThreadSafe of Brian Goetz "
                 "(http://www.jcip.net)"},
    ],
    ("org.jfree", "jfreechart"): [
        {"package": "org/jfree/data/json/impl/", "file": "org/jfree/data/json/impl/JSONValue.java",
         "license": "Apache-2.0", "words": "Apache License 2.0",
         "says": "originates from the JSON.simple project by FangYidong<fangyidong@yahoo.com.cn>: "
                 "https://code.google.com/p/json-simple/ which is licensed under the Apache Software License version "
                 "2.0. It has been modified locally",
         "texts": [("apache",)],
         "what": "code of JSON.simple, by Fang Yidong (https://code.google.com/p/json-simple/), modified"},
    ],
}

# Files of a module's jar that carry its copyright line although they are no license file by the rules of
# Licenses.isJarLicenseText: (group, artifact) -> entries. Each must be in the module's jar.
EXTRA_JAR_TEXTS = {
    ("org.eclipse.collections", "eclipse-collections"): ["about.html"],
    ("org.eclipse.collections", "eclipse-collections-api"): ["about.html"],
}

# grpc-netty-shaded moves Netty into io/grpc/netty/shaded/ of its jar and names Netty's version and commit in
# META-INF/io.grpc.netty.shaded.io.netty.versions.properties; neither Netty's NOTICE.txt nor its license/ texts are in
# the jar. Each part that NOTICE.txt says Netty "contains" or is "statically linked against", by its license/ text:
# (its SPDX id, the classes, or the native libraries by a part of their name, of the jar that hold it). A part not
# here fails; one the jar holds none of is left out.
NETTY_MODULE = ("io.grpc", "grpc-netty-shaded")
NETTY_PREFIX = "io/grpc/netty/shaded/"
NETTY_VERSIONS = "META-INF/io.grpc.netty.shaded.io.netty.versions.properties"
NETTY_PARTS = {
    "license/LICENSE.jsr166y.txt": ("LicenseRef-Public-Domain", ["io/netty/util/internal/ThreadLocalRandom.class"]),
    "license/LICENSE.base64.txt": ("LicenseRef-Public-Domain", ["io/netty/handler/codec/base64/Base64.class"]),
    "license/LICENSE.webbit.txt": ("BSD-3-Clause",
                                   ["io/netty/handler/codec/http/websocketx/WebSocket08FrameDecoder.class"]),
    "license/LICENSE.slf4j.txt": ("MIT", ["io/netty/util/internal/logging/MessageFormatter.class"]),
    "license/NOTICE.harmony.txt": ("Apache-2.0", ["io/netty/util/NetUtil.class"]),
    "license/LICENSE.harmony.txt": ("Apache-2.0", ["io/netty/util/NetUtil.class"]),
    "license/LICENSE.jbzip2.txt": ("MIT", ["io/netty/handler/codec/compression/Bzip2BlockCompressor.class"]),
    "license/LICENSE.libdivsufsort.txt": ("MIT", ["io/netty/handler/codec/compression/Bzip2DivSufSort.class"]),
    "license/LICENSE.jctools.txt": ("Apache-2.0",
                                    ["io/netty/util/internal/shaded/org/jctools/queues/MpscArrayQueue.class"]),
    "license/LICENSE.jfastlz.txt": ("MIT", ["io/netty/handler/codec/compression/FastLz.class"]),
    "license/LICENSE.protobuf.txt": ("BSD-3-Clause",
                                     ["io/netty/handler/codec/protobuf/ProtobufVarint32FrameDecoder.class"]),
    "license/LICENSE.hpack.txt": ("Apache-2.0", ["io/netty/handler/codec/http2/HpackDecoder.class"]),
    "license/LICENSE.hyper-hpack.txt": ("MIT", ["io/netty/handler/codec/http2/HpackHuffmanDecoder.class"]),
    "license/LICENSE.nghttp2-hpack.txt": ("MIT", ["io/netty/handler/codec/http2/HpackHuffmanDecoder.class"]),
    "license/LICENSE.commons-lang.txt": ("Apache-2.0", ["io/netty/util/AsciiString.class",
                                                        "io/netty/handler/codec/http/HttpUtil.class"]),
    "license/LICENSE.mvn-wrapper.txt": ("Apache-2.0", []),  # the build's scripts, in no jar
    "license/LICENSE.dnsinfo.txt": ("APSL-2.0", ["netty_resolver_dns_native_macos"]),
    "license/LICENSE.quiche.txt": ("BSD-2-Clause", ["netty_quiche"]),
    "license/LICENSE.boringssl.txt": ("Apache-2.0", ["netty_tcnative"]),
}

# The netty-tcnative natives of grpc-netty-shaded (META-INF/native/<prefix>netty_tcnative_<platform>): those of
# io.netty:netty-tcnative-boringssl-static, of the version grpc-java's gradle/libs.versions.toml names at the tag of
# grpc's version, renamed. Each must be byte for byte the native of that module's jar for the platform. They link
# BoringSSL and Apache APR statically; APR's version is the Apr-Version of those jars' manifests, and its texts are
# those of APR's release archive, checked against the sha256 that netty-tcnative-parent's POM gives.
GRPC_REPO = "grpc/grpc-java"
TCNATIVE = ("io.netty", "netty-tcnative-boringssl-static")
APR_ARCHIVE_URL = "https://archive.apache.org/dist/apr/apr-{version}.tar.gz"

# zstd-jni and snappy-java compile third-party C and C++ code into their natives, and their jars carry none of its
# texts. zstd-jni <zstd version>-<n> builds src/main/native of its repository (zstd's lib, with zstd's LICENSE and
# COPYING, and divsufsort.c of libdivsufsort, MIT, Yuta Mori). snappy-java builds Snappy and BitShuffle (its Makefile:
# bitshuffle_core.c and iochain.c, no LZ4) of the versions org/xerial/snappy/VERSION of its jar names; but its jar also
# carries natives of earlier builds, of older Snappy. A native of an earlier build names the Snappy it was built from in
# its paths (SNAPPY_BUILT); the stripped natives of the jar's own build name none (1.1.10.7). A native holds BitShuffle
# when it names BitShuffleNative. Snappy's COPYING carries the same BSD terms
# (Copyright 2011, Google Inc.) since 2011; later versions only add a note on their benchmark data.
ZSTD_JNI = ("com.github.luben", "zstd-jni")
SNAPPY_JAVA = ("org.xerial.snappy", "snappy-java")
SNAPPY_VERSION_FILE = "org/xerial/snappy/VERSION"
SNAPPY_BUILT = re.compile(rb"target/snappy-(\d+\.\d+\.\d+)/")
SNAPPY_BITSHUFFLE = b"BitShuffleNative"

# DuckDB's JDBC driver builds its native library from src/duckdb and src/jni of github.com/duckdb/duckdb-java at the
# tag of its version: DuckDB of the version and commit that src/duckdb/src/function/table/version/pragma_version.cpp
# names, with the third-party code DuckDB keeps in third_party/ and the extensions it builds in (icu with ICU,
# jemalloc). That folder keeps no license files; they are those of github.com/duckdb/duckdb at the tag of that version.
# Every vendored folder of the tag must be here: folder of src/duckdb -> (name, license, its texts). A text is a file of
# duckdb/duckdb at the tag (a path), or a notice of a file of src/duckdb that the folder's license files leave out:
# ("head", path), its first /* */ comment, or ("lines", path, words), the run of // comment lines that starts at the
# line holding {words}. hyperloglog/LICENSE is the MIT License of Art.sy, Inc., whose code the folder no longer holds:
# its hyperloglog.cpp and sds.cpp are hyperloglog.c and sds.c of Redis, under the notices at their heads. re2's
# util/rune.cc (and util/utf.h) is Plan 9's libutf, whose notice must be included in all copies. zstd's dict/
# divsufsort.cpp is libdivsufsort-lite (MIT); concurrentqueue's lightweightsemaphore.h holds Jeff Preshing's semaphore
# (zlib); vergesort's detail/insertion_sort.h and log2.h are pdqsort of 2015 (zlib, as their heads say).
DUCKDB_MODULE = ("org.duckdb", "duckdb_jdbc")
DUCKDB_VERSION_FILE = "src/duckdb/src/function/table/version/pragma_version.cpp"
DUCKDB_PARTS = {
    "third_party/brotli": ("Brotli", "MIT", ["third_party/brotli/LICENSE"]),
    "third_party/concurrentqueue": ("concurrentqueue", "(BSD-2-Clause OR BSL-1.0) AND Zlib",
                                    ["third_party/concurrentqueue/LICENSE",
                                     ("lines", "third_party/concurrentqueue/lightweightsemaphore.h",
                                      "Copyright (c) 2015 Jeff Preshing")]),
    "third_party/fast_float": ("fast_float", "MIT", ["third_party/fast_float/LICENSE"]),
    "third_party/fastpforlib": ("FastPFor", "Apache-2.0", ["third_party/fastpforlib/LICENSE"]),
    "third_party/fmt": ("fmt", "MIT", ["third_party/fmt/LICENSE"]),
    "third_party/fsst": ("FSST", "MIT", ["third_party/fsst/LICENSE"]),
    "third_party/httplib": ("cpp-httplib", "MIT", ["third_party/httplib/LICENSE"]),
    "third_party/hyperloglog": ("HyperLogLog of Redis", "BSD-3-Clause",
                                [("head", "third_party/hyperloglog/hyperloglog.cpp"),
                                 ("head", "third_party/hyperloglog/sds.cpp")]),
    "third_party/jaro_winkler": ("jaro_winkler", "MIT", ["third_party/jaro_winkler/LICENSE"]),
    "third_party/libpg_query": ("libpg_query", "BSD-3-Clause AND PostgreSQL", ["third_party/libpg_query/LICENSE"]),
    "third_party/lz4": ("LZ4", "BSD-2-Clause", ["third_party/lz4/LICENSE"]),
    "third_party/mbedtls": ("Mbed TLS", "Apache-2.0 OR GPL-2.0-or-later", ["third_party/mbedtls/LICENSE"]),
    "third_party/miniz": ("miniz", "MIT", ["third_party/miniz/LICENSE"]),
    "third_party/parquet": ("Apache Parquet", "Apache-2.0", ["third_party/parquet/LICENSE"]),
    "third_party/pcg": ("PCG", "MIT", ["third_party/pcg/LICENSE"]),
    "third_party/pdqsort": ("pdqsort", "Zlib", ["third_party/pdqsort/LICENSE"]),
    "third_party/re2": ("RE2", "BSD-3-Clause (and the notice of Lucent Technologies that its util/rune.cc carries)",
                        ["third_party/re2/LICENSE", ("head", "third_party/re2/util/rune.cc")]),
    "third_party/ska_sort": ("ska_sort", "BSL-1.0", ["third_party/ska_sort/LICENSE"]),
    "third_party/skiplist": ("skiplist", "MIT", ["third_party/skiplist/LICENSE"]),
    "third_party/snappy": ("Snappy", "BSD-3-Clause", ["third_party/snappy/LICENSE"]),
    "third_party/tdigest": ("t-digest", "Apache-2.0", ["third_party/tdigest/LICENSE", "third_party/tdigest/NOTICES"]),
    "third_party/thrift": ("Apache Thrift", "Apache-2.0", ["third_party/thrift/thrift/LICENSE"]),
    "third_party/utf8proc": ("utf8proc", "MIT (and the Unicode terms its LICENSE gives)",
                             ["third_party/utf8proc/LICENSE"]),
    "third_party/vergesort": ("vergesort", "MIT AND Zlib",
                              ["third_party/vergesort/LICENSE",
                               ("head", "third_party/vergesort/detail/insertion_sort.h")]),
    "third_party/yyjson": ("yyjson", "MIT", ["third_party/yyjson/LICENSE"]),
    "third_party/zstd": ("Zstandard", "BSD-3-Clause AND MIT",
                         ["third_party/zstd/LICENSE", ("head", "third_party/zstd/dict/divsufsort.cpp")]),
    "extension/icu/third_party/icu": ("ICU", "Unicode-DFS-2016 AND ICU (and the parts its LICENSE names)",
                                      ["extension/icu/third_party/icu/LICENSE"]),
    "extension/jemalloc/jemalloc": ("jemalloc", "BSD-2-Clause", ["extension/jemalloc/jemalloc/LICENSE"]),
}
# The LICENSE of fast_float in DuckDB names no copyright holder, nor does its fast_float.h: they are upstream's
# LICENSE-MIT as first added (May 2021), before "Copyright (c) 2021 The fast_float authors" was added to it (October
# 2021). The list gives upstream's copyright line (DUCKDB_FAST_FLOAT_RIGHTS) before the folder's LICENSE; a LICENSE
# that names one fails.
DUCKDB_FAST_FLOAT = "third_party/fast_float"
DUCKDB_FAST_FLOAT_RIGHTS = "Copyright (c) 2021 The fast_float authors"
# blob.cpp's base64 functions are adapted from tomykaira's gist (MIT): its first revision (2016), whose Base64.h carries
# the MIT License with "Copyright (c) 2016 tomykaira".
TOMYKAIRA_GIST = ("https://gist.github.com/tomykaira/f0fd86b6c73063283afe550bc5d77594/archive/"
                  "7d5a89229a525452e37504976a73c35fbaf2fe4d.zip",
                  "08c94b8d16b3eb612a9c686ad04bd94b7dadaf63fd145f436cd5c5bbab88b2cf",
                  "f0fd86b6c73063283afe550bc5d77594-7d5a89229a525452e37504976a73c35fbaf2fe4d/Base64.h")
# Third-party code in files of src/duckdb outside those folders, each listed as a package of its own: its name,
# version, license, homepage, its files (of src/duckdb), what each of them must say, its texts (as pinned_text reads
# them, or ("head" | "lines", ...) as above), and a text of another release that must be the same, (repository, path,
# ref). The ADBC driver manager and headers are generated from Apache Arrow ADBC (API 1.1.0), and the nanoarrow files
# are Apache Arrow nanoarrow; which releases is not recorded, and the NOTICE.txt of each is the same in every release
# of the two tags given. merge_sort_tree.hpp carries the MIT License of salesforce.com, and checksum.cpp and
# types/hash.cpp hold the hash of robin-hood-hashing 3.11.5, whose LICENSE they name.
DUCKDB_FILES = [
    ("Apache Arrow ADBC", "", "Apache-2.0", "https://arrow.apache.org/adbc/",
     ["src/common/adbc/driver_manager.cpp", "src/include/duckdb/common/adbc/adbc.h",
      "src/include/duckdb/common/adbc/adbc-init.hpp", "src/include/duckdb/common/adbc/driver_manager.h",
      "src/include/duckdb/common/adbc/options.h"],
     ["Licensed to the Apache Software Foundation (ASF)"],
     [("fragpipe", "Apache-2.0"), ("github", "apache/arrow-adbc", "apache-arrow-adbc-0.1.0", "NOTICE.txt")],
     ("apache/arrow-adbc", "NOTICE.txt", "apache-arrow-adbc-21")),
    ("Apache Arrow nanoarrow", "", "Apache-2.0", "https://arrow.apache.org/nanoarrow/",
     ["src/common/adbc/nanoarrow/allocator.cpp", "src/common/adbc/nanoarrow/metadata.cpp",
      "src/common/adbc/nanoarrow/schema.cpp", "src/include/duckdb/common/arrow/nanoarrow/nanoarrow.h"],
     ["Licensed to the Apache Software Foundation (ASF)"],
     [("fragpipe", "Apache-2.0"),
      ("github", "apache/arrow-nanoarrow", "apache-arrow-nanoarrow-0.1.0", "NOTICE.txt")],
     ("apache/arrow-nanoarrow", "NOTICE.txt", "apache-arrow-nanoarrow-0.9.0")),
    ("merge-sort-tree of salesforce.com", "", "MIT", "",
     ["src/include/duckdb/execution/merge_sort_tree.hpp"], ["Copyright 2022 salesforce.com, inc."],
     [("lines", "src/include/duckdb/execution/merge_sort_tree.hpp", "Copyright 2022 salesforce.com, inc.")], None),
    ("base64 of tomykaira", "", "MIT", "https://gist.github.com/tomykaira/f0fd86b6c73063283afe550bc5d77594",
     ["src/common/types/blob.cpp"], ["adapted from https://gist.github.com/tomykaira/f0fd86b6c73063283afe550bc5d77594"],
     [("archive", *TOMYKAIRA_GIST, "head")], None),
    ("robin-hood-hashing", "3.11.5", "MIT", "https://github.com/martinus/robin-hood-hashing",
     ["src/common/checksum.cpp", "src/common/types/hash.cpp"],
     ["Copyright (c) 2018-2021 Martin Ankerl", "robin-hood-hashing/blob/3.11.5/LICENSE"],
     [("github", "martinus/robin-hood-hashing", "3.11.5", "LICENSE")], None),
]
# Every other file of src/duckdb outside the vendored folders, and of src/jni, is searched for license notices and
# credits (DUCKDB_MARK, in its comments); one that has some must be in DUCKDB_FILES or here: file -> (how it is treated,
# what it says). "none": no notice is owed (DuckDB's own code, a paper, a specification, public domain, or code whose
# license waives its notices in object form); "covered": the notice is given with another package of the list;
# "unlisted": code of others that is not listed as a package, whether it needs a notice not decided: the list credits it
# with a statement of the module (duckdb_packages). A file here that no longer has one fails, as does one of
# DUCKDB_FILES that no longer says what it must.
DUCKDB_CREDITS = {
    "extension/core_functions/include/core_functions/aggregate/sum_helpers.hpp":
        ("none", "its integer summation cites a paper (Gubner et al.), no code"),
    "extension/json/json_multi_file_info.cpp": ("none", "\"Taken from CSV header_detection.cpp\", a file of DuckDB"),
    "src/common/crypto/md5.cpp":
        ("none", "MD5 code that Colin Plumb put in the public domain, by way of the SQLite test library"),
    "src/include/duckdb/common/arrow/appender/union_data.hpp":
        ("none", "\"Based on\" the union layout of Arrow's columnar format specification, a document"),
    "src/include/duckdb/common/vector_operations/unary_executor.hpp":
        ("none", "\"copied from TernaryExecutor\", code of DuckDB"),
    "src/include/duckdb/function/lambda_functions.hpp": ("none", "\"taken from args\", about DuckDB's own code"),
    "src/include/duckdb/common/shared_ptr.hpp":
        ("none", "two type traits \"taken from\" libc++ of the LLVM project (Apache-2.0 WITH LLVM-exception, whose "
                 "exception lets portions embedded in object code be redistributed without its notices)"),
    "src/common/types/hyperloglog.cpp":
        ("covered", "HLLSigma and HLLTau \"taken from redis code\" (hyperloglog.c of Redis, given with HyperLogLog "
                    "of Redis)"),
    "src/function/scalar/operator/multiply.cpp":
        ("covered", "interval multiplication \"taken from Postgres\" (timestamp.c, under the PostgreSQL License, whose "
                    "copyright lines and text are given with libpg_query)"),
    "src/include/duckdb/common/sort/duckdb_pdqsort.hpp":
        ("covered", "a copy of pdqsort, Copyright (c) 2021 Orson Peters (given with pdqsort)"),
    "src/storage/compression/bitpacking.cpp": ("covered", "DeltaDecode \"based on\" FastPFor (listed as FastPFor)"),
    "extension/parquet/parquet_writer.cpp": ("unlisted", "validation code \"adapted from\" Apache Impala (Apache-2.0)"),
    "src/common/local_file_system.cpp":
        ("unlisted", "a conversion of Windows FILETIME to Unix time \"adapted from\" a Stack Overflow answer"),
    "src/common/string_util.cpp":
        ("unlisted", "LevenshteinDistance \"adapted from\" Wikibooks (CC BY-SA)"),
    "src/common/types/hugeint.cpp":
        ("unlisted", "DivMod and Multiply \"adapted from\" calccrypto/uint128_t (MIT, Jason Lee)"),
    "src/include/duckdb/common/types.hpp":
        ("unlisted", "the PhysicalType enumeration \"taken from arrow's type.h\" (Apache Arrow, Apache-2.0)"),
}
DUCKDB_MARK = re.compile(r"(?i)copyright|\(c\)\s*\d{4}|\blicen[cs]e[ds]?\b|SPDX|permission is hereby granted|"
                         r"redistribution and use|public domain|\b(?:adapted|taken|ported|copied|borrowed) from\b|"
                         r"\bbased on https?://")
# C and C++ tokens that hide comment marks: raw strings, string and character literals; and the comments.
C_TOKENS = re.compile(r'R"([^(\s"\\]*)\(.*?\)\1"|//[^\n]*|/\*.*?\*/|"(?:\\.|[^"\\\n])*"|\'(?:\\.|[^\'\\\n])*\'', re.S)
# libpg_query is PostgreSQL's parser, under the PostgreSQL License, which its folder keeps no text of: the file whose
# PostgreSQL copyright lines are given, with license-texts/PostgreSQL.txt.
DUCKDB_POSTGRES = ("third_party/libpg_query", "third_party/libpg_query/src_backend_parser_scan.cpp")
POSTGRES_COPYRIGHT = re.compile(r"^\W*(Portions Copyright \(c\) [^\n]*)$", re.M)
# The extensions src/duckdb holds; one more fails, as its vendored code would go unlisted.
DUCKDB_EXTENSIONS = {"core_functions", "icu", "jemalloc", "json", "parquet"}
# The CMakeLists.txt of duckdb-java builds jemalloc into the library only when the compiler is not MSVC (Windows).
DUCKDB_JEMALLOC = "extension/jemalloc/jemalloc"
DUCKDB_JEMALLOC_RULE = re.compile(r"if\(MSVC\)\s*list\(APPEND DUCKDB_SRC_FILES duckdb_java\.def\)\s*else\(\)\s*"
                                  r"list\(APPEND DUCKDB_SRC_FILES \$\{JEMALLOC_SRC_FILES\}\)\s*endif\(\)")

# Windows natives (PE files, whatever their names) built with MinGW-w64 are statically linked against the MinGW-w64
# runtime: its pseudo-relocation code (mingw-w64-crt/crt/pseudo-reloc.c) puts MINGW_MARK in each. Its notices are
# COPYING.MinGW-w64-runtime.txt of mingw-w64, which is the same in every release from MINGW_TAGS[0] to MINGW_TAGS[1]
# (it changed in October 2025), so whichever of them built a native; FragPipe keeps it as
# license-texts/LicenseRef-MinGW-w64-runtime.txt, which must be that file. A native that names MinGW-w64 or winpthreads
# without the mark fails, so that nothing goes unlisted. One that names winpthreads (WINPTHREADS_MARKS) lists it too,
# with its COPYING (WINPTHREADS_COPYING). One that holds GCC's libstdc++
# (LIBSTDCXX_MARKS) lists it too, of the GCC version its ".ident" strings name, with COPYING3 and COPYING.RUNTIME of
# GCC at that version, and so does one that holds code of GCC's runtime library libgcc (LIBGCC_MARKS: its stack probe,
# libgcc/config/i386/cygwin.S, and crtbegin's frame registration, libgcc/config/i386/cygming-crtbegin.c), of the
# version of the GCC that linked it (the last ".ident" string, of crtend.o). Stripped
# natives may hold libgcc code without these names; they are not listed.
MINGW_MARK = b"Mingw-w64 runtime failure:"
MINGW_OTHER_MARKS = [b"mingw-w64-crt", b"MinGW-W64", b"Built by MSYS2"]
WINPTHREADS_MARKS = [b"winpthreads", b"libwinpthread"]
# winpthreads' license, MIT and Lockless Inc.'s BSD-3-Clause, the same from mingw-w64 v3.0.0 to v13.0.0 (MINGW_TAGS)
WINPTHREADS_COPYING = "mingw-w64-libraries/winpthreads/COPYING"
MINGW_REPO = "mingw-w64/mingw-w64"
MINGW_COPYING = "COPYING.MinGW-w64-runtime/COPYING.MinGW-w64-runtime.txt"
MINGW_TAGS = ("v3.0.0", "v13.0.0")
MINGW_TEXT = "LicenseRef-MinGW-w64-runtime"
LIBSTDCXX_MARKS = [b"__gnu_cxx::__concurrence_lock_error", b"basic_string::_M_create"]
LIBGCC_MARKS = [b"___chkstk_ms", b"__gcc_register_frame"]
GCC_REPO = "gcc-mirror/gcc"
COMPILER_STRINGS = re.compile(rb"GCC: \([^)\x00]*\) \d+(?:\.\d+)+|COMPILER=clang-\d+(?:\.\d+)+")


def is_pe(data):
    """Whether {data} is a Windows program or library (a PE file)."""
    if data[:2] != b"MZ" or len(data) < 0x40:
        return False
    offset = int.from_bytes(data[0x3c:0x40], "little")
    return data[offset:offset + 4] == b"PE\x00\x00"


# Guava compiles the Public Suffix List (MPL-2.0) into com.google.thirdparty.publicsuffix.PublicSuffixPatterns, a
# generated file of its repository that names neither the list's version nor its license.
GUAVA_MODULE = ("com.google.guava", "guava")
GUAVA_PSL_CLASS = "com/google/thirdparty/publicsuffix/PublicSuffixPatterns.class"
GUAVA_PSL_SOURCE = "guava/src/com/google/thirdparty/publicsuffix/PublicSuffixPatterns.java"

# javastat (dia-umpire's libs/) holds JSci of the version its JSci/Bundle.properties names. JSci's releases on
# SourceForge are 0.90, 1.2 and 2; the LICENSE of 1.2 (JSci/LICENSE of JSci.zip) is the GNU LGPL 2.1.
JSCI_HOST = ("", "javastat")
JSCI_ARCHIVE = ("https://downloads.sourceforge.net/project/jsci/JSci/v1.2%20for%20Java%201.3%20or%20higher/JSci.zip",
                "6950535c50964e567a40f4daabc514430ccfaa9a346618d0659092b84dd86e34")

# Nesvilab modules whose license is not decided, listed for the third-party code known to be in them: (group,
# artifact) -> (a class the tool's jar must hold, the part: its name, license, homepage and texts, and what is known).
# Isotope's precise.IsotopeDistribution holds code of IsotopeDistribution.java of ProteomicsLibrary, and its
# utils.Utils code of IsotopeDistribution.java and Statistics.java (getIsotopeCharge adapts getIsotopeCorrectionNum and
# holds a copy of calPearsonCorrelationCoefficient): Apache-2.0, Copyright 2018-2019 The Hong Kong University of
# Science and Technology; the repository keeps no NOTICE.
PROTEOMICS_LIBRARY = ("fcyu/ProteomicsLibrary", "7258d67759a870d95f0e0051840e15a637dfac15")
INTERIM_NESVILAB = {
    ("io.github.fcyu", "Isotope"): (
        ("precise/IsotopeDistribution.class", "utils/Utils.class"),
        ("ProteomicsLibrary", "Apache-2.0", "https://github.com/fcyu/ProteomicsLibrary",
         [("github", *PROTEOMICS_LIBRARY, "src/main/java/ProteomicsLibrary/IsotopeDistribution.java", "head"),
          ("github", *PROTEOMICS_LIBRARY, "src/main/java/ProteomicsLibrary/Statistics.java", "head"),
          ("github", *PROTEOMICS_LIBRARY, "LICENSE")]),
        "its license is not decided. Its precise.IsotopeDistribution and utils.Utils hold code of "
        "src/main/java/ProteomicsLibrary/IsotopeDistribution.java and src/main/java/ProteomicsLibrary/Statistics.java "
        "of github.com/fcyu/ProteomicsLibrary (commit 7258d67759a8), which are under the Apache License 2.0, "
        "Copyright 2018-2019 The Hong Kong University of Science and Technology. That code is listed here as "
        "ProteomicsLibrary, with the notice both files carry and the repository's LICENSE."),
}

# Third-party code in the files of a folder of the zip that the files there do not name: folder -> [part], each part
# with its name, the file that holds it and the byte strings that show it (each zip's file must hold them), another
# file that does not show them (each zip's must not), its license, homepage, texts, and where its source code is. A
# part with a "platform" is in the zips of that platform only: their file must hold
# the strings, and the "lacks" file of the other zips must not; it is listed for that platform's packages only. Its
# "version" is given only where the files show it. The license files beside them must not name the part (its "names",
# else its name), but for those of "named_in", which must.
LIBLZF_ARCHIVE = ("http://dist.schmorp.de/liblzf/liblzf-3.6.tar.gz",
                  "9c5de01f7b9ccae40c3f619d26a7abec9986c06c36d260c179cedd04b89fb46a")
FOLDER_PARTS = {
    "ext/bruker/": [
        {"name": "{fmt}", "files": [("libtimsdata-5-0-3.so", [b"_ZN3fmt3v10"]),
                                    ("timsdata-5-0-3.dll", [b"@v10@fmt@@"])],
         "license": "MIT", "url": "https://github.com/fmtlib/fmt",
         "texts": [("github", "fmtlib/fmt", "10.2.1", "LICENSE")], "source": ""},

        {"name": "liblzf", "file": "libtimsdata-5-0-3.so", "holds": [b"lzf_d.c", b"lzf_decompress"],
         "lacks": ("timsdata-5-0-3.dll", [b"lzf_d.c", b"lzf_decompress"]),
         "license": "BSD-2-Clause OR GPL-2.0-or-later", "url": "http://software.schmorp.de/pkg/liblzf.html",
         "texts": [("archive", *LIBLZF_ARCHIVE, "liblzf-3.6/LICENSE"),
                   ("archive", *LIBLZF_ARCHIVE, "liblzf-3.6/lzf_d.c", "head")],
         "source": ""},
        {"name": "Eigen", "file": "libtimsdata-5-0-3.so", "holds": [b"_ZN5Eigen8internal"],
         "lacks": ("timsdata-5-0-3.dll", [b"Eigen"]),
         "license": "MPL-2.0", "url": "https://eigen.tuxfamily.org/", "texts": [("fragpipe", "MPL-2.0")],
         "source": "https://gitlab.com/libeigen/eigen"},
    ],
    # BatmassIoThermoServer of the Linux zips is a single-file .NET application whose host is the .NET runtime's own,
    # built on Ubuntu 18.04 (its .comment); the .NET runtime's THIRD-PARTY-NOTICES.TXT beside it is all that is given
    # for that host.
    "ext/thermo/": [
        {"name": "LTTng-UST public header lttng/tracepoint.h", "names": "LTTng", "file": "BatmassIoThermoServer",
         "holds": [b"liblttng-ust-tracepoint.so.0", b"tracepoint_register_lib",
                   b"GCC: (Ubuntu 7.5.0-3ubuntu1~18.04) 7.5.0"],
         "lacks": ("BatmassIoThermoServer.exe", [b"liblttng-ust-tracepoint.so.0", b"tracepoint_register_lib"]),
         "platform": "linux", "license": "MIT", "url": "https://lttng.org/",
         "texts": [("github", "lttng/lttng-ust", "v2.10.1", "include/lttng/tracepoint.h", "head")], "source": ""},
        {"name": "libunwind", "file": "BatmassIoThermoServer",
         "holds": [b"/usr/lib/debug/.build-id/", b"10.0.14+0427b9ab"],
         "lacks": ("BatmassIoThermoServer.exe", [b"/usr/lib/debug/.build-id/"]),
         "platform": "linux", "version": "1.8.0", "named_in": ["THIRD-PARTY-NOTICES.TXT"], "license": "MIT",
         "url": "https://github.com/libunwind/libunwind",
         "texts": [("github", "dotnet/runtime", "v10.0.14", "src/native/external/libunwind/src/elfxx.c", "head")],
         "source": "https://github.com/dotnet/runtime/tree/v10.0.14/src/native/external/libunwind"},
    ],
}


def pinned_file(work, url, sha256, name):
    """The path of {url}, downloaded into {work} as {name} and checked against {sha256}."""
    path = maven.fetch_url(url, Path(work) / "pinned" / name)
    if path is None:
        raise SystemExit(f"{url}: not found")
    digest = hashlib.sha256(path.read_bytes()).hexdigest()
    if digest != sha256:
        raise SystemExit(f"{url}: sha256 {digest}, but third_party_licenses/jar.py pins {sha256}")
    return path


def github_bytes(slug, ref, path):
    """The bytes of {path} in the GitHub repository {slug} at {ref}; fails when there is none."""
    data = gh_api(f"repos/{slug}/contents/{path}?ref={ref}", raw=True)
    if data is None:
        raise SystemExit(f"github.com/{slug}: found no {path} at {ref}")
    return data


def colt_terms_text(page):
    """The "Colt License Agreement" section of colt's license.html {page}, as plain text: a paragraph a block, the
    quoted terms indented."""
    m = re.search(r'<a name="Colt License Agreement"><strong>(.*?)</strong>.*?<blockquote>(.*?)</blockquote></td>',
                  decode(page), re.S)
    if not m:
        raise SystemExit(f"{COLT_TERMS_URL}: found no Colt License Agreement section")
    lines, depth = [m.group(1), ""], 0
    for token in re.split(r"(</?blockquote>|</?p>)", m.group(2)):
        if token in ("<blockquote>", "</blockquote>", "<p>", "</p>"):
            depth += {"<blockquote>": 1, "</blockquote>": -1}.get(token, 0)
            lines.append("")
            continue
        for line in html.unescape(re.sub(r"<[^>]+>", "", token)).splitlines():
            if line.strip():
                lines.append("    " * depth + line.strip())
    return re.sub(r"\n{3,}", "\n\n", "\n".join(lines)).strip("\n")


def colt_package(repo, c, version, scans):
    """colt, whose POM names no license: its published terms and the LGPL 2.1 of its corejava class, with its
    distribution as the source code of its classes, which must be those the tool's jar holds, byte for byte."""
    if version != COLT_VERSION:
        raise SystemExit(f"colt:colt {version}: third_party_licenses/jar.py knows the terms and source of colt "
                         f"{COLT_VERSION} only; check {COLT_TERMS_URL} for {version} and update COLT_*")
    if not c.classes:
        raise SystemExit(f"colt:colt {version}: found no jar of it to tell its classes in the tool's jar")
    page = pinned_file(repo.work.parent, COLT_TERMS_URL, COLT_TERMS_SHA256, "colt-license.html")
    archive = pinned_file(repo.work.parent, COLT_ZIP_URL, COLT_ZIP_SHA256, COLT_ZIP_URL.rsplit("/", 1)[1])
    with zipfile.ZipFile(archive) as z:
        with zipfile.ZipFile(io.BytesIO(z.read("colt/lib/colt.jar"))) as jar:
            distributed, _ = class_entries(jar)
        lgpl = decode(z.read("colt/doc/licenses/corejava.LICENSE.txt"))
    differ = sorted({n for scan in scans for n, crc in scan.classes.items()
                     if n in c.classes and distributed.get(n) != crc})
    if differ:
        raise SystemExit(f"colt:colt {version}: {len(differ)} of its classes in the jar (such as {differ[0]}) are not "
                         f"those of colt/lib/colt.jar in {COLT_ZIP_URL}, so that is not their source")
    return common.Package(module_name(*c.key), version, COLT_LICENSE, "https://dst.lbl.gov/ACSSoftware/colt/",
                          [colt_terms_text(page.read_bytes()), lgpl], COLT_ZIP_URL)


def third_party_parts(key, version, scans):
    """(SPDX ids, texts) of the parts of THIRD_PARTY_PARTS that module {key} {version} holds in the tool's jar, each
    text after the copyright line of the part's origin in the file when the text lacks it."""
    slug, named_in, parts = THIRD_PARTY_PARTS[key]
    tag = version_tag("github.com", slug, key[1], version)
    if tag is None:
        raise SystemExit(f"{module_name(*key)} {version}: found no tag of github.com/{slug} for it, to read "
                         f"{named_in} at")
    readme = decode(github_bytes(slug, tag, named_in))
    entries = {m.group(1).rstrip("/"): (m.group(2), m.group(3)) for m in README_ENTRY.finditer(readme)}
    ids, texts = [], []
    for folder, built, spdx, text_path in parts:
        if folder not in readme:
            continue
        if folder not in entries or text_path not in entries[folder][0]:
            raise SystemExit(f"{named_in} of github.com/{slug} at {tag} names {folder}, but not with the text "
                             f"{text_path} that THIRD_PARTY_PARTS of third_party_licenses/jar.py expects; check what "
                             f"it says and update THIRD_PARTY_PARTS")
        if isinstance(built, str):
            classes = {n for scan in scans for n in scan.classes if n.startswith(built)}
        else:
            classes = {n for scan in scans for n in scan.classes if n in built}
        if not classes:
            continue
        ids.append(spdx)
        text = decode(github_bytes(slug, tag, text_path))
        origin = entries[folder][1]
        rights = origin[origin.find("Copyright"):].strip().rstrip(".") if "Copyright" in origin else ""
        if rights and " ".join(rights.split()) not in " ".join(text.split()):
            text = rights + "\n\n" + text
        texts.append(text)
    return ids, texts


def compiled_public_suffixes(dat):
    """What okhttp's PublicSuffixListGenerator makes of the Public Suffix List {dat}: its rules, then its exception
    rules without the "!", each set sorted bytewise with a line end after each rule and its byte count before it."""
    rules, exceptions = set(), set()
    for line in dat.decode("utf-8").split("\n"):
        line = line.rstrip("\r")
        if not line.strip() or line.startswith("//"):
            continue
        rule = line.encode("utf-8")
        if rule.startswith(b"!"):
            exceptions.add(rule[1:])
        else:
            rules.add(rule)
    out = b""
    for group in (rules, exceptions):
        out += sum(len(r) + 1 for r in group).to_bytes(4, "big") + b"".join(r + b"\n" for r in sorted(group))
    return out


def public_suffix_packages(scans):
    """The Public Suffix List that okhttp compiles into the jars {scans}, as a package of its own: its source is
    public_suffix_list.dat of okhttp's repository at the tag of okhttp's version, which must compile to the file the
    jar holds, byte for byte (okhttp 4's after gunzip)."""
    found = {}
    for scan in scans:
        held = sorted(n for n in scan.files if n.startswith(PUBLIC_SUFFIX_FOLDER))
        if not held:
            continue
        okhttp = [(k, scan.modules[k]) for k in OKHTTP_MODULES if k in scan.modules]
        if not okhttp:
            raise SystemExit(f"{scan.jar_name} holds {', '.join(held)}, but no okhttp module is found in it")
        key, version = okhttp[0]
        if held == [PUBLIC_SUFFIX_RESOURCE]:
            resource, sources = PUBLIC_SUFFIX_RESOURCE, PUBLIC_SUFFIX_SOURCES
        elif held == [PUBLIC_SUFFIX_NOTICE, PUBLIC_SUFFIX_GZ]:
            resource, sources = PUBLIC_SUFFIX_GZ, PUBLIC_SUFFIX_SOURCES_4
        else:
            raise SystemExit(f"{scan.jar_name} holds {', '.join(held)} of {module_name(*key)} {version}; "
                             f"third_party_licenses/jar.py knows only {PUBLIC_SUFFIX_RESOURCE} of okhttp 5 and "
                             f"{PUBLIC_SUFFIX_GZ} with its NOTICE of okhttp 4, so say in public_suffix_packages() what "
                             f"these are compiled from")
        with zipfile.ZipFile(scan.path) as z:
            compiled = z.read(resource)
            jar_notice = decode(z.read(PUBLIC_SUFFIX_NOTICE)) if resource == PUBLIC_SUFFIX_GZ else None
        if jar_notice is not None:
            compiled = gzip.decompress(compiled)
        if (key, version) in found:
            if compiled != found[(key, version)][0]:
                raise SystemExit(f"the jars hold different {resource} of {module_name(*key)} {version}")
            continue
        tag = version_tag("github.com", OKHTTP_REPO, "okhttp", version)
        if tag is None:
            raise SystemExit(f"{module_name(*key)} {version}: found no tag of github.com/{OKHTTP_REPO} for it")
        dat_path = sources + "public_suffix_list.dat"
        dat = github_bytes(OKHTTP_REPO, tag, dat_path)
        if compiled_public_suffixes(dat) != compiled:
            raise SystemExit(f"{resource} of {module_name(*key)} {version} in {scan.jar_name} is not what "
                             f"{dat_path} of github.com/{OKHTTP_REPO} at {tag} compiles to, so that is not its source")
        source = f"https://github.com/{OKHTTP_REPO}/blob/{tag}/{dat_path}"
        name = f"Public Suffix List (in {key[1]} {version})"
        if jar_notice is not None:
            # the list's own license is MPL-2.0 by its id; the jar's NOTICE says so
            package = common.Package(name, "", "MPL-2.0", "https://publicsuffix.org/", [jar_notice], source)
            found[(key, version)] = (compiled, package)
            continue
        header = dat.decode("utf-8")
        list_version = re.search(r"^// VERSION: (\S+)", header, re.M)
        commit = re.search(r"^// COMMIT: ([0-9a-f]{40})\b", header, re.M)
        if not list_version or not commit:
            raise SystemExit(f"{dat_path} of github.com/{OKHTTP_REPO} at {tag} names no VERSION and COMMIT of the "
                             f"Public Suffix List, whose LICENSE is read at that commit")
        notice = decode(github_bytes(OKHTTP_REPO, tag, sources + "NOTICE"))
        mpl = decode(github_bytes(PUBLIC_SUFFIX_REPO, commit.group(1), "LICENSE"))
        package = common.Package(name, list_version.group(1), "MPL-2.0", "https://publicsuffix.org/", [notice, mpl],
                                 source)
        found[(key, version)] = (compiled, package)
    return [package for _, package in found.values()]


# okhttp 5 compiles Unicode's IDNA Mapping Table (UTS #46) into okhttp3/internal/idn/IdnaMappingTableInstanceKt of its
# jar, with GenerateIdnaMappingTableCode (the task generateIdnaMappingTable of okhttp/build.gradle.kts), from
# IdnaMappingTable.txt of its okhttp-idna-mapping-table module; the jar holds neither that file nor Unicode's terms.
IDNA_CLASS = "okhttp3/internal/idn/IdnaMappingTableInstanceKt.class"
IDNA_TABLE = "okhttp-idna-mapping-table/src/main/resources/okhttp3/internal/idna/IdnaMappingTable.txt"
IDNA_BUILD = ("okhttp/build.gradle.kts", "generateIdnaMappingTable")


def idna_packages(tool, scans):
    """The IDNA Mapping Table of Unicode that okhttp compiles into the jars {scans}, as a package of its own: its source
    is IDNA_TABLE of okhttp's repository at the tag of okhttp's version."""
    found = {}
    for scan in scans:
        if IDNA_CLASS not in scan.classes:
            continue
        okhttp = [(k, scan.modules[k]) for k in OKHTTP_MODULES if k in scan.modules]
        if not okhttp:
            raise SystemExit(f"{scan.jar_name} holds {IDNA_CLASS}, but no okhttp module is found in it")
        key, version = okhttp[0]
        if (key, version) in found:
            continue
        tag = version_tag("github.com", OKHTTP_REPO, "okhttp", version)
        if tag is None:
            raise SystemExit(f"{module_name(*key)} {version}: found no tag of github.com/{OKHTTP_REPO} for it")
        if IDNA_BUILD[1].encode() not in github_bytes(OKHTTP_REPO, tag, IDNA_BUILD[0]):
            raise SystemExit(f"{IDNA_BUILD[0]} of github.com/{OKHTTP_REPO} at {tag} no longer has the task "
                             f"{IDNA_BUILD[1]}, which IDNA_BUILD of third_party_licenses/jar.py says builds "
                             f"{IDNA_CLASS} from {IDNA_TABLE}")
        table = decode(github_bytes(OKHTTP_REPO, tag, IDNA_TABLE))
        header = []
        for line in table.split("\n"):
            if not line.startswith("#"):
                break
            header.append(line[1:].strip())
        table_version = re.search(r"^Version: (\S+)", "\n".join(header), re.M)
        copyright_ = next((h for h in header if h.startswith("©") or h.lower().startswith("copyright")), None)
        if not table_version or not copyright_:
            raise SystemExit(f"{IDNA_TABLE} of github.com/{OKHTTP_REPO} at {tag} names no Version or copyright line in "
                             f"its header")
        terms = "\n".join(h for h in header[:header.index("Unicode IDNA Compatible Preprocessing for UTS #46")]
                          if h and not h.startswith(("IdnaMappingTable.txt", "Date:"))) \
            if "Unicode IDNA Compatible Preprocessing for UTS #46" in header else copyright_
        found[(key, version)] = common.Package(
            f"Unicode IDNA Mapping Table (in {key[1]} {version})", table_version.group(1), "Unicode-3.0",
            "https://www.unicode.org/reports/tr46/",
            [terms + "\n", pinned_text(tool, None, ("fragpipe", "Unicode-3.0"))],
            f"https://github.com/{OKHTTP_REPO}/blob/{tag}/{IDNA_TABLE}")
    return list(found.values())


def git_blob_sha1(data):
    return hashlib.sha1(b"blob %d\x00" % len(data) + data).hexdigest()


def note_rights(note):
    """The copyright lines of the note {note} of a library of a list (TOOL_CONFIG "programs"): its sentences that are
    copyright lines, each with the "All rights reserved." that follows it, without a closing "(its package)"."""
    sentences = re.split(r"(?<=\.)\s+(?=[A-Z©(])", note)
    out = []
    for i, sentence in enumerate(sentences):
        if common.copyright_line(sentence) and not sentence.lower().startswith("all rights reserved"):
            line = sentence
            if i + 1 < len(sentences) and sentences[i + 1].lower().startswith("all rights reserved"):
                line += " " + sentences[i + 1]
            out.append(re.sub(r"\s*\(its package\)\.?$", "", line).rstrip("."))
    return out


# Files that the folder of programs of a zip (TOOL_CONFIG "programs") held before the repository that builds them stopped
# keeping them, and that its zips made before then still hold: the list of what the programs bundle, which this list
# gives now, and the standard texts in licenses/ that it named by file (batmass-io's ext/thermo up to 1.38.7). The
# package of FragPipe leaves the list out, and holds "Same as license-texts/<id>.txt." in place of each text
# (Licenses.zipTexts).
SUPERSEDED_PROGRAM_FILES = re.compile(r"(?i)[^/]*3RD-PARTY-LICENSES[^/]*|licenses/[^/]+")


def program_packages(tool, work, scans, folder, spec):
    """The libraries of the programs in {folder} of the release zips (TOOL_CONFIG "programs"), as the list of the
    component that builds them gives them, with the copyright lines of the list's notes that their texts lack, where
    the license is of one whose license is a document of the zip, and PROGRAM_STATEMENTS; and what the list was read
    from."""
    component, kept_in, list_path = spec
    manifest = json.loads((tool.repo_root / "components.json").read_text(encoding="utf-8"))
    builder = common.Tool.of(manifest, component, tool.repo_root)
    slug, commit = builder.github_repo, builder.commit
    if not slug or not commit:
        raise SystemExit(f"{tool.name}: components.json pins no commit of a GitHub repository of {component}, whose "
                         f"{kept_in} must match {folder} of the zip")
    where = f"{kept_in} of github.com/{slug} at commit {commit[:12]}, the commit components.json pins for {component}"
    # the files of the folder and of its subfolders, by their paths below it
    kept, folders = {}, [""]
    while folders:
        sub = folders.pop()
        listing = gh_api(f"repos/{slug}/contents/{(kept_in + sub).rstrip('/')}?ref={commit}")
        if listing is None:
            raise SystemExit(f"github.com/{slug}: found no {kept_in + sub} at {commit}")
        for e in json.loads(listing):
            if e["type"] == "file":
                kept[sub + e["name"]] = e
            elif e["type"] == "dir":
                folders.append(sub + e["name"] + "/")

    # Every file of the folder, in every zip, must be the repository's, byte for byte.
    digests = {}
    for asset in sorted({s.asset for s in scans}, key=lambda a: a.name):
        with zipfile.ZipFile(tool.zip(asset, work)) as z:
            for info in z.infolist():
                if info.is_dir() or not info.filename.startswith(folder):
                    continue
                name = info.filename[len(folder):]
                data = z.read(info)
                entry = kept.get(name)
                if entry is None and SUPERSEDED_PROGRAM_FILES.fullmatch(name):
                    continue
                same = entry is not None and git_blob_sha1(data) == entry["sha"]
                if entry is not None and not same and entry["size"] < 1024:
                    pointer = decode(github_bytes(slug, commit, kept_in + name))
                    oid = re.search(r"^oid sha256:([0-9a-f]{64})$", pointer, re.M)
                    size = re.search(r"^size (\d+)$", pointer, re.M)
                    same = bool(oid and size and oid.group(1) == hashlib.sha256(data).hexdigest()
                                and int(size.group(1)) == len(data))
                if not same:
                    raise SystemExit(f"{asset.name}: {info.filename} is not the file of {where}, so the list there of "
                                     f"what the programs bundle, {list_path}, may not describe it")
                digests[info.filename] = hashlib.sha256(data).hexdigest()

    listed = tomllib.loads(decode(github_bytes(slug, commit, list_path)))
    packages = []
    for lib in listed.get("library", []):
        texts, documents = [], []
        for key in lib.get("texts", []):
            text = listed.get("text", {}).get(key) or {}
            if not text.get("url") or not text.get("sha256"):
                raise SystemExit(f"{list_path} of github.com/{slug} at {commit[:12]}: text {key} has no url and "
                                 f"sha256")
            data = http_get(text["url"])
            if data is None:
                raise SystemExit(f"{text['url']}: not found")
            if hashlib.sha256(data).hexdigest() != text["sha256"]:
                raise SystemExit(f"{text['url']}: sha256 differs from the one {list_path} of github.com/{slug} gives")
            if b"\x00" not in data:
                texts.append(decode(data))
                continue
            # a document, not a text: the zip must hold it
            copies = sorted(n for n, d in digests.items() if d == text["sha256"])
            if not copies:
                raise SystemExit(f"{text['url']} ({text.get('title', key)}) is a document, not a text, and {folder} of "
                                 f"the zip holds no copy of it")
            documents.append(copies[0])
        name = f"{lib['name']} ({folder.rstrip('/')})"
        version = lib.get("version", "")
        source = ""
        if common.needs_source(lib.get("license")):
            if lib["name"] not in PROGRAM_SOURCES:
                raise SystemExit(f"{name} {version} is under {lib.get('license')}, which asks for its source code; "
                                 f"say where it is in PROGRAM_SOURCES of third_party_licenses/jar.py")
            host, repo_slug, tag = PROGRAM_SOURCES[lib["name"]]
            tag = tag.format(version=version)
            if tag not in repository_tags(host, repo_slug):
                raise SystemExit(f"https://{host}/{repo_slug} has no tag {tag}, for the source code of {name} {version}")
            source = f"https://{host}/{repo_slug}/tree/{tag}"
        # the id of the license, without the remark the list may add to it ("LicenseRef-RawFileReader (not open source)")
        license_ = re.sub(r"^(LicenseRef-[\w.-]+)\s+\([^()]*\)$", r"\1", lib.get("license") or "") or lib.get("license")
        package = common.Package(name, version, license_, lib.get("source", ""), texts, source)
        # the copyright lines that the list's note gives and its texts do not, before its first text (else said)
        said = " ".join(lib.get("note", "").split())
        held_text = " ".join(" ".join(texts).split())
        rights = [r for r in note_rights(said) if r not in held_text]
        if rights and texts:
            package.texts[0] = "\n".join(rights) + "\n\n" + package.texts[0]
        if rights and not texts:  # its copyright lines, which no text of the list gives
            package.statements.append(common.Statement(
                "notice", f"{lib.get('license') or 'its license'}: the copyright notice every copy carries",
                " ".join(r + "." for r in rights)))
        if documents:
            package.statements.append(common.Statement(
                "license", f"{lib.get('license') or 'its license'}, a document whose text the list does not give",
                f"Its license is the document {' and '.join(documents)} in {tool.name}'s folder."))
        for words, statement in PROGRAM_STATEMENTS.get(lib["name"], ()):
            if words not in said:
                raise SystemExit(f"the note of {lib['name']} in {list_path} of github.com/{slug} no longer says "
                                 f"\"{words}\"; check PROGRAM_STATEMENTS of third_party_licenses/jar.py")
            package.statements.append(statement)
        packages.append(package)
    return packages, f"{list_path} of {slug} at commit {commit[:12]}"


# ---------------------------------------------------------------------------------------------------------------
# Pinned texts, and the third-party code in modules, folders and the tool's repository that no POM names.

def member_bytes(archive, member):
    """The bytes of {member} of the zip or tar archive {archive}; fails when it has none."""
    import tarfile
    try:
        if zipfile.is_zipfile(archive):
            with zipfile.ZipFile(archive) as z:
                return z.read(member)
        with tarfile.open(archive) as t:
            return t.extractfile(member).read()
    except (KeyError, AttributeError):
        raise SystemExit(f"{Path(archive).name}: holds no {member}")


def comment_text(source, part, where):
    """The first ("head"), last ("tail") or {part}-th (an int, from 0) /* */ comment of the source file {source},
    without its comment marks; or, for a {part} (first, last), those lines of {source} (from 1, both included)."""
    if isinstance(part, tuple):
        lines = source.replace("\r\n", "\n").split("\n")
        first, last = part
        if last > len(lines):
            raise SystemExit(f"{where}: has {len(lines)} lines, not {last}")
        return "\n".join(lines[first - 1:last]).rstrip().lstrip("\n")
    blocks = re.findall(r"/\*+(.*?)\*/", source.replace("\r\n", "\n"), re.S)
    if not blocks or (isinstance(part, int) and part >= len(blocks)):
        raise SystemExit(f"{where}: found no comment" + (f" {part + 1}" if isinstance(part, int) else ""))
    block = blocks[part] if isinstance(part, int) else blocks[0] if part == "head" else blocks[-1]
    return "\n".join(re.sub(r"^\s*\*(?: |$)", "", line) for line in block.split("\n")).rstrip().lstrip("\n")


def pinned_text(tool, work, spec, sources=None, repo=None, src=None):
    """The text {spec} names (see XPP3_ARCHIVE): {sources} is the -sources.jar a "sources" spec reads, {repo} the
    maven.Repository a "module" spec reads, {src} the checkout a "repo" spec reads."""
    kind, rest = spec[0], []
    if kind == "apache":
        path = maven.fetch_url(APACHE_TEXT_URL, Path(work) / "pinned" / "LICENSE-2.0.txt")
        if path is None:
            raise SystemExit(f"{APACHE_TEXT_URL}: not found")
        return decode(path.read_bytes())
    if kind == "fragpipe":
        path = Path(tool.repo_root) / "license-texts" / f"{spec[1]}.txt"
        if not path.is_file():
            raise SystemExit(f"license-texts/{spec[1]}.txt: not found")
        return decode(path.read_bytes())
    if kind == "transcribed":
        url, sha256, text_id = spec[1:]
        pinned_file(work, url, sha256, url.rsplit("/", 1)[1])
        return pinned_text(tool, work, ("fragpipe", text_id))
    if kind == "literal":
        return LITERAL_TEXTS[spec[1]]
    if kind == "github":
        slug, ref, path, *rest = spec[1:]
        text, where = decode(github_bytes(slug, ref, path)), f"{path} of github.com/{slug} at {ref}"
    elif kind == "archive":
        url, sha256, member, *rest = spec[1:]
        archive = pinned_file(work, url, sha256, url.rsplit("/", 1)[1])
        text, where = decode(member_bytes(archive, member)), f"{member} of {url}"
    elif kind == "sources":
        path, *rest = spec[1:]
        if sources is None:
            raise SystemExit(f"found no -sources.jar to read {path} from")
        text, where = decode(member_bytes(sources, path)), f"{path} of {Path(sources).name}"
    elif kind == "module":
        (g, a, v), entry = spec[1], spec[2]
        jar = repo.file(g, a, v)
        if jar is None:
            raise SystemExit(f"{g}:{a}:{v}: no repository has it, to read {entry} from")
        text, where = decode(member_bytes(jar, entry)), f"{entry} of {a}-{v}.jar"
    elif kind == "repo":
        path, *rest = spec[1:]
        if src is None or not (src / path).is_file():
            raise SystemExit(f"{tool.name}: found no {path} in its repository")
        text, where = decode((src / path).read_bytes()), f"{path} of {tool.name}'s repository"
    else:
        raise ValueError(f"no such text: {spec}")
    return comment_text(text, rest[0], where) if rest else text


def override_package(tool, repo, c, version, url):
    """The package of module {c}, whose license and texts LICENSE_OVERRIDES gives."""
    pinned, license_, specs, same, source, _ = LICENSE_OVERRIDES[c.key]
    name = module_name(*c.key)
    if version != pinned:
        raise SystemExit(f"{name} {version}: third_party_licenses/jar.py knows the license of {pinned} only "
                         f"(LICENSE_OVERRIDES); check what {version} is under and update it")
    work = repo.work.parent
    if same:
        jar = c.jar if c.local else repo.file(c.group, c.artifact, version)
        archive = pinned_file(work, same[0], same[1], same[0].rsplit("/", 1)[1])
        if jar is None or member_bytes(archive, same[2]) != Path(jar).read_bytes():
            raise SystemExit(f"{name} {version}: its jar is not {same[2]} of {same[0]}, whose texts LICENSE_OVERRIDES "
                             f"of third_party_licenses/jar.py gives it")
    sources = repo.file(c.group, c.artifact, version, "jar", "sources") if c.group else None
    texts = [pinned_text(tool, work, spec, sources, repo) for spec in specs]
    return common.Package(name, version, license_, url, texts, source)


def moved_name(name, moves):
    """The name that the jar shading a module gives the module's class {name} ({moves}: its package -> the package
    the jar moves it to), or None when it moves no package of the name."""
    for old, new in moves.items():
        m = re.match(r"(META-INF/versions/\d+/)?" + re.escape(old), name)
        if m:
            return (m.group(1) or "") + new + name[m.end():]
    return None


def shaded_parts(repo, key, version, model, scans):
    """(SPDX ids, texts) of the modules that SHADED_MODULES says module {key} {version} shades into its jar, where
    the tool's jar holds classes of them, with the copyright lines of their entries that their texts lack."""
    ids, texts = [], []
    for (g, a), moves, part_ids, what, *pinned in SHADED_MODULES[key]:
        moved = {n for scan in scans for n in scan.classes
                 if any(re.match(r"(META-INF/versions/\d+/)?" + re.escape(new), n) for new in moves.values())}
        if not moved:
            continue
        v = next((d.version for d in (model.deps if model else []) if d.key == (g, a) and d.version), None)
        own = repo.file(*key, version)
        if not v and own is not None:
            pom = f"META-INF/maven/{key[0]}/{key[1]}/pom.xml"
            with zipfile.ZipFile(own) as z:
                kept = z.read(pom) if pom in z.namelist() else None
            kept = repo.model(None, None, None, raw=maven.parse_pom(kept)) if kept else None
            v = next((d.version for d in (kept.deps if kept else []) if d.key == (g, a) and d.version), None)
        if not v and own is not None:
            # no dependency on it: the module copied its code into its own sources (jackson-core before 2.15 holds
            # FastDoubleParser's so), and its jar must carry that code's license files, which are then its texts
            with zipfile.ZipFile(own) as z:
                carried = [n for n in z.namelist() if a.lower() in n.lower() and is_jar_license_text(n)]
            if carried:
                ids += part_ids
                continue
        shaded = repo.file(g, a, v) if v else None
        if shaded is None:
            raise SystemExit(f"{module_name(*key)} {version}: found no version or jar of {g}:{a}, which it shades")
        with zipfile.ZipFile(shaded) as z:
            names = {moved_name(n, moves) for n in class_entries(z)[0]} - {None}
        stray = sorted(moved - names)
        if stray:
            raise SystemExit(f"{module_name(*key)} {version}: {len(stray)} classes where it moves {g}:{a} (such as "
                             f"{stray[0]}) are not classes of {g}:{a} {v}")
        ids += part_ids
        own_texts = [t for _, t in jar_license_texts(shaded)]
        if pinned:
            specs, _ = pinned
            sources = repo.file(g, a, v, "jar", "sources")
            own_texts += [pinned_text(None, repo.work.parent, spec, sources, repo) for spec in specs]
        held = " ".join(" ".join(own_texts).split())
        rights = [r.strip().rstrip(".") for r in SHADED_RIGHTS.findall(what)]
        rights = [r for r in rights if " ".join(r.split()) not in held]
        if rights and own_texts:
            own_texts[0] = "\n".join(rights) + "\n\n" + own_texts[0]
        elif rights:
            own_texts = ["\n".join(rights)]
        texts += own_texts
    return ids, texts


def source_parts(tool, repo, key, version, scans):
    """(SPDX ids, texts) of the third-party code that SOURCE_PARTS names in the sources of module {key} {version}."""
    ids, texts = [], []
    for part in SOURCE_PARTS[key]:
        package, path = part["package"], part["file"]
        only = package + part["only"] if part.get("only") else None
        classes = {n for scan in scans for n in scan.classes if n.startswith(package)
                   and (only is None or n == only + ".class" or n.startswith(only + "$"))}
        if not classes:
            continue
        sources = repo.file(*key, version, "jar", "sources")
        if sources is None:
            raise SystemExit(f"{module_name(*key)} {version}: found no -sources.jar, to read {path} from")
        comment = part.get("comment", 0)
        at = "at the head of" if comment == 0 else f"in /* */ comment {comment + 1} of"
        text = comment_text(decode(member_bytes(sources, path)), comment, f"{path} of {sources.name}")
        if " ".join(part["says"].split()) not in " ".join(text.split()):
            raise SystemExit(f"the notice {at} {path} of {sources.name} no longer says \"{part['says']}\", "
                             f"as SOURCE_PARTS of third_party_licenses/jar.py expects")
        with zipfile.ZipFile(sources) as z:
            others = sorted(n for n in z.namelist() if n.startswith(package) and "/" not in n[len(package):]
                            and n.endswith(".java") and n != path and not n.endswith("/package-info.java"))
            differ = [n for n in others if comment_text(decode(z.read(n)), "head", n) != text]
        if only:
            others = []
        elif differ:
            raise SystemExit(f"{differ[0]} of {sources.name} does not start with the notice of {path}, as SOURCE_PARTS "
                             f"of third_party_licenses/jar.py expects of every file of {package}")
        ids.append(part["license"] or f"({part['named']})")
        texts.append(text)
        texts += [pinned_text(tool, repo.work.parent, spec) for spec in part["texts"]]
    return ids, texts


def extra_jar_texts(key, version, jar):
    """The texts of EXTRA_JAR_TEXTS in the jar {jar} of module {key} {version}, as (entry, text)."""
    if jar is None:
        raise SystemExit(f"{module_name(*key)} {version}: found no jar of it, to read "
                         f"{', '.join(EXTRA_JAR_TEXTS[key])} from")
    out = []
    with zipfile.ZipFile(jar) as z:
        for entry in EXTRA_JAR_TEXTS[key]:
            if entry not in z.namelist():
                raise SystemExit(f"{module_name(*key)} {version}: its jar holds no {entry}, which EXTRA_JAR_TEXTS of "
                                 f"third_party_licenses/jar.py names")
            out.append((entry, decode(z.read(entry))))
    return out


def netty_packages(repo, version, scans):
    """Netty, which io.grpc:grpc-netty-shaded {version} moves into the jars {scans}, and the netty-tcnative natives it
    holds, with the Apache Portable Runtime they link."""
    held = [s for s in scans if NETTY_VERSIONS in s.files]
    if not held:
        return []
    owner = f"{module_name(*NETTY_MODULE)} {version}"
    with zipfile.ZipFile(held[0].path) as z:
        props = read_props(z.read(NETTY_VERSIONS))
    versions = {v for k, v in props.items() if k.endswith(".version")}
    commits = {v for k, v in props.items() if k.endswith(".longCommitHash")}
    if len(versions) != 1 or len(commits) != 1:
        raise SystemExit(f"{NETTY_VERSIONS} of {owner} names other than one version and one commit of Netty")
    netty_version, commit = versions.pop(), commits.pop()
    tag = f"netty-{netty_version}"
    tagged = json.loads(gh_api(f"repos/netty/netty/commits/{tag}") or b"{}").get("sha")
    if tagged != commit:
        raise SystemExit(f"{NETTY_VERSIONS} of {owner} names Netty {netty_version} at commit {commit}, but the tag "
                         f"{tag} of github.com/netty/netty is at {tagged}")
    notice = decode(github_bytes("netty/netty", commit, "NOTICE.txt"))
    names = {n for s in held for n in list(s.classes) + list(s.files)}
    ids = ["Apache-2.0"]
    texts = [notice, decode(github_bytes("netty/netty", commit, "LICENSE.txt"))]
    for block in re.split(r"\n(?=[ \t]*This product )", notice):
        said = re.match(r"\s*This product (.*)", block)
        if not said or said.group(1).startswith("optionally depends on"):
            continue
        for path in re.findall(r"\b(license/\S+\.txt)\b", block):
            if path not in NETTY_PARTS:
                raise SystemExit(f"NOTICE.txt of Netty {netty_version} names {path}, which NETTY_PARTS of "
                                 f"third_party_licenses/jar.py does not know; say which code of the jar it covers")
            spdx, marks = NETTY_PARTS[path]
            if not any(NETTY_PREFIX + m in names if m.endswith(".class")
                       else any(m in n for n in names if is_native(n)) for m in marks):
                continue
            ids.append(spdx)
            texts.append(decode(github_bytes("netty/netty", commit, path)))
    packages = [common.Package(f"Netty (in {owner})", netty_version, " AND ".join(dict.fromkeys(ids)),
                               "https://netty.io/", texts, f"https://github.com/netty/netty/tree/{tag}")]

    found = {}  # the netty-tcnative natives of the jars -> a jar that holds it
    for s in held:
        for n in s.files:
            if is_native(n) and "netty_tcnative_" in n:
                found.setdefault(n, s.path)
    if not found:
        return packages
    toml = tomllib.loads(decode(github_bytes(GRPC_REPO, f"v{version}", "gradle/libs.versions.toml")))
    coords = toml.get("libraries", {}).get("netty-tcnative", "")
    if not isinstance(coords, str) or coords.count(":") != 2 or tuple(coords.split(":")[:2]) != TCNATIVE:
        raise SystemExit(f"gradle/libs.versions.toml of github.com/{GRPC_REPO} at v{version} names no "
                         f"{':'.join(TCNATIVE)} as netty-tcnative")
    tc_version = coords.split(":")[2]
    built, tc_texts = set(), []
    for name, path in sorted(found.items()):
        m = re.search(r"netty_tcnative_(\w+?)\.(so|dll|jnilib)$", name)
        if not m:
            raise SystemExit(f"{name} of {owner}: not a netty-tcnative native that netty_packages() knows")
        platform, ext = m.group(1), m.group(2)
        jar = repo.file(*TCNATIVE, tc_version, "jar", platform.replace("_", "-", 1))
        if jar is None:
            raise SystemExit(f"{':'.join(TCNATIVE)}:{tc_version}: no repository has its jar for {platform}")
        with zipfile.ZipFile(path) as z:
            data = z.read(name)
        with zipfile.ZipFile(jar) as t:
            theirs = [e for e in t.namelist()
                      if e.startswith("META-INF/native/") and e.endswith(f"netty_tcnative_{platform}.{ext}")]
            if len(theirs) != 1 or t.read(theirs[0]) != data:
                raise SystemExit(f"{name} of {owner} is not byte for byte the native of {jar.name}")
            manifest = decode(t.read("META-INF/MANIFEST.MF"))
            tc_texts = tc_texts or [text for _, text in jar_license_texts(t)]
        said = [re.search(rf"^{k}: (\S+)", manifest, re.M) for k in ("Apr-Version", "BoringSSL-Revision")]
        if not all(said):
            raise SystemExit(f"the manifest of {jar.name} names no Apr-Version and BoringSSL-Revision")
        built.add(tuple(s.group(1) for s in said))
    if len(built) != 1:
        raise SystemExit(f"the {':'.join(TCNATIVE)}:{tc_version} jars name different APR or BoringSSL versions")
    apr_version, _ = built.pop()
    parent = repo.raw(TCNATIVE[0], "netty-tcnative-parent", tc_version) or {}
    props = parent.get("properties", {})
    if props.get("aprVersion") != apr_version or not props.get("aprSha256"):
        raise SystemExit(f"the POM of netty-tcnative-parent {tc_version} does not give APR {apr_version} and its "
                         f"sha256")
    url = APR_ARCHIVE_URL.format(version=apr_version)
    archive = pinned_file(repo.work.parent, url, props["aprSha256"], url.rsplit("/", 1)[1])
    apr_texts = [decode(member_bytes(archive, f"apr-{apr_version}/{f}")) for f in ("LICENSE", "NOTICE")]
    packages += [
        common.Package(f"{':'.join(TCNATIVE)} (in {owner})", tc_version, "Apache-2.0",
                       "https://github.com/netty/netty-tcnative", tc_texts),
        common.Package(f"Apache Portable Runtime (in {owner})", apr_version,
                       "Apache-2.0 (and the licenses of the parts its LICENSE names)", "https://apr.apache.org/",
                       apr_texts, url)]
    return packages


def zstd_packages(version, scans):
    """Zstandard, which the natives of zstd-jni {version} are built from."""
    natives = sorted({n for s in scans for n in s.files if is_native(n) and "zstd-jni" in n})
    if not natives:
        return []
    owner = f"{module_name(*ZSTD_JNI)} {version}"
    tag = f"v{version}"
    header = decode(github_bytes("luben/zstd-jni", tag, "src/main/native/zstd.h"))
    parts = [re.search(rf"#define ZSTD_VERSION_{k}\s+(\d+)", header) for k in ("MAJOR", "MINOR", "RELEASE")]
    zstd_version = ".".join(p.group(1) for p in parts) if all(parts) else None
    if zstd_version != version.split("-")[0]:
        raise SystemExit(f"src/main/native/zstd.h of github.com/luben/zstd-jni at {tag} is zstd {zstd_version}, not "
                         f"the version {owner} names")
    texts = [decode(github_bytes("luben/zstd-jni", tag, f"src/main/native/{f}")) for f in ("LICENSE", "COPYING")]
    divsufsort = "src/main/native/dictBuilder/divsufsort.c"
    texts.append(comment_text(decode(github_bytes("luben/zstd-jni", tag, divsufsort)), "head", divsufsort))
    return [common.Package(f"Zstandard (in {owner})", zstd_version, "(BSD-3-Clause OR GPL-2.0-only) AND MIT",
                           "https://github.com/facebook/zstd", texts,
                           f"https://github.com/luben/zstd-jni/tree/{tag}/src/main/native")]


def snappy_packages(version, scans):
    """Snappy and BitShuffle, which the natives of snappy-java {version} are built from."""
    held = [s for s in scans if SNAPPY_VERSION_FILE in s.files]
    if not held or not any(is_native(n) and "snappyjava" in n for s in held for n in s.files):
        return []
    owner = f"{module_name(*SNAPPY_JAVA)} {version}"
    with zipfile.ZipFile(held[0].path) as z:
        props = read_props(z.read(SNAPPY_VERSION_FILE))
    snappy, bitshuffle = props.get("SNAPPY_VERSION"), props.get("BITSHUFFLE_VERSION")
    tag = version_tag("github.com", "xerial/snappy-java", SNAPPY_JAVA[1], version)
    if tag is None:
        raise SystemExit(f"{owner}: found no tag of github.com/xerial/snappy-java for it")
    makefile = decode(github_bytes("xerial/snappy-java", tag, "Makefile"))
    # Snappy at a commit, or (1.1.10.x) at the tag of SNAPPY_VERSION
    rev = re.search(r"^SNAPPY_GIT_REV:=([0-9a-f]{40}|\$\(SNAPPY_VERSION\))(?=[ \t]*(#|\r?$))", makefile, re.M)
    if not snappy or not bitshuffle or not rev or not re.search(
            r"^BITSHUFFLE_C:=bitshuffle_core\.c iochain\.c[ \t]*\r?$", makefile, re.M):
        raise SystemExit(f"the Makefile of github.com/xerial/snappy-java at {tag} no longer builds what "
                         f"snappy_packages() of third_party_licenses/jar.py says: Snappy at a commit or at its "
                         f"version's tag, and bitshuffle_core.c and iochain.c of BitShuffle")
    tagged = json.loads(gh_api(f"repos/google/snappy/commits/{snappy}") or b"{}").get("sha")
    commit = tagged if rev.group(1) == "$(SNAPPY_VERSION)" else rev.group(1)
    if not tagged or tagged != commit:
        raise SystemExit(f"snappy-java {version} builds Snappy at {rev.group(1)}, not at its tag {snappy}")
    built = {}  # native -> (the Snappy it names, whether it holds BitShuffle)
    for scan in held:
        with zipfile.ZipFile(scan.path) as z:
            for name in sorted(n for n in scan.files if is_native(n) and "snappyjava" in n):
                data = z.read(name)
                named = sorted({v.decode() for v in SNAPPY_BUILT.findall(data)})
                if len(named) > 1:
                    raise SystemExit(f"{name} of {scan.jar_name} names {' and '.join(named)} Snappy builds "
                                     f"(target/snappy-X.Y.Z/); check which Snappy it holds")
                # a stripped native names no build: it is of the jar's own build, of the Snappy VERSION names
                built[name] = (named[0] if named else snappy, SNAPPY_BITSHUFFLE in data)
    if not any(v == snappy for v, _ in built.values()):
        raise SystemExit(f"no native of {owner} names Snappy {snappy}, which its {SNAPPY_VERSION_FILE} names")
    older = sorted({v for v, _ in built.values() if v != snappy}, key=maven._version_key, reverse=True)
    for v in older:
        held_by = sorted(n for n, (b, _) in built.items() if b == v)
        shuffled = all(built[n][1] for n in held_by)
        if not shuffled and any(built[n][1] for n in held_by):
            raise SystemExit(f"of the natives of {owner} that name Snappy {v}, some hold BitShuffle and some do not")
    copying = decode(github_bytes("google/snappy", commit, "COPYING"))
    return [common.Package(f"Snappy (in {owner})", v, "BSD-3-Clause", "https://github.com/google/snappy", [copying])
            for v in [snappy] + older] + [
            common.Package(f"BitShuffle (in {owner})", bitshuffle, "MIT", "https://github.com/kiyo-masui/bitshuffle",
                           [decode(github_bytes("kiyo-masui/bitshuffle", bitshuffle, "LICENSE"))])]


def duckdb_packages(tool, version, scans, work):
    """The third-party code that the native libraries of DuckDB's JDBC driver {version} are built with ({work} holds
    the archives its pinned texts are read from)."""
    natives = sorted({n for s in scans for n in s.files if is_native(n) and "duckdb" in n})
    if not natives:
        return []
    owner = f"{module_name(*DUCKDB_MODULE)} {version}"
    java_tag = f"v{version}"
    pragma = decode(github_bytes("duckdb/duckdb-java", java_tag, DUCKDB_VERSION_FILE))
    duckdb = re.search(r'#define DUCKDB_VERSION "(v[^"]+)"', pragma)
    source_id = re.search(r'#define DUCKDB_SOURCE_ID "([0-9a-f]+)"', pragma)
    if not duckdb or not source_id:
        raise SystemExit(f"{DUCKDB_VERSION_FILE} of github.com/duckdb/duckdb-java at {java_tag} names no version and "
                         f"source id of DuckDB")
    tag, sid = duckdb.group(1), source_id.group(1)
    tagged = json.loads(gh_api(f"repos/duckdb/duckdb/commits/{tag}") or b"{}").get("sha", "")
    if not tagged.startswith(sid):
        raise SystemExit(f"duckdb-java {java_tag} is DuckDB {tag} at {sid}, but that tag is at {tagged}")
    tree = json.loads(gh_api(f"repos/duckdb/duckdb-java/git/trees/{java_tag}?recursive=1") or b"{}")
    if not tree.get("tree") or tree.get("truncated"):
        raise SystemExit(f"found no whole tree of github.com/duckdb/duckdb-java at {java_tag}")
    dirs = {e["path"][len("src/duckdb/"):] for e in tree["tree"]
            if e["type"] == "tree" and e["path"].startswith("src/duckdb/")}
    extensions = {d.split("/")[1] for d in dirs if re.fullmatch(r"extension/[^/]+", d)}
    vendored = {d for d in dirs if re.fullmatch(r"third_party/[^/]+|extension/[^/]+/third_party/[^/]+", d)}
    vendored |= dirs & set(DUCKDB_PARTS)
    if extensions != DUCKDB_EXTENSIONS or vendored != set(DUCKDB_PARTS):
        raise SystemExit(f"src/duckdb of github.com/duckdb/duckdb-java at {java_tag} holds the extensions "
                         f"{', '.join(sorted(extensions))} and the third-party code of "
                         f"{', '.join(sorted(vendored))}; DUCKDB_EXTENSIONS and DUCKDB_PARTS of "
                         f"third_party_licenses/jar.py differ ({', '.join(sorted(vendored ^ set(DUCKDB_PARTS)))}); "
                         f"check the licenses of what is new and update them")
    cmake = decode(github_bytes("duckdb/duckdb-java", java_tag, "CMakeLists.txt"))
    if not DUCKDB_JEMALLOC_RULE.search(cmake):
        raise SystemExit(f"CMakeLists.txt of github.com/duckdb/duckdb-java at {java_tag} no longer builds jemalloc "
                         f"only when the compiler is not MSVC, as DUCKDB_JEMALLOC_RULE of third_party_licenses/jar.py "
                         f"says")
    sources = duckdb_sources(java_tag, tree)
    where = f"github.com/duckdb/duckdb-java at {java_tag}"

    def text_of(spec):
        if isinstance(spec, str):
            return decode(github_bytes("duckdb/duckdb", tag, spec))
        if spec[0] in ("head", "lines"):
            path = spec[1]
            if path not in sources:
                raise SystemExit(f"src/duckdb of {where} holds no {path}, whose notice third_party_licenses/jar.py "
                                 f"gives")
            source, at = decode(sources[path]), f"src/duckdb/{path} of {where}"
            return comment_text(source, "head", at) if spec[0] == "head" else line_comment_text(source, spec[2], at)
        return pinned_text(tool, work, spec)

    packages = []
    for folder in sorted(vendored):
        name, license_, paths = DUCKDB_PARTS[folder]
        texts = [text_of(spec) for spec in paths]
        if folder == DUCKDB_FAST_FLOAT:
            if any(common.copyright_line(line) for t in texts for line in t.split("\n")):
                raise SystemExit(f"the LICENSE of {folder} of github.com/duckdb/duckdb at {tag} now names a copyright "
                                 f"holder; check DUCKDB_FAST_FLOAT of third_party_licenses/jar.py")
            texts[0] = f"{DUCKDB_FAST_FLOAT_RIGHTS}\n\n{texts[0]}"
        if folder == DUCKDB_POSTGRES[0]:
            head = comment_text(decode(github_bytes("duckdb/duckdb", tag, DUCKDB_POSTGRES[1])), "head",
                                DUCKDB_POSTGRES[1])
            lines = POSTGRES_COPYRIGHT.findall(head)
            if not any("PostgreSQL Global Development Group" in line for line in lines):
                raise SystemExit(f"{DUCKDB_POSTGRES[1]} of github.com/duckdb/duckdb at {tag} no longer carries the "
                                 f"copyright lines of PostgreSQL that DUCKDB_POSTGRES of third_party_licenses/jar.py "
                                 f"gives")
            texts.append("\n".join(lines) + "\n\n" + pinned_text(tool, None, ("fragpipe", "PostgreSQL")))
        packages.append(common.Package(f"{name} (in {owner})", "", license_,
                                       f"https://github.com/duckdb/duckdb/tree/{tag}/{folder}", texts))

    # The files outside the vendored folders: what DUCKDB_FILES and DUCKDB_CREDITS say of them, and no others with a
    # license notice or a credit.
    credited = duckdb_credits(sources, vendored)
    listed = {path: entry[0] for entry in DUCKDB_FILES for path in entry[4]}
    unknown = sorted(set(credited) - set(listed) - set(DUCKDB_CREDITS))
    if unknown:
        raise SystemExit(f"files of src/duckdb or src/jni of {where} outside the vendored folders carry license notices "
                         f"or credits that DUCKDB_FILES and DUCKDB_CREDITS of third_party_licenses/jar.py do not name; "
                         f"check them and say there what they are: " + "; ".join(
                             f"{p} ({credited[p][0]})" for p in unknown))
    stale = sorted(p for p in set(listed) | set(DUCKDB_CREDITS) if p not in credited)
    if stale:
        raise SystemExit(f"{', '.join(stale)} of src/duckdb of {where} no longer carry the license notices or credits "
                         f"that DUCKDB_FILES or DUCKDB_CREDITS of third_party_licenses/jar.py say they do")
    for name, version_, license_, url, paths, says, specs, same in DUCKDB_FILES:
        for path in paths:
            flat = " ".join(decode(sources[path]).split())
            lacking = [s for s in says if s not in flat]
            if lacking:
                raise SystemExit(f"src/duckdb/{path} of {where} no longer says \"{lacking[0]}\", as DUCKDB_FILES of "
                                 f"third_party_licenses/jar.py expects of {name}")
        texts = [text_of(spec) for spec in specs]
        if same:
            first = next(s for s in specs if s[0] == "github" and s[1] == same[0] and s[3] == same[1])
            if common.normalized(decode(github_bytes(same[0], same[2], same[1]))) != common.normalized(
                    decode(github_bytes(same[0], first[2], first[3]))):
                raise SystemExit(f"{same[1]} of github.com/{same[0]} differs at {first[2]} and {same[2]}; DUCKDB_FILES "
                                 f"of third_party_licenses/jar.py says it is the same")
        packages.append(common.Package(f"{name} (in {owner})", version_, license_,
                                       url or f"https://github.com/duckdb/duckdb/blob/{tag}/{paths[0]}", texts))

    return packages


def duckdb_sources(java_tag, tree):
    """The files of src/duckdb (by their path there) and src/jni (as ../jni/<path>) of github.com/duckdb/duckdb-java at
    {java_tag}, from its tarball, each checked against the git blob that the repository's {tree} at the tag names."""
    data = http_get(f"https://codeload.github.com/duckdb/duckdb-java/tar.gz/refs/tags/{java_tag}") or gh_api(
        f"repos/duckdb/duckdb-java/tarball/{java_tag}")
    if not data:
        raise SystemExit(f"github.com/duckdb/duckdb-java: found no tarball of {java_tag}")
    blobs = {e["path"]: e["sha"] for e in tree["tree"] if e["type"] == "blob"
             and e["path"].startswith(("src/duckdb/", "src/jni/"))}
    sources = {}
    with tarfile.open(fileobj=io.BytesIO(data), mode="r:gz") as tar:
        for member in tar.getmembers():
            path = member.name.split("/", 1)[-1]
            if member.isfile() and path in blobs:
                content = tar.extractfile(member).read()
                if git_blob_sha1(content) != blobs[path]:
                    raise SystemExit(f"{path} of the tarball of github.com/duckdb/duckdb-java at {java_tag} is not the "
                                     f"file of its tree")
                sources[path[len("src/duckdb/"):] if path.startswith("src/duckdb/") else "../jni/" + path[8:]] = content
    if len(sources) != len(blobs):
        raise SystemExit(f"the tarball of github.com/duckdb/duckdb-java at {java_tag} lacks "
                         f"{len(blobs) - len(sources)} files of src/duckdb and src/jni of its tree")
    return sources


def in_folders(path, folders):
    return any(path.startswith(f + "/") for f in folders)


def duckdb_credits(sources, vendored):
    """The files of {sources} outside the folders {vendored} whose comments hold license notices or credits to others
    (DUCKDB_MARK): file -> [the lines that do]."""
    found = {}
    for path, data in sorted(sources.items()):
        if in_folders(path, vendored):
            continue
        source = decode(data).replace("\r\n", "\n")
        lines = source.split("\n")
        for token in C_TOKENS.finditer(source):
            comment = token.group()
            if not comment.startswith(("//", "/*")):
                continue
            for m in DUCKDB_MARK.finditer(comment):
                line = lines[source.count("\n", 0, token.start() + m.start())].strip()
                if line not in found.setdefault(path, []):
                    found[path].append(line)
    return found


def line_comment_text(source, words, where):
    """The run of // comment lines of the source file {source} that starts at the line holding {words}, without their
    comment marks."""
    lines = source.replace("\r\n", "\n").split("\n")
    start = next((i for i, line in enumerate(lines) if words in line and line.lstrip().startswith("//")), None)
    if start is None:
        raise SystemExit(f"{where}: found no // comment that says \"{words}\"")
    run = []
    for line in lines[start:]:
        if not line.lstrip().startswith("//"):
            break
        run.append(re.sub(r"^\s*//+ ?", "", line).rstrip())
    return "\n".join(run).strip("\n")


def native_owner(candidates, scan, name):
    """The module ((group, artifact)) found in the jar {scan} whose own jar holds the native {name}, or None."""
    owners = sorted((c for c in candidates.values() if c.key in scan.modules and c.files and name in c.files),
                    key=lambda c: c.group in NESVILAB_GROUPS)
    return owners[0].key if owners else None


def mingw_packages(tool, work, candidates, scans):
    """The MinGW-w64 runtime, and GCC's libstdc++ and libgcc, that the Windows natives in the jars {scans} are linked
    with."""
    found = {}  # owner -> {native: (compilers, {"libstdc++" or "libgcc": its GCC version})}
    for scan in scans:
        with zipfile.ZipFile(scan.path) as z:
            for name in sorted(scan.files):
                with z.open(name) as f:
                    if f.read(2) != b"MZ":
                        continue
                data = z.read(name)
                if not is_pe(data):
                    continue
                winpthreads = any(m in data for m in WINPTHREADS_MARKS)
                if MINGW_MARK not in data:
                    if winpthreads:
                        raise SystemExit(f"{name} of {scan.jar_name} names winpthreads but holds no \""
                                         f"{MINGW_MARK.decode()}\"; check how it is linked")
                    if any(m in data for m in MINGW_OTHER_MARKS):
                        raise SystemExit(f"{name} of {scan.jar_name} names MinGW-w64 but holds no \""
                                         f"{MINGW_MARK.decode()}\"; check how it is linked")
                    continue
                compilers = sorted({c.decode() for c in COMPILER_STRINGS.findall(data)})
                gccs = sorted({re.search(r"\d+(?:\.\d+)+$", c).group() for c in compilers if c.startswith("GCC")})
                cxx = all(m in data for m in LIBSTDCXX_MARKS)
                if any(m in data for m in LIBSTDCXX_MARKS) and not cxx:
                    raise SystemExit(f"{name} of {scan.jar_name} holds some of the libstdc++ strings that "
                                     f"mingw_packages() of third_party_licenses/jar.py looks for, not all; check it")
                if cxx and (len(gccs) != 1 or b"libstdc++-6.dll" in data):
                    raise SystemExit(f"{name} of {scan.jar_name} holds libstdc++, but not statically linked with one "
                                     f"GCC version ({', '.join(gccs) or 'none named'})")
                libgcc = any(m in data for m in LIBGCC_MARKS)
                if libgcc and not gccs:
                    raise SystemExit(f"{name} of {scan.jar_name} holds libgcc code, but its strings name no GCC "
                                     f"version")
                # libgcc comes with the GCC that linked the native. MSYS2 builds the MinGW-w64 runtime with the GCC of
                # its day, which may be older (zstd-jni 1.5.7-3: runtime 14.2.0, GCC 15.1.0); GCC links its own
                # crtend.o last, so the last ".ident" string names it.
                linker = re.search(rb"\d+(?:\.\d+)+$", [c for c in COMPILER_STRINGS.findall(data)
                                                        if c.startswith(b"GCC")][-1]).group().decode() if gccs else None
                key = native_owner(candidates, scan, name)
                owner = f"{module_name(*key)} {scan.modules[key]}" if key else "the jar"
                runtimes = {r: v for r, v, held in (("libstdc++", gccs[0] if cxx else None, cxx),
                                                    ("libgcc", linker, libgcc)) if held}
                found.setdefault(owner, {})[name] = (compilers, runtimes, winpthreads)
    if not found:
        return []
    kept = pinned_text(tool, work, ("fragpipe", MINGW_TEXT))
    for tag in MINGW_TAGS:
        if common.normalized(decode(github_bytes(MINGW_REPO, tag, MINGW_COPYING))) != common.normalized(kept):
            raise SystemExit(f"license-texts/{MINGW_TEXT}.txt is not {MINGW_COPYING} of github.com/{MINGW_REPO} at "
                             f"{tag}")
    threads = None  # winpthreads' COPYING, read once a native holds it
    packages = []
    for owner, natives in sorted(found.items()):
        packages.append(common.Package(f"MinGW-w64 runtime (in {owner})", "", MINGW_TEXT, "https://www.mingw-w64.org/",
                                       [kept]))
        if any(held for _, _, held in natives.values()):
            if threads is None:
                copies = {tag: decode(github_bytes(MINGW_REPO, tag, WINPTHREADS_COPYING)) for tag in MINGW_TAGS}
                if len({common.normalized(c) for c in copies.values()}) != 1:
                    raise SystemExit(f"{WINPTHREADS_COPYING} of github.com/{MINGW_REPO} differs between "
                                     f"{' and '.join(MINGW_TAGS)}; take the one of the mingw-w64 version the natives "
                                     f"are built with")
                threads = copies[MINGW_TAGS[-1]]
            packages.append(common.Package(f"winpthreads (in {owner})", "", "MIT AND BSD-3-Clause",
                                           "https://www.mingw-w64.org/", [threads]))
        for runtime, folder in (("libstdc++", "libstdc++-v3"), ("libgcc", "libgcc")):
            for gcc in sorted({rs[runtime] for _, rs, _ in natives.values() if runtime in rs}):
                texts, ref = gcc_texts(gcc)
                packages.append(common.Package(f"{runtime} (in {owner})", gcc,
                                               "GPL-3.0-or-later WITH GCC-exception-3.1", "https://gcc.gnu.org/",
                                               texts, f"https://github.com/{GCC_REPO}/tree/{ref}/{folder}"))
    return packages


# Windows natives (PE files) that MSVC linked (they carry its Rich header and no MinGW-w64 runtime) with the Microsoft C
# runtime statically, as /MT does: they import no DLL of the Visual C++ runtime or of the Universal C Runtime
# (MSVC_CRT_DLLS) and hold the C runtime's own code (MSVC_STATIC_CRT_MARK: its exit code looks up CorExitProcess of
# mscoree.dll). One that imports no C runtime DLL and does not hold it fails, so that nothing goes unlisted. Microsoft's
# terms for this code are those of Visual Studio and the Windows SDK; no license is named for it (NOASSERTION), as in
# the lists of rust.py.
MSVC_CRT_DLLS = re.compile(r"(?i)^(vcruntime|msvcp|msvcr|ucrtbase|api-ms-win-crt-)")
MSVC_STATIC_CRT_MARK = b"CorExitProcess"
# MSVC natives that link no C runtime, as their own code stands in for it: the folder of the natives in the jar ->
# (the GitHub repository of the module, the file of it at the tag of the module's version that stands in for the
# runtime, words that file must still say).
MSVC_NO_CRT = {
    "com/formdev/flatlaf/natives/": (
        "JFormDesigner/FlatLaf", "flatlaf-natives/flatlaf-natives-windows/src/main/cpp/Runtime.cpp",
        "Methods that replace C-runtime methods and allow linking/running without C-runtime"),
}


_NO_CRT = {}


def no_crt(candidates, scan, name):
    """Whether the MSVC native {name} of the jar {scan} links no C runtime, as MSVC_NO_CRT says of its folder: the file
    it names, at the tag of the version of the module that holds the native, says so."""
    folder = next((f for f in MSVC_NO_CRT if name.startswith(f)), None)
    key = native_owner(candidates, scan, name)
    if folder is None or key is None:
        return False
    slug, path, words = MSVC_NO_CRT[folder]
    version = scan.modules[key]
    if (slug, version) not in _NO_CRT:
        tag = version_tag("github.com", slug, key[1], version)
        if tag is None:
            raise SystemExit(f"{module_name(*key)} {version}: found no tag of github.com/{slug} for it")
        _NO_CRT[(slug, version)] = words in " ".join(decode(github_bytes(slug, tag, path)).split())
    if not _NO_CRT[(slug, version)]:
        raise SystemExit(f"{path} of github.com/{slug} for {module_name(*key)} {version} no longer says \"{words}\"; "
                         f"check how {name} is linked, and MSVC_NO_CRT of third_party_licenses/jar.py")
    return True


def msvc_runtime_packages(candidates, scans):
    """The Microsoft C runtime that the Windows natives in the jars {scans} built with MSVC hold, statically linked."""
    found = {}  # owner -> {native: MSVC linker version}
    for scan in scans:
        with zipfile.ZipFile(scan.path) as z:
            for name in sorted(scan.files):
                with z.open(name) as f:
                    if f.read(2) != b"MZ":
                        continue
                data = z.read(name)
                if not is_pe(data) or MINGW_MARK in data:
                    continue
                pe = int.from_bytes(data[0x3c:0x40], "little")
                if b"Rich" not in data[0x40:pe]:
                    continue
                if any(MSVC_CRT_DLLS.match(d) for d in upstream.pe_imports(data)):
                    continue
                if MSVC_STATIC_CRT_MARK not in data and no_crt(candidates, scan, name):
                    continue
                if MSVC_STATIC_CRT_MARK not in data:
                    raise SystemExit(f"{name} of {scan.jar_name}, linked by MSVC, imports no C runtime DLL and holds "
                                     f"no \"{MSVC_STATIC_CRT_MARK.decode()}\"; check how it is linked")
                opt, _, _ = upstream.pe_sections(data)
                key = native_owner(candidates, scan, name)
                owner = f"{module_name(*key)} {scan.modules[key]}" if key else "the jar"
                found.setdefault(owner, {})[name] = f"{data[opt + 2]}.{data[opt + 3]}"
    packages = []
    for owner, natives in sorted(found.items()):
        linkers = sorted(set(natives.values()), key=maven._version_key)
        # its row names no license (NOASSERTION): Microsoft's terms for it are those of Visual Studio and the Windows
        # SDK, not a license the list gives
        packages.append(common.Package(f"Microsoft C runtime (static libraries, in {owner})",
                                       "MSVC " + ", ".join(linkers), "NOASSERTION",
                                       "https://learn.microsoft.com/en-us/cpp/c-runtime-library/crt-library-features"))
    return packages


# Code and data of others in batmass-io's own classes and resources, which no module of theirs accounts for: its name,
# version (None: the data-version of the file at "where"), license, URL, where it is in the jar (an entry, or a folder
# ending in /) and its texts, each (URL, sha256, the lines of the file that are the text, or None for all). batmass-io
# copied or adapted the code into its tree (javolution/, umich/ms/external/ and umich/ms/util/) and generated the
# mzIdentML classes from the schema; look for more when its own code or resources change.
BATMASS_IO_KEY = ("com.github.chhh", "batmass-io")
APACHE_2_TEXT = ("https://www.apache.org/licenses/LICENSE-2.0.txt",
                 "cfc7749b96f63bd31c3c42b5c471bf756814053e847c10f3eb003417bc523d30", None)
BATMASS_IO_OWN = [
    ("Javolution", "6.0", "BSD-2-Clause", "https://github.com/javolution/javolution", "javolution/",
     [("https://raw.githubusercontent.com/javolution/javolution/javolution-6.0.0/LICENSE.txt",
       "0a9cf80523341cfcc912e694ae893e7b4c8842538b94b36246b69517c3cb8215", None)]),
    # javolution/lang/MathLib translates atan, log and exp of fdlibm and keeps their notices
    ("fdlibm", "5.3", "SunPro", "https://www.netlib.org/fdlibm/", "javolution/lang/MathLib.class",
     [("https://www.netlib.org/fdlibm/s_atan.c",
       "8583c253aed6318dee2a48135e3f3b1328d838a390372a69414ac41eb5ce5ce1", (2, 13)),
      ("https://www.netlib.org/fdlibm/e_log.c",
       "a2b1bd1b367026a35f36da53425cd618386c3bf69d23ac224a40791aa9855ac9", (2, 12)),
      ("https://www.netlib.org/fdlibm/e_exp.c",
       "04c96195b7ced914d659b5fd204724c182f091af8631fe42016ad6e27cb302ef", (2, 11))]),
    ("MS-Numpress", "", "Apache-2.0", "https://github.com/ms-numpress/ms-numpress", "umich/ms/external/msnumpress/",
     [APACHE_2_TEXT]),
    # adapted from Base64 and BaseNCodec of Apache Commons Codec 1.9
    ("Base64 of Apache Commons Codec", "", "Apache-2.0", "https://github.com/apache/commons-codec",
     "umich/ms/util/base64/",
     [APACHE_2_TEXT, ("https://raw.githubusercontent.com/apache/commons-codec/1.9/NOTICE.txt",
                      "555144e109a3530be91ef6fc56739558b1631d8b941f736d5bd24259ea6c2270", None)]),
    # adapted from StringUtils.join of Apache Commons Lang 3.4
    ("StringUtils.join of Apache Commons Lang", "", "Apache-2.0", "https://github.com/apache/commons-lang",
     "umich/ms/util/StringUtils.class",
     [APACHE_2_TEXT, ("https://raw.githubusercontent.com/apache/commons-lang/LANG_3_4/NOTICE.txt",
                      "e141031bc88de36eb113239bf9733a0c85d743964bb5509f3f00e39f144e3513", None)]),
    # JaxbUtils and JAXBCollection, adapted from the gist's Serializer.java and JAXBCollection.java; the MIT License is
    # the header of its Serializer.java
    ("JAXB Serializer of Arno Moonen", "", "MIT", "https://gist.github.com/itavero/5858958", "umich/ms/util/jaxb/",
     [("https://gist.githubusercontent.com/itavero/5858958/raw/cbfd6dabe18f2676d864ab187e9c4348ac095d2b/"
       "Serializer.java", "4ca603078044982523e88f07f6dd5416292ce66d2d105eead91e3a85b1a98f02", (1, 23))]),
    ("PSI-MS controlled vocabulary", None, "CC-BY-4.0", "https://github.com/HUPO-PSI/psi-ms-CV",
     "umich/ms/fileio/filetypes/mzml/resources/psi-ms.obo",
     [("https://raw.githubusercontent.com/spdx/license-list-data/v3.27.0/text/CC-BY-4.0.txt",
       "d557539df68e771cc1eedcc91d13f70fca930e508d11eedcafa4b15db49e3744", None)]),
    # the classes of umich.ms.fileio.filetypes.mzidentml.jaxb, generated from mzIdentML 1.2.0
    ("mzIdentML schema", "1.2.0", "CC-BY-2.0", "https://github.com/HUPO-PSI/mzIdentML",
     "umich/ms/fileio/filetypes/mzidentml/jaxb/",
     [("https://raw.githubusercontent.com/spdx/license-list-data/v3.27.0/text/CC-BY-2.0.txt",
       "f892996eb4b6f2e54241432ed67b743772224e191ba3a0ae595eb4feca3df4c5", None)]),
]


def pinned_lines(work, url, sha256, lines):
    """The text of {url}, checked against {sha256}: lines {lines} (first, last) of it, or all of it for None."""
    text = decode(pinned_file(work, url, sha256, f"{sha256[:12]}-{url.rsplit('/', 1)[-1]}").read_bytes())
    if lines is None:
        return text
    first, last = lines
    return "\n".join(text.replace("\r\n", "\n").split("\n")[first - 1:last]) + "\n"


def batmass_io_packages(tool, work, nesvilab_seen, scans):
    """The code and data of others in batmass-io's own classes and resources (BATMASS_IO_OWN), as packages of their own:
    in the jars {scans} of batmass-io itself, or in those that bundle batmass-io's classes."""
    if tool.name == BATMASS_IO_KEY[1]:
        held, version, suffix = scans, tool.version, ""
    else:
        if BATMASS_IO_KEY not in nesvilab_seen:
            return []
        own = tuple(NESVILAB_PACKAGES[BATMASS_IO_KEY])
        held = [s for s in scans if any(n.startswith(own) for n in s.classes)]
        version = nesvilab_seen[BATMASS_IO_KEY][0] or ""
        suffix = f" (in {module_name(*BATMASS_IO_KEY)} {version})".replace(" )", ")")
    if not held:
        return []
    packages = []
    for name, part_version, license_, url, where, texts in BATMASS_IO_OWN:
        holders = [s for s in held if where in s.classes or where in s.files or where.endswith("/") and any(
            n.startswith(where) for n in list(s.classes) + list(s.files))]
        if not holders:
            raise SystemExit(f"{holders_name(held)} holds no {where}, where BATMASS_IO_OWN of "
                             f"third_party_licenses/jar.py says {name} is")
        if part_version is None:
            with zipfile.ZipFile(holders[0].path) as z:
                found = re.search(r"^data-version:\s*(\S+)", decode(z.read(where)), re.M)
            if not found:
                raise SystemExit(f"{where} of {holders[0].jar_name} names no data-version")
            part_version = found.group(1)
        packages.append(common.Package(f"{name}{suffix}", part_version, license_, url,
                                       [pinned_lines(work, *t) for t in texts]))
    return packages


def holders_name(scans):
    """The names of the jars {scans}, for a message."""
    return ", ".join(sorted({s.jar_name for s in scans}))


# JNA links libffi statically into its jnidispatch native libraries; its source keeps libffi in native/libffi/.
JNA_KEY = ("net.java.dev.jna", "jna")
JNA_REPO = "java-native-access/jna"
LIBFFI_MARKS = [b"ffi_prep_cif", b"ffi_call"]


def libffi_packages(candidates, scans):
    """libffi, which the native libraries of JNA in the jars {scans} hold, statically linked."""
    found = {}  # version of JNA -> natives that hold libffi
    for scan in scans:
        with zipfile.ZipFile(scan.path) as z:
            for name in sorted(n for n in scan.files if is_native(n)):
                key = native_owner(candidates, scan, name)
                if key != JNA_KEY:
                    continue
                data = z.read(name)
                if all(m in data for m in LIBFFI_MARKS):
                    found.setdefault(scan.modules[key], set()).add(name)
    packages = []
    for version in sorted(found):
        tag = version
        configure = decode(github_bytes(JNA_REPO, tag, "native/libffi/configure.ac"))
        libffi = re.search(r"AC_INIT\(\[libffi\],\s*\[([^\]]+)\]", configure)
        if not libffi:
            raise SystemExit(f"native/libffi/configure.ac of github.com/{JNA_REPO} at {tag} names no version of libffi")
        texts = [decode(github_bytes(JNA_REPO, tag, "native/libffi/LICENSE"))]
        owner = f"{module_name(*JNA_KEY)} {version}"
        packages.append(common.Package(f"libffi (in {owner})", libffi.group(1), "MIT", "https://sourceware.org/libffi/",
                                       texts, f"https://github.com/{JNA_REPO}/tree/{tag}/native/libffi"))
    return packages


def gcc_texts(gcc):
    """(COPYING3 and COPYING.RUNTIME of GCC {gcc}, the ref of github.com/gcc-mirror/gcc they are read at): the release
    {gcc}, or, for a version that is no release (a vendor's 9.1.1, say), the release X.Y.0 of its series."""
    if gcc not in _GCC_TEXTS:
        refs = [f"releases/gcc-{gcc}"]
        series = re.match(r"(\d+\.\d+)", gcc)
        if series and f"{series.group(1)}.0" != gcc:
            refs.append(f"releases/gcc-{series.group(1)}.0")
        for ref in refs:
            data = [gh_api(f"repos/{GCC_REPO}/contents/{f}?ref={ref}", raw=True) for f in ("COPYING3", "COPYING.RUNTIME")]
            if all(data):
                _GCC_TEXTS[gcc] = ([decode(d) for d in data], ref)
                break
        else:
            raise SystemExit(f"github.com/{GCC_REPO}: found no COPYING3 and COPYING.RUNTIME at {' or '.join(refs)}")
    return _GCC_TEXTS[gcc]


_GCC_TEXTS = {}

# Linux (ELF), Solaris (ELF) and AIX (XCOFF) natives that hold GCC's libstdc++, statically linked: they hold its
# personality routine and __gnu_cxx code (STATIC_LIBSTDCXX_MARKS) and name no shared C++ library (SHARED_CXX_MARKS), as
# a native built with -static-libstdc++ does. libstdc++ calls the unwinder of GCC's runtime library libgcc, so one that
# also names no libgcc_s holds that too (-static-libgcc). A native holds libgcc code as well when its symbol table names
# a source file of libgcc (LIBGCC_FILES: the unwinder, the arithmetic helpers), as only an object linked into it puts
# its file name there (C natives built with -static-libgcc, such as JNA's for AIX and Solaris). The GCC version is the
# newest that its ".comment" strings name, else that of the gcc-X.Y.Z/ source paths it holds.
ELF_MAGIC = b"\x7fELF"
XCOFF_MAGICS = (b"\x01\xdf", b"\x01\xf7")
STATIC_LIBSTDCXX_MARKS = [b"__gxx_personality_v0", b"_ZN9__gnu_cxx"]
SHARED_CXX_MARKS = [b"libstdc++.so", b"libstdc++.a", b"libc++"]
SHARED_LIBGCC_MARK = b"libgcc_s"
LIBGCC_FILES = [b"unwind-dw2.c", b"libgcc2.c"]
GCC_COMMENT = re.compile(rb"GCC: \([^\x00\n]*?\) (\d+\.\d+(?:\.\d+)?)")
GCC_SOURCE_PATH = re.compile(rb"gcc-(\d+\.\d+\.\d+)/")


def static_runtime_packages(candidates, scans):
    """GCC's libstdc++ and libgcc that the Linux, Solaris and AIX natives in the jars {scans} hold, statically
    linked."""
    found = {}  # owner -> {native: (GCC version, whether it holds libstdc++, how it holds libgcc: None, "cxx", "files")}
    for scan in scans:
        with zipfile.ZipFile(scan.path) as z:
            for name in sorted(scan.files):
                with z.open(name) as f:
                    head = f.read(4)
                if head != ELF_MAGIC and head[:2] not in XCOFF_MAGICS:
                    continue
                data = z.read(name)
                cxx = all(m in data for m in STATIC_LIBSTDCXX_MARKS) and not any(m in data for m in SHARED_CXX_MARKS)
                libgcc = ("cxx" if cxx and SHARED_LIBGCC_MARK not in data
                          else "files" if any(m in data for m in LIBGCC_FILES) else None)
                if not cxx and not libgcc:
                    continue
                versions = {v.decode() for v in GCC_COMMENT.findall(data)} or {
                    v.decode() for v in GCC_SOURCE_PATH.findall(data)}
                if not versions:
                    raise SystemExit(f"{name} of {scan.jar_name} holds {'libstdc++' if cxx else 'libgcc'}, statically "
                                     f"linked, but names no GCC version; say which in static_runtime_packages() of "
                                     f"third_party_licenses/jar.py")
                gcc = max(versions, key=maven._version_key)
                key = native_owner(candidates, scan, name)
                owner = f"{module_name(*key)} {scan.modules[key]}" if key else "the jar"
                found.setdefault(owner, {})[name] = (gcc, cxx, libgcc)
    packages = []
    for owner, natives in sorted(found.items()):
        for runtime, folder in (("libstdc++", "libstdc++-v3"), ("libgcc", "libgcc")):
            def held_by(native):
                return native[1] if runtime == "libstdc++" else native[2]
            for gcc in sorted({n[0] for n in natives.values() if held_by(n)}, key=maven._version_key):
                texts, ref = gcc_texts(gcc)
                packages.append(common.Package(f"{runtime} (in {owner})", gcc,
                                               "GPL-3.0-or-later WITH GCC-exception-3.1", "https://gcc.gnu.org/",
                                               texts, f"https://github.com/{GCC_REPO}/tree/{ref}/{folder}"))
    return packages


def guava_packages(tool, version, scans):
    """The Public Suffix List that Guava {version} compiles into its classes."""
    if not any(GUAVA_PSL_CLASS in s.classes for s in scans):
        return []
    owner = f"{module_name(*GUAVA_MODULE)} {version}"
    tag = version_tag("github.com", "google/guava", "guava", version)
    if tag is None:
        raise SystemExit(f"{owner}: found no tag of github.com/google/guava for it")
    if not decode(github_bytes("google/guava", tag, GUAVA_PSL_SOURCE)).startswith("// GENERATED FILE - DO NOT EDIT"):
        raise SystemExit(f"{GUAVA_PSL_SOURCE} of github.com/google/guava at {tag} is no longer a generated file")
    return [common.Package(f"Public Suffix List (in {owner})", "", "MPL-2.0", "https://publicsuffix.org/",
                           [pinned_text(tool, None, ("fragpipe", "MPL-2.0"))],
                           f"https://github.com/google/guava/blob/{tag}/{GUAVA_PSL_SOURCE}")]


def jsci_packages(tool, work, c, scans):
    """JSci, which the jar {c} of the build's libs/ folder holds."""
    classes = {n for s in scans for n in s.classes if n.startswith("JSci/") and n in (c.classes or {})}
    held = [s for s in scans if "JSci/Bundle.properties" in s.files]
    if not classes:
        return []
    if not held:
        raise SystemExit(f"{c.artifact} {c.version}: the jar holds JSci without its JSci/Bundle.properties")
    with zipfile.ZipFile(held[0].path) as z:
        props = read_props(z.read("JSci/Bundle.properties"))
    version = f"{props.get('version.major')}.{props.get('version.minor')}"
    text = pinned_text(tool, work, ("archive", *JSCI_ARCHIVE, "JSci/LICENSE"))
    if "GNU LESSER GENERAL PUBLIC LICENSE" not in text or "Version 2.1, February 1999" not in text:
        raise SystemExit(f"JSci/LICENSE of {JSCI_ARCHIVE[0]} is not the GNU LGPL 2.1")
    owner = f"{c.artifact} {c.version}".strip()
    # No public place holds the source of JSci {version} (SourceForge has JSci 0.90, 1.2 and 2 only); the list says so,
    # and offering it is the owners' to decide (LICENSE-AUDIT.md).
    return [common.Package(f"JSci (in {owner})", version, "LGPL-2.1", "http://jsci.sourceforge.net/", [text],
                           f"no public copy of the source of JSci {version} is known")]


def interim_packages(tool, repo, candidates, nesvilab_seen, scans):
    """The third-party code in the Nesvilab modules of INTERIM_NESVILAB that the jars {scans} hold."""
    packages = []
    for key, (version, _) in sorted(nesvilab_seen.items()):
        if key not in INTERIM_NESVILAB:
            continue
        must, (name, license_, url, specs), _ = INTERIM_NESVILAB[key]
        c = candidates.get(key)
        held = {n for s in scans for n in s.classes if c and n in (c.classes or {})}
        lacked = [m for m in must if m not in held]
        if lacked:
            raise SystemExit(f"{module_name(*key)} {version}: the jar holds no {lacked[0]}, which INTERIM_NESVILAB of "
                             f"third_party_licenses/jar.py says it does")
        model = repo.model(*key, version)
        if model and model.licenses:
            raise SystemExit(f"{module_name(*key)} {version}: its POM now declares a license; update INTERIM_NESVILAB "
                             f"of third_party_licenses/jar.py")
        packages.append(common.Package(f"{name} (in {module_name(*key)} {version})", "", license_, url,
                                       [pinned_text(tool, repo.work.parent, spec) for spec in specs]))
    return packages


def folder_packages(tool, work, scans, folders):
    """The third-party code of FOLDER_PARTS that the files of {folders} of the zips hold."""
    packages = []
    assets = sorted({s.asset for s in scans}, key=lambda a: a.name)
    for folder in sorted(set(folders) & set(FOLDER_PARTS)):
        for part in FOLDER_PARTS[folder]:
            word = part.get("names", part["name"])
            holding = part.get("files") or [(part["file"], part["holds"])]
            platform = part.get("platform")
            on = [a for a in assets if platform is None or a.platform in (platform, "any")]
            if not on:
                raise SystemExit(f"{tool.name}: no zip for {platform}, where FOLDER_PARTS of "
                                 f"third_party_licenses/jar.py says {folder} holds {part['name']}")
            for asset in assets:
                checks = [(file, marks, True) for file, marks in holding] if asset in on else []
                if "lacks" in part and (platform is None or asset not in on):
                    checks.append((*part["lacks"], False))
                with zipfile.ZipFile(tool.zip(asset, work)) as z:
                    inside = z.namelist()
                    for file, marks, present in checks:
                        if folder + file not in inside:
                            raise SystemExit(f"{asset.name} holds no {folder}{file}, which FOLDER_PARTS of "
                                             f"third_party_licenses/jar.py names")
                        data = z.read(folder + file)
                        shown = [mark in data for mark in marks]
                        if (present and not all(shown)) or (not present and any(shown)):
                            raise SystemExit(f"{folder}{file} of {asset.name} {'no longer' if present else 'now'} "
                                             f"holds what FOLDER_PARTS of third_party_licenses/jar.py says of "
                                             f"{part['name']}; check it there")
                    if asset not in on:
                        continue
                    for n in inside:
                        if n.startswith(folder) and "/" not in n[len(folder):] and is_license_file(n.rsplit("/")[-1]):
                            named = word.lower().encode() in z.read(n).lower()
                            if named != (n[len(folder):] in part.get("named_in", [])):
                                raise SystemExit(f"{n} of {asset.name} {'names' if named else 'no longer names'} "
                                                 f"{word}; say so in FOLDER_PARTS of third_party_licenses/jar.py")
            package = common.Package(f"{part['name']} ({folder.rstrip('/')})", part.get("version", ""),
                                     part["license"], part["url"],
                                     [pinned_text(tool, work, spec) for spec in part["texts"]], part["source"])
            if platform is None:
                packages.append(package)
            else:
                packages += common.ship([package], set().union(*(tool.keys_of(a) for a in on)))
    return packages


def copied_packages(tool, repo, scans, config):
    """The files of the jar that TOOL_CONFIG "copies" names, each byte for byte a file of another module's jar."""
    packages = []
    for spec in config.get("copies", []):
        g, a, v = spec["module"]
        jar = repo.file(g, a, v)
        if jar is None:
            raise SystemExit(f"{g}:{a}:{v}: no repository has it, to compare the files of TOOL_CONFIG \"copies\" with")
        with zipfile.ZipFile(jar) as theirs:
            for ours, entry in sorted(spec["files"].items()):
                held = [s for s in scans if ours in s.files]
                if not held:
                    raise SystemExit(f"{tool.name}: its jar holds no {ours}, which TOOL_CONFIG \"copies\" names")
                with zipfile.ZipFile(held[0].path) as z:
                    if z.read(ours) != theirs.read(entry):
                        raise SystemExit(f"{ours} of {tool.name}'s jar is not {entry} of {jar.name}")
        packages.append(common.Package(f"{spec['name']} ({spec['where']})", spec.get("version", ""), spec["license"],
                                       spec.get("url", ""), [pinned_text(tool, repo.work.parent, t, repo=repo)
                                                             for t in spec["texts"]]))
    return packages


def data_packages(tool, work, candidates, union, scans, config):
    """The data files of other projects in the jar that TOOL_CONFIG "data" names."""
    packages = []
    for spec in config.get("data", []):
        held = [s for s in scans if spec["file"] in s.files]
        if not held:
            raise SystemExit(f"{tool.name}: its jar holds no {spec['file']}, which TOOL_CONFIG \"data\" names")
        with zipfile.ZipFile(held[0].path) as z:
            data = z.read(spec["file"])
        if "same" in spec:
            slug, ref, path = spec["same"]
            listing = json.loads(gh_api(f"repos/{slug}/contents/{path}?ref={ref}") or b"{}")
            if listing.get("sha") != git_blob_sha1(data):
                raise SystemExit(f"{spec['file']} of {tool.name}'s jar is not {path} of github.com/{slug} at {ref}")
        if "holds" in spec and spec["holds"].encode() not in data:
            raise SystemExit(f"{spec['file']} of {tool.name}'s jar no longer holds \"{spec['holds']}\"")
        if "now" in spec:
            slug, spdx = spec["now"]
            found = (json.loads(gh_api(f"repos/{slug}/license") or b"{}").get("license") or {}).get("spdx_id")
            if found != spdx:
                raise SystemExit(f"github.com/{slug}: GitHub finds its license {found}, not {spdx}")
        packages.append(common.Package(f"{spec['name']} ({spec['file']})", spec.get("version", ""), spec["license"],
                                       spec.get("url", ""), [pinned_text(tool, work, t) for t in spec["texts"]]))
    return packages


def repo_packages(tool, work, src, scans, config):
    """The third-party code that TOOL_CONFIG "repo_parts" names in the tool's own repository."""
    packages = []
    for spec in config.get("repo_parts", []):
        folder = src / spec["folder"] if src is not None else None
        if folder is None or not folder.is_dir():
            raise SystemExit(f"{tool.name}: found no {spec['folder']} in its repository")
        classes = {n for s in scans for n in s.classes if n.startswith(spec["package"])}
        if not classes:
            raise SystemExit(f"{tool.name}: its jar holds no classes of {spec['package']}, from {spec['folder']}")
        files = sorted(folder.rglob("*.java"))
        flat = {f: re.sub(r"[\s*]+", " ", decode(f.read_bytes())) for f in files}
        said = sum(1 for t in flat.values() if spec["says"] in t) if "says" in spec else 0
        if "says" in spec and not said:
            raise SystemExit(f"no .java file of {spec['folder']} says \"{spec['says']}\" any more, as TOOL_CONFIG "
                             f"\"repo_parts\" of third_party_licenses/jar.py expects")
        hits = [f.name for f, t in flat.items() if "absent" in spec and re.search(spec["absent"], t)]
        if hits:
            raise SystemExit(f"{spec['folder']}/{hits[0]} now matches {spec['absent']}; check what it says")
        if "missing" in spec and (any(folder.rglob(spec["missing"])) or any(
                spec["package"] + spec["missing"] in s.files for s in scans)):
            raise SystemExit(f"{spec['folder']} now holds {spec['missing']}; check what it says")
        where = f"https://github.com/{tool.github_repo}/tree/{tool.commit}/{spec['folder']}"
        packages.append(common.Package(f"{spec['name']} ({spec['folder']})", "", spec["license"], where,
                                       [pinned_text(tool, work, t, src=src) for t in spec["texts"]],
                                       where if common.needs_source(spec["license"]) else ""))
    return packages


# ---------------------------------------------------------------------------------------------------------------

def collect(tool, options, work):
    work = Path(work)
    config = TOOL_CONFIG.get(tool.name, {})
    repo = maven.Repository(work)

    # 1. The jars of the release zips, each distinct jar once.
    scans, seen_jars = [], {}
    zip_names = []
    for asset in tool.assets:
        zpath = tool.zip(asset, work)
        zip_names.append(asset.name)
        with zipfile.ZipFile(zpath) as z:
            names = [n for n in z.namelist() if not n.endswith("/")]
            jars = [n for n in names if n.endswith(".jar")]
            extras = [n for n in names if not n.endswith(".jar")]
            if not jars:
                raise SystemExit(f"{asset.name} holds no jar")
            for jar_name in jars:
                info = z.getinfo(jar_name)
                key = (jar_name.rsplit("/", 1)[-1], info.CRC, info.file_size)
                dest = work / "jars" / asset.name / jar_name
                dest.parent.mkdir(parents=True, exist_ok=True)
                if key in seen_jars:
                    scan = seen_jars[key]
                    scans.append(Scan(asset, asset.name, jar_name, scan.path, scan.classes, scan.files, scan.poms,
                                      extras, scan.modules))
                    continue
                with z.open(info) as src, open(dest, "wb") as out:
                    while chunk := src.read(1 << 20):
                        out.write(chunk)
                scan = scan_jar(asset, asset.name, jar_name, dest, extras)
                seen_jars[key] = scan
                scans.append(scan)

    # The embedded POMs serve modules no repository has (snapshots, the tool's own).
    for scan in {id(s.path): s for s in scans}.values():
        with zipfile.ZipFile(scan.path) as z:
            for (g, a), v in scan.poms.items():
                pom = f"META-INF/maven/{g}/{a}/pom.xml"
                if pom in scan.files:
                    repo.fallback_poms.setdefault((g, a, v), z.read(pom))

    # 2. The build at the pinned commit.
    try:
        src = tool.checkout(work)
    except (SystemExit, subprocess.CalledProcessError) as e:
        print(f"  no checkout of {tool.source_url}: {e}", file=sys.stderr)
        src = None
    root, local_jars, build_desc = None, [], None
    at = f"at commit {tool.commit[:12]}" if tool.commit else "at the head of its repository"
    if config.get("gradle"):
        root, local_jars = gradle_build(src, config["gradle"])
        build_desc = f"{config['gradle']}/build.gradle of {tool.name} {at}"
    elif src is not None and (src / "pom.xml").is_file():
        root = repo.model(None, None, None, raw=maven.parse_pom((src / "pom.xml").read_bytes()))
        build_desc = f"the pom.xml of {tool.name} {at}"
    else:
        own = own_module(tool, scans)
        if own:
            g, a, v = own
            root = repo.model(g, a, v)
            build_desc = f"the pom.xml in the jar of {a} {v}"
    if root is None:
        raise SystemExit(f"{tool.name}: found no build file to read the dependencies from")
    for remote in root.repositories:
        repo.add_remote(remote)

    # The jars of the build's lib folder: modules installed from there, or plain jars.
    if src is not None:
        for lib in sorted(src.glob("lib/*.pom")):
            raw = maven.parse_pom(lib.read_bytes())
            g = raw["group"] or (raw["parent"][0] if raw["parent"] else "")
            v = raw["version"] or (raw["parent"][2] if raw["parent"] else "")
            repo.local_poms[(g, raw["artifact"], v)] = lib.read_bytes()
        for d in root.deps:
            jar = src / "lib" / f"{d.artifact}-{d.version}.jar"
            if jar.is_file():
                repo.local_jars[(d.group, d.artifact, d.version)] = jar
    extra_deps = []
    plain_jars = []
    for path in local_jars:
        coords = local_jar_coordinates(repo, path)
        if coords:
            repo.local_jars[coords] = path
            # Gradle puts the jar of a file tree on the classpath without reading the POM it may hold: none of the
            # dependencies that POM names comes with it
            extra_deps.append(maven.Dep(coords[0], coords[1], coords[2], "compile", exclusions=(("*", "*"),)))

        else:
            plain_jars.append(path)
    if extra_deps:
        root.deps = root.deps + extra_deps

    # Parent POMs that only a repository no POM of the build names has (PINNED_POMS), for the POMs read locally.
    named = set()
    for data in list(repo.fallback_poms.values()) + list(repo.local_poms.values()):
        try:
            named.add(maven.parse_pom(data)["parent"])
        except SyntaxError:
            continue
    for key, (url, sha256) in sorted(PINNED_POMS.items()):
        if key in named:
            repo.fallback_poms.setdefault(key, pinned_file(work, url, sha256, f"{key[1]}-{key[2]}.pom").read_bytes())

    nodes = repo.resolve(root, highest=bool(config.get("gradle")))

    # 3. The candidates: the modules of the tree and those the jars' pom.properties name, with their classes.
    candidates = {}
    for n in nodes:
        if n.type not in ("jar", "bundle", "", None):
            continue
        candidates.setdefault(n.key, Candidate(n.group, n.artifact, n.version))
    for scan in scans:
        for (g, a), v in scan.poms.items():
            c = candidates.get((g, a))
            if c is None or c.version != v:
                # the version the jar holds wins over the one the tree resolves
                candidates[(g, a)] = Candidate(g, a, v)
    for path in plain_jars:
        stem = re.sub(r"\.jar$", "", path.name)
        m = re.fullmatch(r"(.+?)[-_]((?:v|beta|alpha)?\d[\w.\-]*)", stem)
        name, version = (m.group(1), m.group(2)) if m else (stem, "")
        c = Candidate("", name, version, jar=path, local=True)
        candidates[("", name)] = c
    for c in candidates.values():
        load_classes(repo, c)

    # 4. Which candidates each jar bundles, and what is left over.
    own_packages = source_packages(src)
    own_prefixes = tuple(config.get("own", []))
    nesvilab_seen = {}  # (g, a) -> (version, the packages of NESVILAB_COPIES found in its classes)
    leftovers = {}
    for scan in {id(s.path): s for s in scans}.values():
        covered = set()
        presence = {}
        for c in candidates.values():
            if c.group in NESVILAB_GROUPS:
                prefixes = NESVILAB_PACKAGES.get(c.key)
                if prefixes:
                    mine = {n for n in scan.classes if n.startswith(tuple(prefixes))}
                else:
                    mine = set(c.classes or {}) & set(scan.classes)
                if mine or c.key in scan.poms:
                    copies = {what for module, packages, what in NESVILAB_COPIES if module == c.key
                              and any(n.startswith(tuple(packages)) for n in mine)}
                    nesvilab_seen.setdefault(c.key, (c.version, set()))[1].update(copies)
                    if c.key in LISTED_NESVILAB:
                        scan.modules[c.key] = c.version
                covered |= mine
                continue
            present = set(c.classes or {}) & set(scan.classes)
            if present or c.key in scan.poms:
                presence[c.key] = present
        # A class of the jar is a module's when the module's jar has it byte for byte. A module of the tree whose
        # classes there are all another module's, byte for byte, and none its own (an older module of the same
        # classes under another group, say) is not bundled.
        identical = {}  # class -> the modules whose jar has it byte for byte
        for key, present in presence.items():
            for n in present:
                if candidates[key].classes[n] == scan.classes[n]:
                    identical.setdefault(n, set()).add(key)
        for key, present in presence.items():
            c = candidates[key]
            if key not in scan.poms and present:
                mine = {n for n in present if identical.get(n) == {key}}
                unexplained = {n for n in present if not identical.get(n)}
                if not mine and not unexplained:
                    if DEBUG:
                        print(f"    {c.group}:{c.artifact}:{c.version} not bundled: its {len(present)} classes in "
                              f"the jar are those of other modules", file=sys.stderr)
                    continue
            scan.modules[key] = c.version
            covered |= present
            if DEBUG and present:
                same = sum(1 for n in present if c.classes[n] == scan.classes[n])
                print(f"    {c.group}:{c.artifact}:{c.version} {len(present)}/{len(c.classes)} classes, "
                      f"{same} identical{'' if c.exact else ' (classes of another version)'}", file=sys.stderr)
        for (g, a), v in scan.poms.items():
            if g in NESVILAB_GROUPS or is_own(tool, g, a):
                continue
            scan.modules.setdefault((g, a), v)
        rest = [n for n in scan.classes if n not in covered and package_of(n) not in own_packages
                and not (own_prefixes and n.startswith(own_prefixes))
                and package_of(n) != "" and not n.startswith("META-INF/versions/")]
        by_package = {}
        for n in rest:
            parts = n.split("/")
            by_package.setdefault("/".join(parts[:min(3, len(parts) - 1)]), []).append(n)
        leftovers[scan.path] = by_package
        if DEBUG:
            for p, ns in sorted(by_package.items()):
                print(f"    leftover {p}: {len(ns)}", file=sys.stderr)
            known = set().union(*(candidates[k].files or set() for k in scan.modules if k in candidates))
            for name in sorted(scan.files):
                if name not in known and not name.startswith("META-INF/"):
                    print(f"    resource of no module: {name}", file=sys.stderr)

    return build_result(tool, repo, scans, candidates, leftovers, nesvilab_seen, config, build_desc,
                        zip_names, src)


def own_module(tool, scans):
    for scan in scans:
        stem = re.sub(r"[-_]?\d[\w.\-]*\.jar$", "", scan.jar_name.rsplit("/", 1)[-1]).lower()
        for (g, a), v in scan.poms.items():
            if a.lower() == stem:
                return g, a, v
    return None


def is_own(tool, group, artifact):
    simple = re.sub(r"[^a-z0-9]", "", tool.name.lower())
    return re.sub(r"[^a-z0-9]", "", artifact.lower()) in (simple, simple.replace("client", "")) or \
        group in NESVILAB_GROUPS


def load_classes(repo, c):
    """Fills in the classes of candidate {c} from its jar; for a module whose version no repository has (a
    snapshot), from the nearest release, which is enough to tell which classes are its."""
    if c.jar is None:
        c.jar = repo.file(c.group, c.artifact, c.version)
    if c.jar is None and c.group:
        base = re.sub(r"-SNAPSHOT$", "", c.version)
        versions = repo.versions(c.group, c.artifact)
        if versions:
            lower = [v for v in versions if maven._version_key(v) <= maven._version_key(base)]
            near = lower[-1] if lower else versions[0]
            c.jar = repo.file(c.group, c.artifact, near)
            c.exact = False
    if c.jar is None:
        c.classes, c.files = {}, set()
        return
    try:
        with zipfile.ZipFile(c.jar) as z:
            classes, files = class_entries(z)
    except zipfile.BadZipFile:
        classes, files = {}, {}
    c.classes, c.files = classes, set(files)


EMPTY_GUAVA = "-empty-to-avoid-conflict-with-guava"


def build_result(tool, repo, scans, candidates, leftovers, nesvilab_seen, config, build_desc, zip_names,
                 src=None):
    distinct = list({id(s.path): s for s in scans}.values())
    union, held_by = {}, {}  # held_by: module -> the packages of FragPipe whose zips hold it
    for scan in distinct:
        for key, v in scan.modules.items():
            union.setdefault(key, v)
    for scan in scans:
        for key in scan.modules:
            held_by.setdefault(key, set()).update(tool.keys_of(scan.asset))
    # Guava's POM depends on listenablefuture 9999.0-empty-to-avoid-conflict-with-guava, an empty jar that keeps the
    # real one off the classpath; a jar that bundles Guava holds nothing of it.
    union = {k: v for k, v in union.items() if not v.endswith(EMPTY_GUAVA)}

    packages, missing = [], []
    for key in sorted(union, key=lambda k: (k[1].lower(), k[0])):
        version = union[key]
        c = candidates.get(key) or Candidate(key[0], key[1], version)
        packages += common.ship([package_of_module(tool, repo, c, version, distinct, missing)], held_by[key])
    packages += public_suffix_packages(distinct)
    packages += idna_packages(tool, distinct)
    # Third-party code that bundled modules hold without naming it.
    for key in sorted(union, key=lambda k: (k[1].lower(), k[0])):
        version = union[key]
        if key == NETTY_MODULE:
            packages += netty_packages(repo, version, distinct)
        elif key == ZSTD_JNI:
            packages += zstd_packages(version, distinct)
        elif key == SNAPPY_JAVA:
            packages += snappy_packages(version, distinct)
        elif key == DUCKDB_MODULE:
            # The credits of DUCKDB_CREDITS marked "unlisted" (adapted code no license is shown to need a notice for)
            # are checked in duckdb_packages but not printed; LICENSE-AUDIT.md 3.2 keeps them as an owner question.
            packages += duckdb_packages(tool, version, distinct, repo.work.parent)
        elif key == GUAVA_MODULE:
            packages += guava_packages(tool, version, distinct)
        elif key == JSCI_HOST and key in candidates:
            packages += jsci_packages(tool, repo.work.parent, candidates[key], distinct)
    if missing:
        common.warn(f"{tool.name}: no repository has " + ", ".join(f"{module_name(*k)} {v}" for k, v, _ in missing)
                    + "; the POMs and license files are those the jar keeps in META-INF/maven/<group>/<artifact>/")

    packages += mingw_packages(tool, repo.work.parent, candidates, distinct)
    packages += msvc_runtime_packages(candidates, distinct)
    packages += static_runtime_packages(candidates, distinct)
    packages += libffi_packages(candidates, distinct)


    packages += batmass_io_packages(tool, repo.work.parent, nesvilab_seen, distinct)

    packages += interim_packages(tool, repo, candidates, nesvilab_seen, distinct)

    # Classes no module accounts for.
    rest = {}
    for by_package in leftovers.values():
        for p, ns in by_package.items():
            rest.setdefault(p, set()).update(ns)
    if rest:
        common.warn(f"{tool.name}: classes of no module found here, by package: " + ", ".join(
            f"{p.replace('/', '.')} ({len(ns)})" for p, ns in sorted(rest.items())))

    packages += repo_packages(tool, repo.work.parent, src, distinct, config)
    packages += data_packages(tool, repo.work.parent, candidates, union, distinct, config)
    packages += copied_packages(tool, repo, distinct, config)

    # Files beside the jar in the zip, in folders of their own (MSFragger's ext/bruker and ext/thermo): folders that are
    # not listed but for the third-party code FOLDER_PARTS finds in them, whose own license files (an EULA) the list
    # names, and the programs of another component that TOOL_CONFIG names.
    programs = config.get("programs", {})
    extras = sorted({e for s in scans for e in s.zip_extras if "/" in e and not e.startswith(tuple(programs))})
    folders = sorted({e.rsplit("/", 1)[0] + "/" for e in extras})
    required = []
    if folders:
        for folder in folders:
            own = sorted(e for e in extras if e.startswith(folder) and "/" not in e[len(folder):]
                         and (is_license_file(e.rsplit("/", 1)[-1]) or "eula" in e.lower()))
            if not own:
                common.warn(f"{tool.name}: {folder} of the zip holds no license file of its own and is not listed")
                continue
            shipped = set().union(*(tool.keys_of(s.asset) for s in scans
                                    if any(e.startswith(folder) for e in s.zip_extras)))
            statement = common.Statement(
                "license", "the folder's own license files (an EULA), whose texts the list does not give",
                "Its files come under their own license files: "
                + (", ".join(own[:-1]) + " and " + own[-1] if len(own) > 1 else own[0]) + ".")
            if folder in FOLDER_PRODUCTS:
                product, pattern, license_, url = FOLDER_PRODUCTS[folder]
                versions = {".".join(m.groups()) for e in extras if e.startswith(folder)
                            for m in [re.match(pattern, e[len(folder):])] if m}
                if len(versions) != 1:
                    raise SystemExit(f"{tool.name}: {folder} of the zips holds {len(versions)} versions of {product} "
                                     f"by FOLDER_PRODUCTS of third_party_licenses/jar.py, not one")
                package = common.Package(f"{product} ({folder.rstrip('/')})", versions.pop(), license_, url)
                package.statements.append(statement)
                packages += common.ship([package], shipped)
                continue
            required.append(common.Required(folder, statement, frozenset(shipped)))
        packages += folder_packages(tool, repo.work.parent, scans, folders)
    lists = []
    for folder, spec in sorted(programs.items()):
        more, read = program_packages(tool, repo.work.parent, scans, folder, spec)
        packages += more
        lists.append(read)
    # and the third-party code in those programs that their component's list leaves out
    packages += folder_packages(tool, repo.work.parent, scans, [f for f in programs if f in FOLDER_PARTS])

    jars = sorted({s.zip_name for s in scans})
    source = (f"the jars in {', '.join(jars[:-1]) + ' and ' + jars[-1] if len(jars) > 1 else jars[0]}, their "
              f"pom.properties, {build_desc}, "
              + "".join(f"{read}, " for read in lists)
              + "and the POMs, jars and repositories of the bundled modules")
    # License cells that are no SPDX expression: MasterLicense.spdxIds reads no id of them, so the build checks no text
    # of license-texts/ for them. Each should say in words what its SPDX ids do not.
    for line in sorted({f"{p.name} {p.version}: {p.license}".replace("  ", " ") for p in packages
                        if p.license and not is_spdx_expression(p.license)}):
        print(f"  not an SPDX expression: {line}", file=sys.stderr)
    return common.Result(source, packages, required)



def native_places(names):
    """Where the files {names} are in a jar, in short: under the folder they share, or the names themselves."""
    parts = [n.split("/") for n in names]
    common_dirs = []
    for level in zip(*[p[:-1] for p in parts]):
        if len(set(level)) != 1:
            break
        common_dirs.append(level[0])
    base = "/".join(common_dirs) + "/" if common_dirs else ""
    below = sorted({n[len(base):].split("/", 1)[0] + ("/" if "/" in n[len(base):] else "") for n in names})
    listed = ", ".join(below[:8]) + (", ..." if len(below) > 8 else "")
    return f"under {base}: {listed}" if base else listed


def collapse_packages(packages):
    """{packages} (a.b.c) without those under another of them, and with the subpackages of one root folded into
    a.b.*."""
    roots = {}
    for p in packages:
        top = ".".join(p.split(".")[:2])
        roots.setdefault(top, set()).add(p)
    out = []
    for top, ps in sorted(roots.items()):
        out.append(next(iter(ps)) if len(ps) == 1 else top + ".*")
    return out


def module_name(group, artifact):
    return f"{group}:{artifact}" if group else artifact


def package_of_module(tool, repo, c, version, scans, missing):
    key = c.key
    if key in LISTED_NESVILAB:
        model = repo.model(c.group, c.artifact, version)
        return common.Package(module_name(*key), version, LISTED_NESVILAB[key], (model.url if model else "") or "")
    if key == ("colt", "colt"):
        return colt_package(repo, c, version, scans)
    model = repo.model(c.group, c.artifact, version) if c.group else None
    license_ = license_expression(model.licenses, key) if model else None
    url = ""
    if model:
        url = model.url or ""
        if not url.startswith("http"):
            url = model.scm_url if model.scm_url.startswith("http") else url
        if not url.startswith("http") and github_repo(model.scm_url):
            url = f"https://github.com/{github_repo(model.scm_url)}"
    if key in LICENSE_OVERRIDES:
        return override_package(tool, repo, c, version, url)
    texts = []
    jar = repo.file(c.group, c.artifact, version) if c.group else c.jar
    if jar is None and c.local:
        jar = c.jar
    if jar is not None:
        texts = jar_license_texts(jar)
    else:
        # A module no repository has (a snapshot): the license files the tool's jar keeps in its folder.
        for scan in scans:
            with zipfile.ZipFile(scan.path) as z:
                texts = jar_license_texts(z, f"META-INF/maven/{c.group}/{c.artifact}/")
            if texts:
                break
        missing.append((key, version, bool(texts)))
    if not has_license(texts) and c.group:
        sources = repo.file(c.group, c.artifact, version, "jar", "sources")
        if sources:
            more = [t for t in jar_license_texts(sources) if t[1] not in {x[1] for x in texts}]
            if has_license(more):
                texts += more
    if not has_license(texts) and model and key not in REPOSITORY_TEXTS_LEFT_OUT:
        found = source_repo(REPOSITORY_OVERRIDES.get(key), model.scm_url, model.url)
        if found:
            override = TAG_OVERRIDES.get(key)
            more, tag = repository_texts(found[0], found[1], c.artifact, version,
                                         override(version) if override else None)
            more = [t for t in more if t[1] not in {x[1] for x in texts}]
            texts += more
    apache_only = license_ == "Apache-2.0"
    without_texts = not texts
    if apache_only and texts and not has_full_apache(texts):
        apache = maven.fetch_url(APACHE_TEXT_URL, repo.work / "apache" / "LICENSE-2.0.txt")
        if apache:
            texts.append(("LICENSE-2.0.txt", decode(apache.read_bytes())))
    if key in EXTRA_JAR_TEXTS:
        texts += extra_jar_texts(key, version, jar)
    if key in THIRD_PARTY_PARTS:
        ids, more = third_party_parts(key, version, scans)
        if ids:
            license_ = " AND ".join(f"({i})" if " OR " in i else i for i in [license_ or "NOASSERTION"] + ids)
            texts += [(None, t) for t in more]
    ids = []
    if key in SHADED_MODULES:
        more_ids, more = shaded_parts(repo, key, version, model, scans)
        ids += more_ids
        texts += [(None, t) for t in more]
    if key in SOURCE_PARTS:
        more_ids, more = source_parts(tool, repo, key, version, scans)
        ids += more_ids
        texts += [(None, t) for t in more]
    if ids:
        named = [i for i in ids if i.startswith("(")]  # notices without an SPDX id, named in words after the rest
        license_ = " AND ".join(dict.fromkeys(f"({i})" if " OR " in i else i
                                              for i in [license_ or "NOASSERTION"] + ids if i not in named))
        license_ = " ".join([license_] + named)
    if key in MODULE_TEXTS:
        texts += [(None, pinned_text(tool, repo.work.parent, spec)) for spec in MODULE_TEXTS[key]]
    if apache_only and without_texts and texts and not has_full_apache(texts):
        # the texts of its third-party parts alone would hide that none of its own license is given
        apache = maven.fetch_url(APACHE_TEXT_URL, repo.work / "apache" / "LICENSE-2.0.txt")
        if apache is None:
            raise SystemExit(f"{APACHE_TEXT_URL}: not found")
        texts.append(("LICENSE-2.0.txt", decode(apache.read_bytes())))
    if license_ is None:
        if c.local:
            packages = sorted({"/".join(n.split("/")[:-1][:3]).replace("/", ".") for n in c.classes or {}} - {""})
            common.warn(f"no license is known for {module_name(*key)} {version}".rstrip() + ", a jar of the build's "
                        f"{c.jar.parent.name}/ folder that is no Maven module (packages "
                        f"{', '.join(collapse_packages(packages))})")
        else:
            why = "its POM declares no license" if model else "no POM of it is found"
            common.warn(f"no license is known for {module_name(*key)} {version}: {why}")
    if DEBUG:
        print(f"  {module_name(*key)} {version}: {license_} {url} texts={[n for n, _ in texts]}", file=sys.stderr)
    unique = {}
    for _, t in texts:
        unique.setdefault(common.normalized(t), t)
    return common.Package(module_name(*key), version, license_, url, list(unique.values()))
