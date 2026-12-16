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

"""FragPipe-GUI's Java libraries: the jars of lib/, the same in every package.

Gradle resolves them for the GUI's runtime class path, and printLibraries of FragPipe-GUI/build.gradle names each with
its Maven module. Each jar is its module's own, so each module is listed as jar.py lists a module that a fat jar
bundles: under the license its POM (or a parent POM) declares, with the license files of its jar, else of its
-sources.jar, else of its repository at the tag of its version, and with the third-party code that jar.py knows a module
to hold (the natives of zstd-jni and snappy-java, the Public Suffix List in okhttp and Guava, and the like). A module
whose pom.properties a jar holds besides its own (one it shades) is listed with it. batmass-io, which components.json
pins and the GUI takes from tools/lib, is listed under its license with the NOTICE of its release zip and the NOTICE the
repository keeps for it in lib/licenses/batmass-io/ (the code of others in its own source), and what it bundles as its
own list (kind jar) finds it, each named "(in batmass-io <version>)". A text that a jar of lib/ carries as a license
file is named by its path in the jar, "<jar>!/<path>", and not copied (jar_files).

The list is lib/THIRD-PARTY-LICENSES.txt, as the packages hold it; its first line names no version, as the build
checks it against the jars of lib/ instead (Licenses.java). Make it again after a change to the GUI's dependencies or to
batmass-io's version:

    python FragPipe-GUI/scripts/third-party-licenses.py fragpipe-gui"""

import json
import os
import zipfile
from pathlib import Path

from . import common, jar, maven

# The name of the list in TOOLS of third-party-licenses.py; no component of components.json has it.
NAME = "fragpipe-gui"
# Where the repository keeps the list, relative to its root: its path in the packages. LIBRARY_LIST of Licenses.java.
OUTPUT = Path("lib", common.OUTPUT_NAME)
# Its first line, which names no version: the build checks the list against the jars of lib/ (JARS) instead.
HEADER = "Third-party licenses of the libraries in lib/"
# The file names of the jars of lib/ the list was made for, one per line after a comment, which the build checks
# against lib/ (LIBRARY_JARS of Licenses.java); no package holds it.
JARS = Path("lib", "THIRD-PARTY-LICENSES-jars.txt")
JARS_COMMENT = ("# The jars of lib/ that THIRD-PARTY-LICENSES.txt lists, which the package build checks against lib/; "
                "third-party-licenses.py fragpipe-gui writes both.")
BATMASS_IO = "batmass-io"
# The heading of the list's section that names the texts the jars carry by their paths in the jars (jar_files).
FILES_HEADING = "License files in the jars of lib/ (<jar>!/<path in the jar>)"


def tool(manifest, repo_root):
    """The jars of lib/ as a Tool: one asset, which every package holds."""
    return common.Tool(NAME, "", None, "https://github.com/Nesvilab/FragPipe", None, manifest["store"],
                       [common.Asset("lib", None, None, "any")], Path(repo_root))


def libraries(repo_root):
    """The jars of lib/, as printLibraries of FragPipe-GUI/build.gradle gives them: [((group, artifact, version) or None
    for a jar that is no Maven module, the jar's path)]."""
    gui = Path(repo_root, "FragPipe-GUI")
    # gradlew through sh, as the workflows run it: Git keeps it without the executable bit
    gradlew = [str(gui / "gradlew.bat")] if os.name == "nt" else ["sh", str(gui / "gradlew")]
    out = common.run(gradlew + ["-q", "printLibraries"], cwd=gui, capture=True)
    jars = []
    for line in out.splitlines():
        if "\t" not in line:
            continue
        module, path = line.split("\t", 1)
        jars.append((None if module == "-" else tuple(module.split(":", 2)), Path(path.strip())))
    if not jars:
        raise SystemExit(f"gradlew printLibraries in {gui} named no jar")
    return jars


def collect(tool, options, work):
    """The modules of the jars of lib/, each module's jars (natives come as jars of their own, with a classifier) on
    their own, so that a module another jar shades is listed at the version that jar holds, "(in <the module of that
    jar>)", and jar.py's checks of the code a module holds see that module's classes alone. The texts the repository
    keeps for a library in lib/licenses/<its artifact>/ (those its jar does not carry) are its texts too."""
    work = Path(work)
    repo = maven.Repository(work)
    asset = tool.assets[0]
    modules, batmass = {}, None  # (group, artifact) -> (version, [its scans])
    jars = libraries(tool.repo_root)
    for coords, path in jars:
        if coords is None:
            if path.name.startswith(BATMASS_IO + "-"):
                batmass = path
                continue
            raise SystemExit(f"lib/{path.name} is no Maven module, and gui.py of third_party_licenses lists none")
        g, a, v = coords
        if v.endswith(jar.EMPTY_GUAVA):
            continue  # an empty jar that keeps the real listenablefuture off the class path
        scan = jar.scan_jar(asset, "lib", path.name, path, [])
        scan.modules[(g, a)] = v
        for (pg, pa), pv in scan.poms.items():
            if pg not in jar.NESVILAB_GROUPS:
                scan.modules.setdefault((pg, pa), pv)
        if (g, a, v) not in repo.local_jars or path.name == f"{a}-{v}.jar":
            repo.local_jars[(g, a, v)] = path
        modules.setdefault((g, a), (v, []))[1].append(scan)
    packages = []
    for key, (version, scans) in sorted(modules.items(), key=lambda m: (m[0][1].lower(), m[0][0])):
        c = jar.Candidate(*key, version, jar=repo.local_jars[(*key, version)])
        jar.load_classes(repo, c)
        found = jar.build_result(tool, repo, scans, {key: c}, {}, {}, {}, "the modules printLibraries names",
                                 ["lib"]).packages
        own = jar.module_name(*key)
        for p in found:
            if p.name == own:
                p.texts += kept_texts(tool.repo_root, key[1])
            elif "(in " not in p.name:
                p.name = f"{p.name} (in {own} {version})"
        packages += found
    if batmass is not None:
        packages += batmass_io_packages(tool, batmass, work)
    result = common.Result("the jars of lib/ that printLibraries of FragPipe-GUI/build.gradle names, their POMs, "
                           "jars and repositories, and the texts of lib/licenses/", packages,
                           files=jar_files(tool, jars), files_heading=FILES_HEADING)
    result.jars = sorted(path.name for _, path in jars)
    return result


def jar_files(tool, jars):
    """The license files the jars of lib/ {jars} carry, as shipped_files of common.py gives those of a release zip, each
    at "<jar>!/<its path in the jar>": the list names a text that a jar carries by that path instead of copying it."""
    files = {}
    for _, path in sorted(jars, key=lambda j: j[1].name):
        with zipfile.ZipFile(path) as z:
            common.license_files(z, tool.keys(), files, f"{path.name}!/")
    return files


def kept_texts(repo_root, artifact):
    """The texts the repository keeps for the library {artifact} in lib/licenses/<artifact>/: those its jar does not
    carry."""
    folder = Path(repo_root, "lib", "licenses", artifact)
    if not folder.is_dir():
        return []
    return [jar.decode(f.read_bytes()) for f in sorted(folder.rglob("*")) if f.is_file()]


def batmass_io_packages(tool, path, work):
    """batmass-io, whose jar is {path}, and what it bundles, as its own list finds it (kind jar), each named
    "(in batmass-io <version>)"."""
    manifest = json.loads((tool.repo_root / "components.json").read_text(encoding="utf-8"))
    own = common.Tool.of(manifest, BATMASS_IO, tool.repo_root)
    if path.name != f"{BATMASS_IO}-{own.version}.jar":
        raise SystemExit(f"lib/ holds {path.name}, but components.json pins {BATMASS_IO} {own.version}")
    notices = []
    for asset in own.assets:
        with zipfile.ZipFile(own.zip(asset, work)) as z:
            notices += [jar.decode(z.read(n)) for n in z.namelist() if n.upper() == "NOTICE"]
    # the NOTICE the repository keeps for it (lib/licenses/batmass-io/NOTICE): the code of others in its own source,
    # which no file of its jar names
    notices += kept_texts(tool.repo_root, BATMASS_IO)
    package = common.Package(BATMASS_IO, own.version, own.license, "", notices)
    bundled = jar.collect(own, {"kind": "jar"}, work / BATMASS_IO).packages
    for p in bundled:
        where = f"in {BATMASS_IO} {own.version}"
        p.name = p.name[:-1] + f", {where})" if p.name.endswith(")") and "(in " in p.name else f"{p.name} ({where})"
    return common.ship([package] + bundled, tool.keys())


def write(tool, result):
    """Writes lib/THIRD-PARTY-LICENSES.txt, and the names of the jars it was made for, and returns [(path, number of
    packages)]."""
    text = common.render(tool, result)
    out = tool.repo_root / OUTPUT
    out.parent.mkdir(parents=True, exist_ok=True)
    out.write_text(HEADER + "\n" + text.split("\n", 1)[1], encoding="utf-8", newline="\n")
    (tool.repo_root / JARS).write_text("\n".join([JARS_COMMENT] + result.jars) + "\n", encoding="utf-8", newline="\n")
    return [(out, len(result.packages))]
