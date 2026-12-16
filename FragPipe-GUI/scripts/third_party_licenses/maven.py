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

"""Maven modules for the jar kind: their POMs (with the parent chain, properties and imported BOMs), the dependency
tree a POM resolves to, and their jars. Files come from the Gradle cache when it holds them, else from Maven Central,
downloaded into the tool's work folder. Files are read as data; nothing in them is run."""

import hashlib
import json
import re
import urllib.error
import urllib.parse
import urllib.request
import xml.etree.ElementTree as ET
from collections import deque
from dataclasses import dataclass, field
from pathlib import Path

CENTRAL = "https://repo1.maven.org/maven2/"
GRADLE_CACHE = Path.home() / ".gradle" / "caches" / "modules-2" / "files-2.1"
USER_AGENT = "FragPipe third-party-licenses.py"


def fetch_url(url, dest):
    """Downloads {url} to {dest}; None when the server has no such file."""
    if dest.is_file():
        return dest
    dest.parent.mkdir(parents=True, exist_ok=True)
    request = urllib.request.Request(url, headers={"User-Agent": USER_AGENT})
    try:
        with urllib.request.urlopen(request, timeout=120) as response:
            data = response.read()
    except urllib.error.HTTPError as e:
        if e.code in (403, 404, 410):
            return None
        raise
    tmp = dest.with_name(dest.name + ".part")
    tmp.write_bytes(data)
    tmp.replace(dest)
    return dest


@dataclass(frozen=True)
class Dep:
    group: str
    artifact: str
    version: str
    scope: str = ""
    type: str = "jar"
    classifier: str = ""
    optional: bool = False
    exclusions: tuple = ()  # (group, artifact), either may be *

    @property
    def key(self):
        return self.group, self.artifact


@dataclass
class Model:
    """A POM with its parents applied and its properties filled in."""
    group: str
    artifact: str
    version: str
    packaging: str
    name: str
    url: str
    scm_url: str
    licenses: list  # (name, url)
    managed: dict  # (group, artifact) -> Dep
    deps: list
    repositories: list = field(default_factory=list)


@dataclass
class Node:
    """A module of a resolved dependency tree: {depth} 1 for a dependency the build names, {via} the module that
    brought it in."""
    group: str
    artifact: str
    version: str
    scope: str
    type: str
    depth: int
    via: tuple = None

    @property
    def key(self):
        return self.group, self.artifact


def _strip(root):
    for e in root.iter():
        if isinstance(e.tag, str) and "}" in e.tag:
            e.tag = e.tag.split("}", 1)[1]
    return root


def _text(e, path, default=""):
    x = e.find(path) if e is not None else None
    return x.text.strip() if x is not None and x.text else default


def parse_pom(data):
    """The parts of a POM this module uses, before inheritance and interpolation."""
    root = _strip(ET.fromstring(data))
    parent = root.find("parent")

    def deps(container):
        out = []
        for d in container.findall("dependency") if container is not None else []:
            out.append({"group": _text(d, "groupId"), "artifact": _text(d, "artifactId"),
                        "version": _text(d, "version"), "scope": _text(d, "scope"),
                        "type": _text(d, "type", "jar"), "classifier": _text(d, "classifier"),
                        "optional": _text(d, "optional"),
                        "exclusions": [(_text(x, "groupId", "*"), _text(x, "artifactId", "*"))
                                       for x in d.findall("exclusions/exclusion")]})
        return out

    props = {}
    for p in root.find("properties") if root.find("properties") is not None else []:
        if isinstance(p.tag, str):
            props[p.tag] = (p.text or "").strip()
    return {
        "group": _text(root, "groupId"), "artifact": _text(root, "artifactId"), "version": _text(root, "version"),
        "packaging": _text(root, "packaging", "jar"), "name": _text(root, "name"), "url": _text(root, "url"),
        "scm_url": _text(root, "scm/url") or _text(root, "scm/connection") or _text(root, "scm/developerConnection"),
        "parent": (_text(parent, "groupId"), _text(parent, "artifactId"), _text(parent, "version"))
        if parent is not None else None,
        "properties": props,
        "licenses": [(_text(x, "name"), _text(x, "url")) for x in root.findall("licenses/license")],
        "licenses_declared": root.find("licenses") is not None,
        "managed": deps(root.find("dependencyManagement/dependencies")),
        "deps": deps(root.find("dependencies")),
        "repositories": [_text(r, "url") for r in root.findall("repositories/repository")],
    }


_PROP = re.compile(r"\$\{([^}]+)\}")


def _interpolate(value, props):
    for _ in range(10):
        new = _PROP.sub(lambda m: props.get(m.group(1), m.group(0)), value)
        if new == value:
            break
        value = new
    return value


def _version_key(v):
    parts = re.split(r"[.\-]", v)
    return [(0, int(p), "") if p.isdigit() else (1, 0, p.lower()) for p in parts]


class Repository:
    """Where POMs and jars are read from: files given locally (embedded POMs, a build's lib/ folder), the Gradle
    cache, then Maven Central and the repositories POMs name, downloaded into {work}/maven."""

    def __init__(self, work):
        self.work = Path(work) / "maven"
        self.local_poms = {}  # (g, a, v) -> bytes, read before any repository
        self.fallback_poms = {}  # (g, a, v) -> bytes, read when no repository has the POM (as jars embed them)
        self.local_jars = {}  # (g, a, v) -> Path
        self.remotes = [CENTRAL]
        self.dead = set()
        self._raw = {}
        self._models = {}

    def add_remote(self, url):
        url = url if url.endswith("/") else url + "/"
        if url.startswith("https://") and url not in self.remotes:
            self.remotes.append(url)

    def _path(self, g, a, v, name):
        return "/".join(g.split(".")) + f"/{a}/{v}/{name}"

    def file(self, g, a, v, ext="jar", classifier=""):
        """The file of module g:a:v (with {classifier}), or None when no repository has it."""
        if ext == "jar" and not classifier and (g, a, v) in self.local_jars:
            return self.local_jars[(g, a, v)]
        name = f"{a}-{v}" + (f"-{classifier}" if classifier else "") + f".{ext}"
        cached = GRADLE_CACHE / g / a / v
        if cached.is_dir():
            for hit in cached.glob(f"*/{name}"):
                return hit
        dest = self.work / g / a / v / name
        if dest.is_file():
            return dest
        miss = dest.with_name(name + ".missing")
        if miss.is_file():
            return None
        for remote in self.remotes:
            if remote in self.dead:
                continue
            try:
                got = fetch_url(remote + self._path(g, a, v, name), dest)
            except (urllib.error.URLError, TimeoutError, ConnectionError) as e:
                if remote == CENTRAL:
                    raise
                # a repository some POM names that is gone or broken (an expired certificate, say)
                self.dead.add(remote)
                print(f"  skipping the repository {remote}: {e}", flush=True)
                continue
            if got:
                return got
        miss.parent.mkdir(parents=True, exist_ok=True)
        miss.write_text("")
        return None

    def versions(self, g, a):
        """The versions of g:a that Maven Central lists, oldest first."""
        dest = self.work / g / a / "maven-metadata.xml"
        got = fetch_url(CENTRAL + "/".join(g.split(".")) + f"/{a}/maven-metadata.xml", dest)
        if not got:
            return []
        root = _strip(ET.fromstring(got.read_bytes()))
        return [v.text.strip() for v in root.findall("versioning/versions/version") if v.text]

    def raw(self, g, a, v):
        key = (g, a, v)
        if key not in self._raw:
            data = self.local_poms.get(key)
            if data is None:
                path = self.file(g, a, v, "pom")
                data = path.read_bytes() if path else self.fallback_poms.get(key)
            try:
                self._raw[key] = parse_pom(data) if data else None
            except ET.ParseError:
                self._raw[key] = None
        return self._raw[key]

    def model(self, g, a, v, raw=None):
        """The effective model of g:a:v (or of the POM {raw}), None when its POM cannot be read."""
        key = (g, a, v)
        if raw is None and key in self._models:
            return self._models[key]
        chain = []
        r = raw if raw is not None else self.raw(g, a, v)
        seen = set()
        while r is not None:
            chain.append(r)
            p = r["parent"]
            if not p or p in seen:
                break
            seen.add(p)
            r = self.raw(*p)
        if not chain:
            if raw is None:
                self._models[key] = None
            return None
        chain.reverse()  # eldest first
        props, licenses, name, repositories = {}, [], "", []
        group = version = ""
        groups = []
        for r in chain:
            props.update(r["properties"])
            group = r["group"] or (r["parent"][0] if r["parent"] else group)
            groups.append(group)
            version = r["version"] or (r["parent"][2] if r["parent"] else version)
            if r["licenses_declared"] and r["licenses"]:
                licenses = r["licenses"]
            repositories += r["repositories"]
        own = chain[-1]
        # The project's URL and SCM URL: its own, else those of the nearest parent of its group (a generic parent
        # such as org.sonatype.oss:oss-parent names no project of the module).
        url = scm = ""
        for r, g in zip(reversed(chain), reversed(groups)):
            if r is not own and not (group == g or group.startswith(g + ".")):
                continue
            url = url or r["url"]
            scm = scm or r["scm_url"]
        name = own["name"]
        builtins = {"project.groupId": group, "pom.groupId": group, "groupId": group,
                    "project.artifactId": own["artifact"], "pom.artifactId": own["artifact"],
                    "artifactId": own["artifact"],
                    "project.version": version, "pom.version": version, "version": version}
        if own["parent"]:
            builtins.update({"project.parent.version": own["parent"][2], "parent.version": own["parent"][2],
                             "project.parent.groupId": own["parent"][0], "parent.groupId": own["parent"][0]})
        props = {**props, **builtins}
        for k in list(props):
            props[k] = _interpolate(props[k], props)

        def dep(d):
            return Dep(_interpolate(d["group"], props), _interpolate(d["artifact"], props),
                       _interpolate(d["version"], props), _interpolate(d["scope"], props),
                       _interpolate(d["type"], props) or "jar", _interpolate(d["classifier"], props),
                       _interpolate(d["optional"], props) == "true",
                       tuple((_interpolate(x[0], props), _interpolate(x[1], props)) for x in d["exclusions"]))

        managed = {}
        for r in chain:
            for d in map(dep, r["managed"]):
                if d.scope == "import" and d.type == "pom":
                    bom = self.model(d.group, d.artifact, _pick(d.version))
                    if bom:
                        for k, m in bom.managed.items():
                            managed.setdefault(k, m)
                else:
                    managed[d.key] = d
        deps = []
        for r in chain:
            for d in map(dep, r["deps"]):
                m = managed.get(d.key)
                if m:
                    d = Dep(d.group, d.artifact, d.version or m.version, d.scope or m.scope, d.type,
                            d.classifier, d.optional, d.exclusions or m.exclusions)
                deps.append(d)
        result = Model(group, own["artifact"], version, own["packaging"], _interpolate(name, props),
                       _interpolate(url, props), _interpolate(scm, props),
                       [(_interpolate(n, props), _interpolate(u, props)) for n, u in licenses],
                       managed, deps, repositories)
        if raw is None:
            self._models[key] = result
        return result

    def resolve(self, root, highest=False, forced=None):
        """The modules {root} (a Model) depends on, transitively, with Maven's choice of versions (the nearest
        declaration wins and the root's dependencyManagement pins transitive versions), or Gradle's when {highest}
        (the highest version requested wins). Test and provided dependencies of the root are kept, with their own
        dependencies; optional and excluded ones below the root are not."""
        forced = dict(forced or {})
        for _ in range(8):
            selected, requested = self._walk(root, forced)
            if not highest:
                return list(selected.values())
            changed = False
            for key, versions in requested.items():
                best = max(versions, key=_version_key)
                if key in selected and selected[key].version != best and forced.get(key) != best:
                    forced[key] = best
                    changed = True
            if not changed:
                return list(selected.values())
        return list(selected.values())

    def _walk(self, root, forced):
        managed = root.managed
        selected, requested = {}, {}
        queue = deque((d, 1, frozenset(), d.scope or "compile", None) for d in root.deps)
        while queue:
            d, depth, excluded, scope, via = queue.popleft()
            key = d.key
            version = d.version
            if depth > 1 and key in managed and managed[key].version:
                version = managed[key].version
            if not version and key in managed:
                version = managed[key].version
            version = forced.get(key, _pick(version))
            requested.setdefault(key, set()).add(version)
            if key in selected or not version:
                continue
            selected[key] = Node(d.group, d.artifact, version, scope, d.type, depth, via)
            model = self.model(d.group, d.artifact, version)
            if model is None:
                continue
            for remote in model.repositories:
                self.add_remote(remote)
            below = excluded | frozenset(d.exclusions)
            for c in model.deps:
                cs = c.scope or "compile"
                if cs in ("test", "provided", "system", "import") or c.optional:
                    continue
                if any(_matches(x, c.key) for x in below):
                    continue
                if scope in ("test", "provided"):
                    new = scope
                else:
                    new = "runtime" if "runtime" in (scope, cs) else "compile"
                queue.append((c, depth + 1, below, new, key))
        return selected, requested

    def search_sha1(self, path):
        """The (group, artifact, version) Maven Central lists for the jar {path}, or None."""
        sha1 = hashlib.sha1(Path(path).read_bytes()).hexdigest()
        url = "https://search.maven.org/solrsearch/select?" + urllib.parse.urlencode(
            {"q": f'1:"{sha1}"', "rows": "5", "wt": "json"})
        dest = self.work / "search" / f"{sha1}.json"
        try:
            got = fetch_url(url, dest)
        except (urllib.error.URLError, TimeoutError):
            return None
        if not got:
            return None
        try:
            docs = json.loads(got.read_text(encoding="utf-8"))["response"]["docs"]
        except (ValueError, KeyError):
            return None
        return (docs[0]["g"], docs[0]["a"], docs[0]["v"]) if docs else None


def _matches(pattern, key):
    return pattern[0] in ("*", key[0]) and pattern[1] in ("*", key[1])


def _pick(version):
    """A plain version for {version}, which may be a range such as [1.0,2.0)."""
    if not version or version[0] not in "[(":
        return version
    lo, _, hi = version.strip("[]()").partition(",")
    if hi.strip() and version.endswith("]"):
        return hi.strip()
    return lo.strip() or hi.strip()
