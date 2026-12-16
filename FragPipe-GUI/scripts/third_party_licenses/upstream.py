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

"""What the rust, go, dotnet and native kinds share: license texts read from an upstream repository at a tag or
commit, the build-info.json of a tool's release, the files of a release zip or tar archive, and the printable strings
and headers of a binary (read as data; nothing from a download is ever run)."""

import http.client
import io
import json
import re
import subprocess
import tarfile
import time
import urllib.error
import urllib.request
import zipfile
from pathlib import Path

from . import common


def decode(data):
    """{data} as text: UTF-8 (without a BOM) where it is, else Latin-1, so that no byte of a license text is lost."""
    if data.startswith(b"\xef\xbb\xbf"):
        data = data[3:]
    try:
        return data.decode("utf-8")
    except UnicodeDecodeError:
        return data.decode("latin-1")


def gh_api(args):
    """The output (bytes) of `gh api {args}`, tried up to four times when the network fails; a missing file (HTTP
    404) fails at once with CalledProcessError."""
    for attempt in range(4):
        result = subprocess.run(["gh", "api"] + args, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
        if result.returncode == 0:
            return result.stdout
        err = result.stderr.decode("utf-8", "replace")
        if "404" in err or "Not Found" in err or attempt == 3:
            raise subprocess.CalledProcessError(result.returncode, ["gh", "api"] + args, result.stdout, err)
        time.sleep(5 * (attempt + 1))


def github_file(repo, ref, path):
    """The bytes of {path} in the GitHub repository {repo} (owner/name) at {ref} (a tag, branch or commit)."""
    return gh_api(["-H", "Accept: application/vnd.github.raw", f"repos/{repo}/contents/{path}?ref={ref}"])


def github_text(repo, ref, path):
    return decode(github_file(repo, ref, path))


def github_list(repo, ref, path=""):
    """The names of the entries of the folder {path} of {repo} at {ref}."""
    return gh_api([f"repos/{repo}/contents/{path}?ref={ref}", "--jq", ".[].name"]).decode("utf-8").split()


def github_tags(repo):
    return gh_api(["--paginate", f"repos/{repo}/tags", "--jq", ".[].name"]).decode("utf-8").split()


def url_bytes(url):
    """The bytes at {url}; a failure of the network or of the server (an error 5xx, a cut-off read) is tried again
    three times, an error 4xx is not."""
    request = urllib.request.Request(url, headers={"User-Agent": "FragPipe third-party-licenses.py"})
    for attempt in range(4):
        try:
            with urllib.request.urlopen(request, timeout=120) as response:
                return response.read()
        except urllib.error.HTTPError as e:
            if e.code < 500 or attempt == 3:
                raise
        except (OSError, http.client.HTTPException):
            if attempt == 3:
                raise
        time.sleep(5 * (attempt + 1))


def nuget_nuspec(package_id, version):
    """The .nuspec of the NuGet package {package_id} {version}, as text."""
    lid, lver = package_id.lower(), version.lower()
    return decode(url_bytes(f"https://api.nuget.org/v3-flatcontainer/{lid}/{lver}/{lid}.nuspec"))


def nuget_package(package_id, version, work):
    """The path of the .nupkg (a zip) of the NuGet package {package_id} {version}, downloaded into {work}."""
    lid, lver = package_id.lower(), version.lower()
    dest = Path(work) / "nuget"
    dest.mkdir(parents=True, exist_ok=True)
    path = dest / f"{lid}.{lver}.nupkg"
    if not path.is_file():
        path.write_bytes(url_bytes(f"https://api.nuget.org/v3-flatcontainer/{lid}/{lver}/{lid}.{lver}.nupkg"))
    return path


def build_info(tool, work):
    """The build-info.json of the tool's release in the store (it names the toolchains of the build), or None."""
    dest = Path(work) / "build-info"
    dest.mkdir(parents=True, exist_ok=True)
    store = tool.store.replace("https://github.com/", "")
    result = subprocess.run(["gh", "release", "download", f"{tool.name}-{tool.version}", "-R", store,
                             "-p", "build-info.json", "-D", str(dest), "--clobber"],
                            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
    path = dest / "build-info.json"
    if result.returncode != 0 or not path.is_file():
        return None
    return json.loads(path.read_text(encoding="utf-8"))


def zip_members(path):
    with zipfile.ZipFile(path) as z:
        return [i.filename for i in z.infolist() if not i.is_dir()]


def zip_read(path, member):
    with zipfile.ZipFile(path) as z:
        return z.read(member)


def tar_text(data, member):
    """The file {member} of the (compressed) tar archive {data}, as text."""
    with tarfile.open(fileobj=io.BytesIO(data)) as t:
        return decode(t.extractfile(member).read())


def strings(data, minimum=5):
    """The printable ASCII runs of {data} and its UTF-16LE runs, as `strings -a -e l` gives them."""
    out = [m.group().decode("ascii") for m in re.finditer(rb"[\x20-\x7e]{%d,}" % minimum, data)]
    out += [m.group().decode("utf-16le") for m in re.finditer(rb"(?:[\x20-\x7e]\x00){%d,}" % minimum, data)]
    return out


def first_match(pattern, lines):
    """The first group of the first line of {lines} that {pattern} matches, or None."""
    rx = re.compile(pattern)
    for line in lines:
        m = rx.search(line)
        if m:
            return m.group(1)
    return None


def pe_version(data):
    """The FileVersion and ProductVersion strings of the version resource of the PE file {data}, as a dict (empty
    when it has none)."""
    out = {}
    found = version_block(data)
    if not found:
        return out
    block, _ = found
    for key in ("FileVersion", "ProductVersion", "ProductName", "FileDescription", "CompanyName", "LegalCopyright"):
        needle = b"\x01\x00" + key.encode("utf-16le") + b"\x00\x00"  # wType 1 (text), then the key
        i = block.find(needle)
        if i < 0:
            continue
        j = i + len(needle)
        j += (4 - j % 4) % 4  # the value starts at a 32-bit boundary of the block
        end = j
        while end + 1 < len(block) and block[end:end + 2] != b"\x00\x00":
            end += 2
        value = block[j:end].decode("utf-16le", "replace").strip()
        if value:
            out[key] = value
    return out


def version_block(data):
    """(the VS_VERSIONINFO resource of the PE file {data}, offset of its VS_FIXEDFILEINFO in it), or None."""
    key = "VS_VERSION_INFO".encode("utf-16le") + b"\x00\x00"
    i = data.find(key)
    while i >= 6:
        start = i - 6
        length = int.from_bytes(data[start:start + 2], "little")
        j = i + len(key) - start
        j += (4 - j % 4) % 4
        block = data[start:start + length]
        if block[j:j + 8] == b"\xbd\x04\xef\xfe\x00\x00\x01\x00":
            return block, j
        i = data.find(key, i + 1)
    return None


def pe_fixed_version(data):
    """The file version of the VS_FIXEDFILEINFO of the PE file {data} as a.b.c.d, or None."""
    found = version_block(data)
    if not found:
        return None
    block, i = found
    ms = int.from_bytes(block[i + 8:i + 12], "little")
    ls = int.from_bytes(block[i + 12:i + 16], "little")
    return f"{ms >> 16}.{ms & 0xffff}.{ls >> 16}.{ls & 0xffff}"


def pe_sections(data):
    """(offset of the optional header, its magic, [(virtual address, size, file offset)] of the sections) of the PE
    file {data}."""
    pe = int.from_bytes(data[0x3c:0x40], "little")
    count = int.from_bytes(data[pe + 6:pe + 8], "little")
    size = int.from_bytes(data[pe + 20:pe + 22], "little")
    opt = pe + 24
    sections = []
    for i in range(count):
        s = opt + size + 40 * i
        vsize, va, rsize, raw = (int.from_bytes(data[s + k:s + k + 4], "little") for k in (8, 12, 16, 20))
        sections.append((va, max(vsize, rsize), raw))
    return opt, int.from_bytes(data[opt:opt + 2], "little"), sections


def pe_imports(data):
    """The names of the DLLs that the import table of the PE file {data} names, in its order."""
    opt, magic, sections = pe_sections(data)
    directory = opt + (96 if magic == 0x10b else 112) + 8  # entry 1 of the data directories: the import table

    def offset(rva):
        return next((rva - va + raw for va, size, raw in sections if va <= rva < va + size), None)

    names, at = [], offset(int.from_bytes(data[directory:directory + 4], "little"))
    while at is not None:
        name_rva = int.from_bytes(data[at + 12:at + 16], "little")
        if not name_rva:
            break
        start = offset(name_rva)
        names.append(data[start:data.index(b"\0", start)].decode("ascii", "replace"))
        at += 20
    return names


def pe_machine(data):
    """x86, x64 or the machine number of the PE file {data}."""
    pe = int.from_bytes(data[0x3c:0x40], "little")
    machine = int.from_bytes(data[pe + 4:pe + 6], "little")
    return {0x14c: "x86", 0x8664: "x64"}.get(machine, hex(machine))


def elf_interpreter(data):
    """Whether the 64-bit little-endian ELF file {data} has a program interpreter, i.e. is linked dynamically."""
    phoff = int.from_bytes(data[32:40], "little")
    size, count = int.from_bytes(data[54:56], "little"), int.from_bytes(data[56:58], "little")
    return any(int.from_bytes(data[phoff + i * size:phoff + i * size + 4], "little") == 3 for i in range(count))


def repo_license_text(tool, license_id):
    """The text of {license_id} that FragPipe keeps in license-texts/ of its repository (for licenses FragPipe's own
    list gives, such as the Design Science License of Unimod), or None."""
    path = Path(tool.repo_root) / "license-texts" / f"{license_id}.txt"
    return path.read_text(encoding="utf-8") if path.is_file() else None


def package(name, version, license, url="", texts=(), source="", library_file=False):
    return common.Package(name, version or "", license or "NOASSERTION", url or "", [t for t in texts if t], source,
                          library_file)
