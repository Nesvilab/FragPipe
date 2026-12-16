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

""".NET programs (opair): the NuGet packages whose assemblies the release zip holds, from its *.deps.json.

A package of the deps.json is listed when the zip holds one of its runtime assemblies; reference packages that
bring no file are left out. Its license is the expression of its .nuspec, or else the license its licenseUrl names;
its texts are the license file the .nuspec names in the .nupkg, else the license files of the .nupkg, else those of
its repository at the commit the .nuspec records, at the commit of its release that RELEASE_COMMITS gives, or at the
tag of its version (of the form PACKAGE_REPOS gives, else v<version> or <version>). Files that come inside a package but
are of another product (RawFileReader in mzLib) are listed by hand, and so is the code the tool's own assemblies
derive from (MetaMorpheus in opair), with its license text at a pinned commit. The .NET runtime is listed only when
the zip bundles it (a self-contained app); the application host (the .exe dotnet writes for the app) is always
listed."""

import hashlib
import html
import io
import json
import re
import subprocess
import textwrap
import zipfile
from pathlib import PurePosixPath

from . import common, upstream
from .go import classify

LICENSE_NAME = re.compile(r"^(licen[cs]e|copying|copyright|notice|third-party-notices)([-._ ].*)?$", re.I)
GPL3_URL = "https://www.gnu.org/licenses/gpl-3.0.txt"
# What the list says of RawFileReader (ThermoFisher.CommonCore.*.dll, which come in the mzLib package): where its
# license is, which is not among the texts of the list, and the restriction on its users that its clause 3.3 asks
# whoever distributes it to impose. opair's zip holds the license as RawFileReader-License.doc from 1.1.11, the same
# file as License.doc beside MSFragger's reader in tools/engines/msfragger/ext/thermo, where
# RawFileReader-License.txt is its text (license-texts/LicenseRef-RawFileReader.txt points there).
RAWFILEREADER_STATEMENTS = [
    common.Statement("license", "RawFileReader License (a document, whose text the list does not give)",
                     "Its license is RawFileReader-License.doc beside this list."),
    common.Statement("restriction", "RawFileReader License 3.3",
                     "As that license requires, users of FragPipe may not redistribute RawFileReader to others."),
]
# NuGet packages that publish no license file and name no copyright holder, by (id, version): the list gives the
# standard text of the license their .nuspec states, with no copyright line, and does not warn of them. Each is checked
# to still name no holder in its .nuspec. SpectralAveraging 1.0.6 (MIT, published 2022-10-06; opair has it through
# mzLib 1.0.537, which depends on it and does not build it): the repository its .nuspec names,
# smith-chem-wisc/SpectralAveraging, is gone; avcarr2/SpectralAveraging holds its history, and at dfd93312
# (2022-10-06, Version 1.0.6 in its .csproj) has no license file and no copyright line in any file. Its .nuspec's
# <copyright> and its DLL's LegalCopyright are empty. mzLib's LICENSE at 1.0.537 is the LGPL-3.0's text, which names
# no holder.
NO_HOLDER = {("SpectralAveraging", "1.0.6")}
# Where the source code is of the packages whose licenses ask for it (LGPL, MPL).
SOURCES = {
    "mzLib": "https://github.com/smith-chem-wisc/mzLib/tree/{version}",
    "OpenMcdf": "https://github.com/ironfede/openmcdf/tree/v{version}",
    "OpenMcdf.Extensions": "https://github.com/ironfede/openmcdf/tree/v{version}",
    "NetSerializer": "https://github.com/tomba/netserializer/tree/0b0b5c782a2dc017bb1e8b14ae9cec47bcb4d975",
}
# The commit of a release of a package whose .nuspec records none and whose repository tags none, by (repository,
# version): the license files of the repository there are its texts. A new version finds none, and is warned of, until
# its commit is added here. NetSerializer 4.1.1: "Bump version to 4.1.1" (2019-09-29). SharpLearning 0.28.0 (its six
# packages, published 2018-05-22 17:10 UTC): de95f7f1 (15:31 UTC that day), the last commit before them.
RELEASE_COMMITS = {
    ("tomba/netserializer", "4.1.1"): "0b0b5c782a2dc017bb1e8b14ae9cec47bcb4d975",
    ("mdabros/SharpLearning", "0.28.0"): "de95f7f1e37690cb6b3f073a02a4f53d1043f6ca",
}
# The code that a tool's own assemblies (the projects of its deps.json) derive from, under a license whose notice must
# come with it: tool -> the project, the repository and commit the code was taken from, its license, the license
# text there and its sha256, a namespace the assemblies keep from it (checked, so that the entry is looked at again
# when none does), and how the commit was found. opair: of the files of EngineLayer/GlycoSearch and EngineLayer that
# opair's first commit a42c785 adds, 8 have the git blobs of those at 9b14df45 of lonelu/MetaMorpheus, as at every
# commit of the first-parent line of its branch Glycan9 from 8c179d0 (2021-04-12) to 284315d (2022-05-30); no commit
# of smith-chem-wisc/MetaMorpheus has any of them. LICENSE.txt at 9b14df45 is git blob b78c6d32, which is
# MetaMorpheus's LICENSE.txt, unchanged since 2016-12-26. The glycan databases in Glycan_Mods/ of opair's zip are, but
# for opair's own, those of EngineLayer/Glycan_Mods/ of lonelu/MetaMorpheus at 9b14df45 (their git blobs), which come
# under the same MIT notice.
DERIVED = {
    "opair": {
        "name": "MetaMorpheus", "repo": "lonelu/MetaMorpheus", "commit": "9b14df45faa55bb4642968fe2161ba4a997a96de",
        "license": "MIT", "text": "LICENSE.txt",
        "sha256": "d1af3d4d72a7d521fddb792dd257ba08cc04dc043651a5c3463eafd61fa49ce2",
        "namespace": "EngineLayer.GlycoSearch",
    },
}
# Code of other projects that a tool's assemblies hold and no package of its deps.json names: tool -> entries with the
# assembly that holds it and names of its metadata that show it, and the source files (of the tool's repository at its
# pinned commit when "owner" is None, or of the repository of the package "owner" at the tag of its version, see
# PACKAGE_REPOS) with the words each holds that say where the code is from; "absent" are words none of them holds (the
# code is not attributed there, so the list must say whose it is) and "origin" files of the code's own repository, with
# words each holds (all checked, so that the entry is looked at again when the code or the files change). "texts" are
# kinds of texts:
# "comments" (the comment at the top of the first file and those right after it), ("notice", first, last) (the lines of
# the first file from the one holding {first} to the one holding {last}, without comment markers; with a fourth item
# (repository, commit, file), the lines of that file instead, as they are), ("page", URL, pattern) (the words of a web
# page that the pattern matches, without markup), ("zip-page", URL, member, pattern) (the lines of the HTML page
# {member} of the zip at URL that the pattern matches, without markup), or the id of a text of license-texts/.
# "statement", for a license that requires one (the attribution and the marking of changes of CC BY-SA, the
# acknowledgment of ACM's agreement), is (the kind of common.STATEMENT_KINDS, the clause that requires it, what the list
# says of the entry, with {names}, {assembly}, {owner}, {version} and {url} filled in); "source" (where the source code
# is, for a license that asks for it) takes {blob} and {tree}.
# opair: GlycanDatabase.cs is one of the files opair took from lonelu/MetaMorpheus (see DERIVED);
# mobiusklein/glycopeptidepy states no license (no license file, and none named by its setup.py, pyproject.toml or
# README.md; the first is checked). The comments of mzLib's SSRCalc3.cs are those of Skyline's
# pwiz_tools/Skyline/Util/SSRCalc3.cs, which ProteoWizard/pwiz (Apache-2.0) added in commit 23f7f826 (2009). mzLib's
# AdaptiveMetropolisWithinGibbs.next_sample and Util.GetHighestDensityInterval match amwg and HDIofMCMC of
# js/js_mcmc.js of BEST online line for line. ReverseLineReader and StreamUtil of mzLib's MzmlDynamicData.cs (added in
# 2020, b26131ba) match all lines of revision 8 (2017-08-16) of Stack Overflow answer 452945, the first with its TODO
# on surrogate pairs; the Stack Exchange API labels revisions 4 to 8 CC BY-SA 3.0 (1 to 3: 2.5, 9: 4.0). mzLib's
# TextFileReading.GetByteOffsetAtCurrentPosition is, field names aside, the four statements of answer 59442732 (CC BY-SA
# 4.0), not of the answer 34744440 its comment cites; whether so little is to be listed is the owner's call, and it is
# not listed. Easy.Common's GuidHelper.CreateComb is NHibernate's GuidCombGenerator, lightly changed. MathNet.Numerics
# 5.0.0 records no commit in its .nuspec; its tag v5.0.0 is 4435308e. Its incomplete gamma functions are ALGLIB's: the
# first version of Gamma.cs (59ff93f1) keeps ALGLIB's igammabignumber, and GammaLowerRegularizedInv starts its upper
# bound at the big number, as ALGLIB's invincompletegammac does (Cephes's igami starts it at MAXNUM). The Internet
# Archive's copies of www.alglib.net of 2009-08-21 and 2009-09-21 say "ALGLIB is distributed under a 3-clause BSD
# license" (with the 2.0.1 zips) and "under a GPL license (version 2 or later)" (with 2.1.0); no copy of the 2.0.1 zips
# is kept, so the notice is read from a copy of ALGLIB's C# igammaf of that time (the same in echmet/CEval's C++ copy,
# src/math/alglib/igammaf.cpp). ModifiedBessel.cs, Evaluate.cs and ModifiedStruve.cs share one contribution block (CERN
# Colt, TOMS 757, Cephes, ALGLIB): of Colt's cern.jet.math.Bessel (i0, i0e, i1, i1e, k0, k0e, k1, k1e, ... and no Struve
# function) come the modified Bessel functions; StruveL0 and StruveL1 are STRVL0 and STRVL1 of TOMS 757 (the same
# ARL0 table and MISCFUN error messages) and ChebyshevSum its CHEVAL; BesselI0MStruveL0 and BesselI1MStruveL1 are
# Math.NET's own differences of the two.
ADAPTED = {
    "opair": [
        {"name": "glycopeptidepy", "license": "NOASSERTION", "url": "https://github.com/mobiusklein/glycopeptidepy",
         "unlicensed": ("mobiusklein/glycopeptidepy", "master"),
         "assembly": "PTMLocalization.dll", "names": ["NGlycanCompositionFragments", "OGlycanCompositionFragments"],
         "owner": None, "files": ["PTMLocalization/GlycanDatabase.cs"],
         "says": "//From https://github.com/mobiusklein/glycopeptidepy/blob/master/src/glycopeptidepy/structure/"
                 "fragmentation_strategy/glycan.py"},
        {"name": "SSRCalc3", "license": "Apache-2.0", "url": "https://github.com/ProteoWizard/pwiz",
         "assembly": "Proteomics.dll", "names": ["SSRCalc3"],
         "owner": "mzLib", "files": ["mzLib/Proteomics/RetentionTimePrediction/SSRCalc3.cs"],
         "says": "Copyright (c) 2005 John Wilkins", "texts": ["comments", "Apache-2.0"]},
        {"name": "BEST online", "license": "CC-BY-SA-3.0", "url": "http://sumsar.net/best_online/",
         "assembly": "BayesianEstimation.dll", "names": ["AdaptiveMetropolisWithinGibbs", "GetHighestDensityInterval"],
         "owner": "mzLib",
         "files": ["mzLib/BayesianEstimation/AdaptiveMetropolisWithinGibbs.cs", "mzLib/BayesianEstimation/Util.cs"],
         "says": "http://sumsar.net/best_online/", "absent": ["Creative Commons", "Bååth", "Baath"],
         "texts": [("page", "https://sumsar.net/best_online/", r"Coded by.*?Unported License</a>\s*\."),
                   "CC-BY-SA-3.0"],
         "statement": ("attribution", "CC-BY-SA-3.0 4(c) (the credit, and that of the adaptation)",
                       "{names} of {assembly} ({owner} {version}) are adapted from amwg and HDIofMCMC of "
                       "js/js_mcmc.js of BEST online ({url}) by Rasmus Bååth: translated to C#.")},
        {"name": "ReverseLineReader of Stack Overflow answer 452945", "license": "CC-BY-SA-3.0",
         "url": "https://stackoverflow.com/a/452945",
         "assembly": "MzML.dll", "names": ["ReverseLineReader", "StreamUtil"],
         "owner": "mzLib", "files": ["mzLib/MzML/MzmlDynamicData.cs"],
         "says": "yields lines from the end of the stream backwards",
         "absent": ["Skeet", "stackoverflow.com/a/452945", "questions/452902"], "texts": ["CC-BY-SA-3.0"],
         "statement": ("attribution", "CC-BY-SA-3.0 4(c)",
                       "{names} of {assembly} ({owner} {version}) are the code of Stack Overflow answer 452945 "
                       "({url}) by Jon Skeet (https://stackoverflow.com/users/22656/jon-skeet), as of its revision "
                       "8, with edits of Martijn Courteaux.")},
        {"name": "NHibernate GuidCombGenerator", "license": "LGPL-2.1-only",
         "url": "https://github.com/nhibernate/nhibernate-core",
         "assembly": "Easy.Common.dll", "names": ["GuidHelper", "CreateComb"],
         "owner": "Easy.Common", "files": ["Easy.Common/GuidHelper.cs"],
         "says": "Taken from the NHibernate project, original contribution of Donald Mull",
         "origin": [("nhibernate/nhibernate-core", "5e71e83ac45439239b9028e6e87d1a8466aba551",
                     "src/NHibernate/Id/GuidCombGenerator.cs", "This code was contributed by Donald Mull."),
                    ("nhibernate/nhibernate-core", "5e71e83ac45439239b9028e6e87d1a8466aba551", "readme.html",
                     "Lesser GNU Public License (see lgpl.txt)"),
                    ("nhibernate/nhibernate-core", "5e71e83ac45439239b9028e6e87d1a8466aba551", "lgpl.txt",
                     "Version 2.1, February 1999")],
         "texts": ["LGPL-2.1"],
         "source": "{tree} (Easy.Common/GuidHelper.cs), and the code it is taken from: "
                   "https://github.com/nhibernate/nhibernate-core/blob/5e71e83ac45439239b9028e6e87d1a8466aba551/"
                   "src/NHibernate/Id/GuidCombGenerator.cs"},
        {"name": "Mersenne Twister MT19937", "license": "BSD-3-Clause",
         "url": "http://www.math.sci.hiroshima-u.ac.jp/~m-mat/MT/emt.html",
         "assembly": "MathNet.Numerics.dll", "names": ["MersenneTwister", "init_genrand", "genrand_int32"],
         "owner": "MathNet.Numerics", "files": ["src/Numerics/Random/MersenneTwister.cs"],
         "says": "Copyright (C) 1997 - 2002, Makoto Matsumoto and Takuji Nishimura",
         "texts": [("notice", "Copyright (C) 1997 - 2002, Makoto Matsumoto and Takuji Nishimura",
                    "SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.")]},
        {"name": "CERN Colt", "license": "LicenseRef-Colt (CERN notice)",
         "url": "https://dst.lbl.gov/ACSSoftware/colt/",
         "assembly": "MathNet.Numerics.dll",
         "names": ["BesselI0", "BesselI1", "BesselK0", "BesselK0e", "BesselK1", "BesselK1e", "ChebyshevA"],
         "owner": "MathNet.Numerics",
         "files": ["src/Numerics/SpecialFunctions/ModifiedBessel.cs", "src/Numerics/SpecialFunctions/Evaluate.cs",
                   "src/Numerics/SpecialFunctions/ModifiedStruve.cs"],
         "says": "Copyright 1999 CERN - European Laboratory for Particle Physics.",
         "texts": [("notice", "Copyright 1999 CERN", "without expressed or implied warranty.")]},
        {"name": "ACM TOMS Algorithm 757 (MISCFUN)", "license": "ACM Software Copyright and License Agreement",
         "url": "https://calgo.acm.org/",
         "assembly": "MathNet.Numerics.dll", "names": ["StruveL0", "StruveL1", "ChebyshevSum"],
         "owner": "MathNet.Numerics",
         "files": ["src/Numerics/SpecialFunctions/ModifiedStruve.cs", "src/Numerics/SpecialFunctions/Evaluate.cs"],
         "says": "TOMS757 - Uncommon Special Functions (Fortran77) by Allan McLeod",
         "texts": [("zip-page", "https://calgo.acm.org/757.zip", "757/CALGO_CD/copyright.htm",
                    r"ACM Software Copyright and License Agreement.*?licensed by, or on behalf of, User\.")],
         "statement": ("modified", "ACM Software Copyright and License Agreement, the distribution of a modified "
                       "work: (a) its acknowledgment of material copyrighted by ACM, (d) not the original Software",
                       "{assembly} ({owner} {version}) contains material copyrighted by ACM: {names} are STRVL0, "
                       "STRVL1 and CHEVAL of Algorithm 757 (MISCFUN) by Allan J. MacLeod, of the Collected "
                       "Algorithms of the ACM ({url}), in a modified form (Math.NET's translation to C#) that is not "
                       "the original Software.")},
        {"name": "ALGLIB 2.0.1 / Cephes Math Library", "license": "BSD-3-Clause", "url": "https://www.alglib.net/",
         "assembly": "MathNet.Numerics.dll",
         "names": ["GammaUpperRegularized", "GammaLowerRegularized", "GammaLowerRegularizedInv"],
         "owner": "MathNet.Numerics", "files": ["src/Numerics/SpecialFunctions/Gamma.cs"],
         "says": "ALGLIB 2.0.1, Sergey Bochkanov",
         "origin": [("mathnet/mathnet-numerics", "59ff93f1b06b598b522d0eeaf2e1078b06dc8886",
                     "src/Numerics/SpecialFunctions/Gamma.cs", "igammabignumber"),
                    ("derivative-programming/Farm-EF7", "8a4996457f5c331db2574d77db47917486664047",
                     "FS.Common/Math/igammaf.cs", "Sergey Bochkanov (ALGLIB project)")],
         "texts": [("notice", "Cephes Math Library Release 2.8", "EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.",
                    ("derivative-programming/Farm-EF7", "8a4996457f5c331db2574d77db47917486664047",
                     "FS.Common/Math/igammaf.cs"))]},
    ],
}
# The repository of a package and the form of the tag of its version, for a package whose source files ADAPTED or
# HOLDERS read, or whose license files are in its repository at that tag only (Easy.Common).
PACKAGE_REPOS = {
    "mzLib": ("smith-chem-wisc/mzLib", "{version}"),
    "Easy.Common": ("NimaAra/Easy.Common", "Easy.Common-release-v{version}"),
    "MathNet.Numerics": ("mathnet/mathnet-numerics", "v{version}"),
}
# License files of a repository that are of something else it builds, not of its packages the tools bring:
# LICENSE-MKL.md of Math.NET Numerics is Intel's license of the MKL binaries that its MKL provider packages bring
# (MathNet.Numerics.Providers.MKL, MathNet.Numerics.MKL.*), which MathNet.Numerics does not.
OTHER_FILES = {"mathnet/mathnet-numerics": {"LICENSE-MKL.md"}}
# The copyright lines of a package whose .nuspec, assemblies and license file name no holder: package -> source files
# (of PACKAGE_REPOS at the tag of its version) whose first comments hold them, each stating the LGPL version 3 or later.
# mzLib: 38 files of its libraries (outside its tests) start "Copyright 2012, 2013, 2014 Derek J. Bailey", with
# "Modified work copyright 2016[, 2017] Stefan Solntsev"; others "Copyright 2016 Stefan Solntsev" or "Copyright 2017
# Stefan Solntsev". These three files hold every form of those lines.
HOLDERS = {
    "mzLib": ["mzLib/Chemistry/ChemicalFormula.cs", "mzLib/UsefulProteomicsDatabases/Loaders.cs",
              "mzLib/MassSpectrometry/SourceFile.cs"],
}
LGPL3_LATER = "either version 3 of the License, or (at your option) any later version"


def xml_field(nuspec, tag):
    m = re.search(rf"<{tag}\b([^>]*)>(.*?)</{tag}>", nuspec, re.S)
    return (m.group(1), m.group(2).strip()) if m else (None, None)


def license_of_url(url):
    m = re.match(r"https?://licenses\.nuget\.org/(.+)$", url or "")
    if m:
        return m.group(1)
    m = re.match(r"https?://(?:www\.)?opensource\.org/licenses/([\w.+-]+?)/?$", url or "")
    if m:
        return {"MIT": "MIT", "MPL-2.0": "MPL-2.0", "Apache-2.0": "Apache-2.0", "BSD-3-Clause": "BSD-3-Clause",
                "BSD-2-Clause": "BSD-2-Clause", "MS-PL": "MS-PL"}.get(m.group(1))
    return None


def github_repo(*urls):
    for url in urls:
        m = re.match(r"https?://github\.com/([^/]+/[^/#?]+?)(?:\.git)?/?(?:$|/)", url or "")
        if m:
            return m.group(1)
    return None


def repo_license_texts(repo, refs):
    for ref in refs:
        try:
            names = [n for n in upstream.github_list(repo, ref)
                     if LICENSE_NAME.match(n) and n not in OTHER_FILES.get(repo, ())]
        except subprocess.CalledProcessError:
            continue
        if names:
            return [upstream.github_text(repo, ref, n) for n in names], ref
    return [], None


def collect(tool, options, work):
    asset = next(a for a in tool.assets if a.platform in ("any", "windows"))
    path = tool.zip(asset, work)
    members = upstream.zip_members(path)
    names = {PurePosixPath(m).name.lower(): m for m in members}
    deps_name = next(m for m in members if m.endswith(".deps.json"))
    deps = json.loads(upstream.zip_read(path, deps_name))
    target = deps["targets"][deps["runtimeTarget"]["name"]]
    self_contained = any(n.startswith("system.private.corelib.dll") for n in names)

    packages, no_text = [], []
    shipped = {}
    for key, lib in deps["libraries"].items():
        if lib["type"] != "package":
            continue
        pid, version = key.split("/", 1)
        files = list((target.get(key, {}).get("runtime") or {}).keys()) + \
            list((target.get(key, {}).get("native") or {}).keys())
        present = [f for f in files if PurePosixPath(f).name.lower() in names]
        if not present:
            continue
        shipped[pid] = (version, present)

    for pid, (version, present) in sorted(shipped.items(), key=lambda kv: kv[0].lower()):
        if pid.startswith("Microsoft.NETCore.App") and not self_contained:
            continue
        nuspec = upstream.nuget_nuspec(pid, version)
        lic_attr, lic = xml_field(nuspec, "license")
        _, lic_url = xml_field(nuspec, "licenseUrl")
        repo_attr, _ = xml_field(nuspec, "repository")
        if repo_attr is None:
            m = re.search(r"<repository\b([^>]*)/>", nuspec)
            repo_attr = m.group(1) if m else ""
        _, project_url = xml_field(nuspec, "projectUrl")
        repo_url = (re.search(r'url="([^"]+)"', repo_attr or "") or [None, None])[1]
        commit = (re.search(r'commit="([0-9a-f]{40})"', repo_attr or "") or [None, None])[1]

        nupkg = upstream.nuget_package(pid, version, work)
        nupkg_files = upstream.zip_members(nupkg)
        texts = []
        if lic_attr and 'type="file"' in lic_attr and lic in nupkg_files:
            texts = [upstream.decode(upstream.zip_read(nupkg, lic))]
        else:
            top = [n for n in nupkg_files if "/" not in n and LICENSE_NAME.match(n)]
            if top:
                texts = [upstream.decode(upstream.zip_read(nupkg, n)) for n in top]
        if not texts:
            repo = github_repo(repo_url, project_url, lic_url)
            if repo:
                tag = package_repo(pid, version)[1] if pid in PACKAGE_REPOS else None
                refs = (commit, RELEASE_COMMITS.get((repo, version)), tag, f"v{version}", version)
                texts, _ = repo_license_texts(repo, [r for r in refs if r])
        if lic_attr and 'type="expression"' in lic_attr:
            license = lic
        elif lic_attr and 'type="file"' in lic_attr:
            ids = [classify(t) for t in texts]
            license = " AND ".join(dict.fromkeys(i for i in ids if i)) or None
        else:
            license = license_of_url(lic_url)
            if not license and texts:
                ids = [classify(t) for t in texts]
                license = " AND ".join(dict.fromkeys(i for i in ids if i)) or None
        if license and "LGPL-3.0" in license:
            texts.append(upstream.decode(upstream.url_bytes(GPL3_URL)))
        if (pid, version) in NO_HOLDER:
            _, holder = xml_field(nuspec, "copyright")
            if texts or holder:
                raise SystemExit(f"{pid} {version} now has a license text or a copyright line; drop it from "
                                 "NO_HOLDER of third_party_licenses/dotnet.py")
        elif not texts:
            no_text.append(f"{pid} {version}")
        if pid in HOLDERS:
            texts.insert(0, "\n".join(holder_lines(pid, version)))
        url = f"https://www.nuget.org/packages/{pid}/{version}"
        packages.append(upstream.package(pid, version, license, url, texts))

    thermo = sorted(n for n in members if PurePosixPath(n).name.startswith("ThermoFisher.CommonCore."))
    if thermo:
        versions = sorted({upstream.pe_fixed_version(upstream.zip_read(path, n)) or "" for n in thermo})
        package = upstream.package("RawFileReader", ", ".join(v for v in versions if v), "LicenseRef-RawFileReader",
                                   "https://github.com/thermofisherlsms/RawFileReader", [])
        package.statements += RAWFILEREADER_STATEMENTS
        packages.append(package)

    derived = DERIVED.get(tool.name)
    if derived:
        own = [names[PurePosixPath(f).name.lower()] for key, lib in deps["libraries"].items()
               if lib["type"] == "project" for f in (target.get(key, {}).get("runtime") or {})
               if PurePosixPath(f).name.lower() in names]
        packages.append(derived_package(tool, derived, path, own))
    packages += adapted_code(tool, path, names, shipped)

    info = upstream.build_info(tool, work) or {}
    sdk = (info.get("toolchains") or {}).get("dotnet")
    runtime = runtime_of_sdk(sdk) if sdk else None
    apphost = [m for m in members if m.lower().endswith(".exe") and "/" not in m]
    if apphost and runtime:
        ref = f"v{runtime}"
        packages.append(upstream.package(
            f".NET application host ({', '.join(apphost)})", runtime, "MIT",
            f"https://github.com/dotnet/runtime/tree/{ref}",
            [upstream.github_text("dotnet/runtime", ref, "LICENSE.TXT"),
             upstream.github_text("dotnet/runtime", ref, "THIRD-PARTY-NOTICES.TXT")]))

    for p in packages:
        if p.name in SOURCES:
            p.source = SOURCES[p.name].format(version=p.version)
    if no_text:
        common.warn(f"{tool.name}: no license text found for " + ", ".join(no_text))
    return common.Result(f"{deps_name} of {asset.name} and the .nuspec and .nupkg of each package in the NuGet "
                         "gallery", packages)


def derived_package(tool, spec, path, own):
    """The package of the code the tool's own assemblies {own} derive from, as {spec} of DERIVED gives it, with its
    license text read at the pinned commit and checked against its sha256. Fails when none of {own} keeps its namespace,
    as the code may no longer derive from it."""
    needle = spec["namespace"].encode("utf-8") + b"\0"  # a name of the #Strings heap of .NET metadata
    keeping = [m for m in own if needle in upstream.zip_read(path, m)]
    if not keeping:
        raise SystemExit(f"{tool.name}: none of its own assemblies ({', '.join(own) or 'none found'}) keeps the "
                         f"namespace {spec['namespace']} of {spec['name']}; check whether its code still derives "
                         f"from {spec['name']} and update DERIVED in third_party_licenses/dotnet.py")
    data = upstream.github_file(spec["repo"], spec["commit"], spec["text"])
    digest = hashlib.sha256(data).hexdigest()
    if digest != spec["sha256"]:
        raise SystemExit(f"{spec['repo']} {spec['text']} at {spec['commit']}: sha256 {digest}, but "
                         f"third_party_licenses/dotnet.py pins {spec['sha256']}")
    package = upstream.package(spec["name"], spec["commit"][:7], spec["license"],
                               f"https://github.com/{spec['repo']}/tree/{spec['commit']}", [upstream.decode(data)])
    return package


def package_repo(owner, version):
    """(the repository of the package {owner}, the tag of its version {version}), as PACKAGE_REPOS gives them."""
    repo, tag = PACKAGE_REPOS[owner]
    return repo, tag.format(version=version)


def holder_lines(pid, version):
    """The copyright lines of the package {pid} {version}, each once, from the first comments of its files of HOLDERS
    at the tag of its version, without comment markers. Fails when a file no longer starts with a notice that names a
    holder and states the LGPL version 3 or later."""
    repo, ref = package_repo(pid, version)
    lines = []
    for file in HOLDERS[pid]:
        head = re.match(r"(?:[ \t]*//[^\n]*\n)+", upstream.github_text(repo, ref, file))
        comment = [line.strip().lstrip("/").strip() for line in head.group().splitlines()] if head else []
        found = [line for line in comment if re.search(r"(?i)\bcopyright\b", line)]
        if not found or LGPL3_LATER not in " ".join(" ".join(comment).split()):
            raise SystemExit(f"{repo} at {ref}: {file} no longer starts with the notice HOLDERS of dotnet.py expects")
        lines += [line for line in found if line not in lines]
    return lines


def and_join(items):
    items = list(items)
    return ", ".join(items[:-1]) + " and " + items[-1] if len(items) > 1 else "".join(items)


def notice(source, first, last, markers=True):
    """The lines of {source} from the one that holds {first} to the one that holds {last}, without the comment markers
    they start or end with (unless not {markers}: lines inside a block comment, which a bullet * may start) and the
    indent they share."""
    lines = source.splitlines()
    start = next(i for i, line in enumerate(lines) if first in line)
    end = next(i for i in range(start, len(lines)) if last in lines[i])
    body = [(re.sub(r"\s*\*+/\s*$", "", re.sub(r"^\s*(//+|/\*+|\*+(?!/))", "", line)) if markers else line).rstrip()
            for line in lines[start:end + 1]]
    return textwrap.dedent("\n".join(body)).strip("\n")


def zip_page_text(url, member, pattern):
    """The lines of the HTML page {member} of the zip at {url} that {pattern} matches, without markup, each one's words
    one space apart, and one empty line where the page has any."""
    with zipfile.ZipFile(io.BytesIO(upstream.url_bytes(url))) as zf:
        found = re.search(pattern, upstream.decode(zf.read(member)), re.S)
    if not found:
        raise SystemExit(f"{member} of {url} no longer holds the words ADAPTED of dotnet.py gives for it")
    lines = [" ".join(line.split()) for line in html.unescape(re.sub(r"<[^>]+>", "", found.group())).splitlines()]
    return re.sub(r"\n{3,}", "\n\n", "\n".join(lines)).strip("\n")


def page_text(url, pattern):
    """The words of the web page {url} that {pattern} matches, without markup, one space apart."""
    found = re.search(pattern, upstream.decode(upstream.url_bytes(url)), re.S)
    if not found:
        raise SystemExit(f"{url} no longer holds the words ADAPTED of dotnet.py gives for it")
    return " ".join(html.unescape(re.sub(r"<[^>]+>", " ", found.group())).split()).replace(" .", ".")


def adapted_code(tool, path, names, shipped):
    """The packages of the code of other projects that the tool's assemblies hold, as ADAPTED gives it, with the
    statements their licenses require. Fails when an assembly no longer shows the code, or its source files no longer
    say where the code is from."""
    packages = []
    for spec in ADAPTED.get(tool.name, []):
        member = names.get(spec["assembly"].lower())
        data = upstream.zip_read(path, member) if member else b""
        missing = [n for n in spec["names"] if n.encode("utf-8") + b"\0" not in data]  # names of the #Strings heap
        owner, files = spec["owner"], spec["files"]
        if owner:
            version = shipped[owner][0]
            repo, ref = package_repo(owner, version)
        else:
            version, (repo, ref) = "", (tool.github_repo, tool.commit)
        sources = [upstream.github_text(repo, ref, f) for f in files]
        if missing or any(spec["says"] not in s for s in sources) \
                or any(word in s for word in spec.get("absent", []) for s in sources):
            raise SystemExit(f"{tool.name}: {spec['assembly']} or {and_join(files)} no longer shows the code of "
                             f"{spec['name']} as ADAPTED in third_party_licenses/dotnet.py describes it")
        for repo_of, ref_of, file_of, words in spec.get("origin", []):
            if words not in upstream.github_text(repo_of, ref_of, file_of):
                raise SystemExit(f"{repo_of} at {ref_of}: {file_of} no longer says \"{words}\"; check ADAPTED in "
                                 "third_party_licenses/dotnet.py")
        if spec.get("unlicensed"):
            repo_of, branch = spec["unlicensed"]
            if any(LICENSE_NAME.match(n) for n in upstream.github_list(repo_of, branch)):
                raise SystemExit(f"{repo_of} now has a license file; give its text in ADAPTED of dotnet.py")
        texts = []
        for kind in spec.get("texts", []):
            if kind == "comments":  # the comment at the top of the code and the comments right after it
                texts.append(re.search(r"[ \t]*/\*\*.*?\*/(?:\s*/\*.*?\*/)*", sources[0], re.S).group())
            elif kind[0] == "notice":
                texts.append(notice(upstream.github_text(*kind[3]), kind[1], kind[2], False) if len(kind) > 3
                             else notice(sources[0], kind[1], kind[2]))
            elif kind[0] == "zip-page":
                texts.append(zip_page_text(kind[1], kind[2], kind[3]))
            elif kind[0] == "page":
                texts.append(page_text(kind[1], kind[2]))
            else:
                texts.append(upstream.repo_license_text(tool, kind))
        blob = f"https://github.com/{repo}/blob/{ref}/{files[0]}"
        source = spec.get("source", "{blob}").format(blob=blob, tree=f"https://github.com/{repo}/tree/{ref}")
        package = upstream.package(spec["name"] + (f" (in {owner})" if owner else ""), version, spec["license"],
                                   spec["url"], texts, source)
        if spec.get("statement"):
            kind, clause, said = spec["statement"]
            package.statements.append(common.Statement(kind, clause, said.format(
                names=and_join(spec["names"]), assembly=spec["assembly"], owner=owner or tool.name,
                version=version or tool.version, url=spec["url"])))
        packages.append(package)
    return packages


def runtime_of_sdk(sdk):
    """The .NET runtime version that ships with the SDK {sdk}, from the release metadata of .NET."""
    channel = ".".join(sdk.split(".")[:2])
    data = json.loads(upstream.url_bytes("https://dotnetcli.blob.core.windows.net/dotnet/release-metadata/"
                                         f"{channel}/releases.json"))
    for release in data.get("releases", []):
        sdks = [s.get("version") for s in release.get("sdks") or []] or [release.get("sdk", {}).get("version")]
        if sdk in sdks:
            return release.get("runtime", {}).get("version")
    return None
