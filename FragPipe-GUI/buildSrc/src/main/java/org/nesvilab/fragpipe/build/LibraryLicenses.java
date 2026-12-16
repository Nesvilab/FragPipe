/*
 * This file is part of FragPipe.
 *
 * FragPipe is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * FragPipe is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with FragPipe. If not, see <https://www.gnu.org/licenses/>.
 */

package org.nesvilab.fragpipe.build;

import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;

/**
 * What FRAGPIPE-GUI-THIRD-PARTY.md says of a Java library of lib/ beyond the licenses its POM names (see
 * {@link PomLicenses}), for the libraries whose jars hold more than their POMs say. An entry can give the license that
 * replaces the POM's, when the POM names the wrong one; the licenses of the code of other projects that the jar holds,
 * which FRAGPIPE-GUI-THIRD-PARTY.md joins with AND onto the library's own in its table; and where the
 * source code is of that code when its license asks for it, which the list prints under Source code. Its notes, which
 * no list prints, say what that code is and which files of lib/licenses/ give its texts and notices: the notices of
 * that code that the jar does not carry are in files the repository keeps in lib/licenses/&lt;library&gt;/, which
 * lib/THIRD-PARTY-LICENSES.txt gives with the texts of the jars (see {@link Licenses}). An entry is for one
 * version of its module, and a jar of another version comes under the license its POM names. When lib/ holds no jar of
 * an entry's version, the package fails, so that the new jar is looked at before FRAGPIPE-GUI-THIRD-PARTY.md
 * says anything of it. Whether the list names where a library's own source code is is decided by its own license; the
 * list names its sources jar then, which holds the source code of the code of others in it too, so that only a library
 * whose own license asks for no source code needs sources for the code it bundles under a license that does.
 */
public final class LibraryLicenses {

  /**
   * What FRAGPIPE-GUI-THIRD-PARTY.md says of the library {@code module} (group:artifact) at {@code
   * version}: {@code license} the SPDX expression of its own license, in place of the one its POM names, or null to
   * keep the POM's; {@code bundles} the SPDX expression of the licenses of the code of other projects that its jar
   * holds, or null; {@code notes} what that code is and which files of lib/licenses/ give its texts and notices, each
   * starting with the library's name, for whoever checks the entry (no list prints them); {@code sources} where the
   * source code is of that code, each as "what: where", when its license asks for it, which the list prints.
   */
  public record Entry(String module, String version, String license, String bundles, List<String> notes,
      List<String> sources) {

    public Entry {
      notes = List.copyOf(notes);
      sources = List.copyOf(sources);
    }

    /** An entry with no sources to print. */
    public Entry(String module, String version, String license, String bundles, List<String> notes) {
      this(module, version, license, bundles, notes, List.of());
    }
  }

  /** No entry: every library comes under the license its POM names. */
  public static final LibraryLicenses NONE = new LibraryLicenses(List.of());

  /** The Public Suffix List, which Guava, okhttp and httpclient hold. */
  private static final String PSL = "the Public Suffix List (https://publicsuffix.org/), under the Mozilla Public"
      + " License 2.0";

  /** Where the Public Suffix List is; the copies of it the jars hold come from there. */
  private static final String PSL_SOURCE = "https://github.com/publicsuffix/list";

  /**
   * Where the source code is of the Public Suffix List in {@code where}, the PublicSuffixPatterns of a Guava of the
   * release tagged {@code tag}: an item of an entry's sources.
   */
  private static String guavaPsl(String where, String tag) {
    return "the Public Suffix List (MPL-2.0) in " + where + ": https://github.com/google/guava/blob/" + tag
        + "/guava/src/com/google/thirdparty/publicsuffix/PublicSuffixPatterns.java; the list: " + PSL_SOURCE;
  }

  /** The entries of the jars of FragPipe's lib/. */
  private static final List<Entry> REPOSITORY = List.of(
      new Entry("com.fasterxml.jackson.core:jackson-core", "2.14.3", null, "MIT", List.of(
          "jackson-core's package com.fasterxml.jackson.core.io.schubfach (DoubleToDecimal, FloatToDecimal and"
              + " MathUtils) is Schubfach, Copyright 2018-2020 Raffaello Giulietti, under the MIT License;"
              + " lib/licenses/jackson-core/schubfach-LICENSE gives its notice.")),
      new Entry("com.formdev:flatlaf", "3.7", null, "MIT AND Apache-2.0 WITH LLVM-exception", List.of(
          "flatlaf's package com.formdev.flatlaf.json (JsonHandler, JsonParser, Location and ParseException) comes"
              + " from minimal-json (https://github.com/ralfstx/minimal-json), Copyright (c) 2013, 2016"
              + " EclipseSource, under the MIT License; lib/licenses/flatlaf/minimal-json-LICENSE.txt gives its"
              + " notices. Its com.formdev.flatlaf.util.GrayFilter is based on code of IntelliJ IDEA Community"
              + " Edition, Copyright 2000-2020 JetBrains s.r.o., under the Apache License 2.0;"
              + " lib/licenses/flatlaf/intellij-community-NOTICE.txt is that project's NOTICE.",
          "flatlaf's native library for macOS on x86_64 (com/formdev/flatlaf/natives/libflatlaf-macos-x86_64.dylib)"
              + " holds the code of lib/builtins/os_version_check.c of LLVM's compiler-rt (__isOSVersionAtLeast and"
              + " the functions that go with it), statically linked by the compiler, under the Apache License 2.0"
              + " with LLVM Exceptions (Apache-2.0 WITH LLVM-exception); that for arm64 does not hold it.")),
      new Entry("com.github.albfernandez:juniversalchardet", "2.5.0",
          "MPL-1.1 OR GPL-2.0-or-later OR LGPL-2.1-or-later", "WTFPL", List.of(
          "juniversalchardet's POM names the GPL 3.0 and the LGPL 3.0, but its source files and its README state"
              + " the MPL 1.1, the GPL 2.0 or later, or the LGPL 2.1 or later, as"
              + " FRAGPIPE-GUI-THIRD-PARTY.md names them; license-texts/ holds their texts. Its"
              + " org.mozilla.universalchardet.UnicodeBOMInputStream is by Gregory Pakosz, released under the WTFPL"
              + " v2.")),
      new Entry("com.github.luben:zstd-jni", "1.5.7-3", null,
          "(BSD-3-Clause OR GPL-2.0-only) AND MIT AND LicenseRef-MinGW-w64-runtime"
              + " AND GPL-3.0-or-later WITH GCC-exception-3.1", List.of(
          "zstd-jni's native libraries hold zstd (BSD-3-Clause or GPL-2.0-only) and divsufsort (MIT), whose texts"
              + " third-party-licenses.py takes from src/main/native of zstd-jni's repository at v1.5.7-3 (LICENSE,"
              + " COPYING, and the head of dict/divsufsort.c). Its Windows libraries win/amd64 and"
              + " win/x86 were built with the GCC of MSYS2, and win/aarch64 with MSYS2's mingw-w64 cross clang"
              + " (zstd-jni's .github/workflows/ci.yml at v1.5.7-3); all three are statically linked against the"
              + " MinGW-w64 runtime, whose notices are"
              + " license-texts/LicenseRef-MinGW-w64-runtime.txt. win/amd64 and win/x86 also hold"
              + " code of GCC's runtime library libgcc (___chkstk_ms, and crtbegin's frame registration), under"
              + " GPL-3.0-or-later WITH GCC-exception-3.1; the libraries carry the idents of MSYS2's GCC 14.2.0"
              + " and 15.1.0.")),
      new Entry("com.github.vlsi.mxgraph:jgraphx", "4.2.2", null,
          "Apache-2.0 AND LicenseRef-Sun-BSD-No-Nuclear", List.of(
          "jgraphx's package com.mxgraph.util.svg, adapted from Apache Batik, and its classes mxPngEncodeParam and"
              + " mxPngImageEncoder of com.mxgraph.util.png carry the Apache Software Foundation's header of the"
              + " Apache License 2.0; license-texts/Apache-2.0.txt is its text, and"
              + " lib/licenses/jgraphx/batik-NOTICE.txt is Apache Batik's NOTICE file.",
          "jgraphx's classes mxPngEncodeParam, mxPngImageEncoder and mxPngSuggestedPaletteEntry of"
              + " com.mxgraph.util.png carry the notice of Sun Microsystems, Copyright (c) 2001 Sun Microsystems,"
              + " Inc.: a 3-clause BSD license with the acknowledgment that the software is not designed, licensed"
              + " or intended for use in nuclear facilities; license-texts/LicenseRef-Sun-BSD-No-Nuclear.txt gives"
              + " it. Its"
              + " wording differs from that of SPDX's BSD-3-Clause-No-Nuclear-License and the other No-Nuclear"
              + " licenses, so FRAGPIPE-GUI-THIRD-PARTY.md names it LicenseRef-Sun-BSD-No-Nuclear.",
          "jgraphx's com.mxgraph.util.mxBase64 is Copyright (c) 2004, Mikael Grev, MiG InfoCom AB, under a BSD"
              + " license; lib/licenses/jgraphx/mxBase64-LICENSE.txt gives it.")),
      new Entry("com.google.code.findbugs:jsr305", "3.0.2", null, "CC-BY-2.5", List.of(
          "jsr305's annotations of javax.annotation.concurrent (GuardedBy, Immutable, NotThreadSafe and ThreadSafe)"
              + " are Copyright (c) 2005 Brian Goetz, released under the Creative Commons Attribution License 2.5;"
              + " lib/licenses/jsr305/jcip-annotations-NOTICE.txt gives their notice.")),
      new Entry("com.google.guava:guava", "32.0.1-jre", null, "MPL-2.0", List.of(
          "guava's com.google.thirdparty.publicsuffix.PublicSuffixPatterns holds " + PSL + ", as Guava's commit"
              + " a568b283781a5b8afd7f09a66b0b4f6b439931ad of 2023-04-24 updated it. Its source is"
              + " https://github.com/google/guava/blob/v32.0.1/guava/src/com/google/thirdparty/publicsuffix/"
              + "PublicSuffixPatterns.java; that of the list is at " + PSL_SOURCE + "."),
          List.of(guavaPsl("its PublicSuffixPatterns", "v32.0.1"))),
      new Entry("com.google.inject:guice", "4.2.3", null, "BSD-3-Clause", List.of(
          "guice holds ASM 7.2, Copyright (c) 2000-2011 INRIA, France Telecom, under the 3-clause BSD license,"
              + " relocated to com.google.inject.internal.asm; lib/licenses/guice/asm-LICENSE.txt is ASM 7.2's"
              + " LICENSE.txt.")),
      new Entry("com.squareup.okhttp3:okhttp", "4.12.0", null, "MPL-2.0", List.of(
          "okhttp's okhttp3/internal/publicsuffix/publicsuffixes.gz is compiled from " + PSL + ", as"
              + " okhttp3/internal/publicsuffix/NOTICE of its jar says. The list it is compiled from is"
              + " https://github.com/square/okhttp/blob/parent-4.12.0/okhttp/src/test/resources/okhttp3/internal/"
              + "publicsuffix/public_suffix_list.dat."),
          List.of("the Public Suffix List (MPL-2.0) compiled into its okhttp3/internal/publicsuffix/publicsuffixes.gz:"
              + " https://github.com/square/okhttp/blob/parent-4.12.0/okhttp/src/test/resources/okhttp3/internal/"
              + "publicsuffix/public_suffix_list.dat")),
      new Entry("com.sun.jersey:jersey-core", "1.19.4", null, "Apache-2.0", List.of(
          "jersey-core's com.sun.jersey.core.util.Base64 incorporates work of the Apache Software Foundation"
              + " (Copyright 2010), under the Apache License 2.0; license-texts/Apache-2.0.txt is its"
              + " text.")),
      new Entry("com.sun.jersey:jersey-server", "1.19.4", null, "BSD-3-Clause", List.of(
          "jersey-server holds 22 classes of ASM 5, relocated to jersey.repackaged.org.objectweb.asm, Copyright (c)"
              + " 2000-2011 INRIA, France Telecom (TypePath and TypeReference: 2000-2013), under the 3-clause BSD"
              + " license; lib/licenses/jersey-server/asm-LICENSE.txt gives their notices and license, from the"
              + " headers of their sources.")),
      new Entry("com.sun.xml.bind:jaxb-impl", "2.2.3-1", null, "CDDL-1.0", List.of(
          "jaxb-impl's com.sun.xml.txw2 classes (TXW2) come from source files whose headers license them under the"
              + " CDDL 1.0 alone, without the GPL 2.0 with the Classpath Exception that the rest of the jar may also"
              + " be used under (five of them carry no header). The CDDL 1.0 lets them be used under the CDDL 1.1 as"
              + " well.")),
      new Entry("commons-codec:commons-codec", "1.19.0", null, null, List.of(
          "commons-codec's org.apache.commons.codec.digest.PureJavaCrc32C, copied from Apache Hadoop, states that"
              + " some portions of it are Copyright (c) 2004-2006 Intel Corporation and licensed under the BSD"
              + " license, and names no text of it; lib/licenses/commons-codec/NOTICE-PureJavaCrc32C.txt gives that"
              + " notice.")),
      new Entry("dnsjava:dnsjava", "3.6.1", null, "ISC", List.of(
          "dnsjava's org.xbill.DNS.ZoneTransferIn is in part derived from BIND 9 (Copyright (C) 1999-2001 Internet"
              + " Software Consortium) and its org.xbill.DNS.Tokenizer carries the notice of Nominum (Copyright (C)"
              + " 2003-2004 Nominum, Inc.), both under the ISC License; lib/licenses/dnsjava/NOTICE-derived-code.txt"
              + " gives both notices, and the NLnet Labs copyright lines of six of its files.")),
      new Entry("io.airlift:aircompressor", "2.0.2", null, "BSD-3-Clause", List.of(
          "aircompressor's Snappy code (io.airlift.compress.snappy) comes with Snappy's copyright notices (Dain"
              + " Sundstrom; Google Inc.) and the Snappy License, a 3-clause BSD license, which"
              + " lib/licenses/aircompressor/notice.md gives.")),
      new Entry("io.netty:netty-codec", "4.1.127.Final", null, "MIT AND BSD-3-Clause", List.of(
          "netty-codec's Bzip2 classes of io.netty.handler.codec.compression hold modified code of jbzip2,"
              + " Copyright (c) 2010-2011 Matthew J. Francis and Contributors of the jbzip2 Project; its"
              + " Bzip2DivSufSort is converted from libdivsufsort 1.2.3, Copyright (c) 2003-2008 Yuta Mori; and its"
              + " FastLz is refactored code of jfastlz, Copyright (c) 2009 William Kinney; all three under the MIT"
              + " License. Its ProtobufVarint32FrameDecoder and ProtobufVarint32LengthFieldPrepender of"
              + " io.netty.handler.codec.protobuf hold varint32 code copied from Google's Protocol Buffers, under the"
              + " 3-clause BSD license. Its package"
              + " io.netty.handler.codec.base64 is derived from Robert Harder's Base64 encoder and decoder, which is"
              + " in the public domain. lib/licenses/netty-codec/license/ holds the texts that Netty's NOTICE.txt"
              + " names for them: LICENSE.jbzip2.txt, LICENSE.libdivsufsort.txt, LICENSE.jfastlz.txt,"
              + " LICENSE.protobuf.txt and LICENSE.base64.txt.")),
      new Entry("io.netty:netty-codec-http", "4.1.127.Final", null, "BSD-3-Clause AND MIT", List.of(
          "netty-codec-http's WebSocket07, WebSocket08 and WebSocket13 frame decoders and encoders of"
              + " io.netty.handler.codec.http.websocketx carry the notice of Webbit, Copyright (c) 2011, Joe Walnes"
              + " and contributors, a 3-clause BSD license (lib/licenses/netty-codec-http/license/LICENSE.webbit.txt),"
              + " and its Utf8Validator there adapts the UTF-8 decoder of Bjoern Hoehrmann, Copyright (c) 2008-2009,"
              + " under the MIT License (lib/licenses/netty-codec-http/Utf8Validator-LICENSE.txt).")),
      new Entry("io.netty:netty-codec-http2", "4.1.127.Final", null, "MIT", List.of(
          "netty-codec-http2's HPACK classes (Hpack* of io.netty.handler.codec.http2) carry the notice of"
              + " Twitter's hpack, Copyright 2014 Twitter, Inc., under the Apache License 2.0"
              + " (license-texts/Apache-2.0.txt). Its HpackHuffmanDecoder, made"
              + " table-driven after python-hyper's hpack by Netty's commit ff0045e3e1, is the code for which"
              + " Netty's NOTICE.txt names the HPACK code of Cory Benfield (python-hyper hpack) and of Tatsuhiro"
              + " Tsujikawa (nghttp2), both under the MIT License; license/LICENSE.hyper-hpack.txt and"
              + " LICENSE.nghttp2-hpack.txt give their notices.")),
      new Entry("io.netty:netty-common", "4.1.127.Final", null, "MIT", List.of(
          "netty-common's CommonsLogger, FormattingTuple, InternalLogger, JdkLogger, Log4JLogger and"
              + " MessageFormatter of io.netty.util.internal.logging carry the notice of SLF4J, Copyright (c)"
              + " 2004-2011 QOS.ch, under the MIT License (lib/licenses/netty-common/license/LICENSE.slf4j.txt). Its"
              + " io.netty.util.internal.ThreadLocalRandom was written by Doug Lea with members of the JCP JSR-166"
              + " Expert Group and released to the public domain (license/LICENSE.jsr166y.txt). It also holds"
              + " JCTools 4.0.5, relocated to io.netty.util.internal.shaded.org.jctools, methods of Apache"
              + " Harmony in io.netty.util.NetUtil, and methods of Apache Commons Lang in io.netty.util.AsciiString,"
              + " all under the Apache License 2.0 (license/LICENSE.jctools.txt; LICENSE.harmony.txt and"
              + " NOTICE.harmony.txt; LICENSE.commons-lang.txt).")),
      new Entry("io.netty:netty-resolver-dns-native-macos", "4.1.127.Final", null, null, List.of(
          "netty-resolver-dns-native-macos's libraries for macOS are compiled with Apple's dnsinfo.h, Copyright (c)"
              + " 2004-2006, 2008, 2009, 2011 Apple Inc., which is subject to the Apple Public Source License 2.0"
              + " and which Netty's NOTICE.txt names (license/LICENSE.dnsinfo.txt of Netty's source). The"
              + " header holds only declarations, types and macros. The libraries' code is Netty's, and the two"
              + " functions of the header they call, dns_configuration_copy and dns_configuration_free, they import"
              + " from macOS's /usr/lib/libSystem.B.dylib; so no code under the APSL 2.0 is in this jar, and"
              + " neither FRAGPIPE-GUI-THIRD-PARTY.md nor lib/THIRD-PARTY-LICENSES.txt names that license for it.")),
      new Entry("javax.annotation:javax.annotation-api", "1.3.2", null, null, List.of(
          "javax.annotation-api's jar carries the CDDL 1.0 as its LICENSE.txt, but its source files name the"
              + " CDDL 1.1 (https://oss.oracle.com/licenses/CDDL+GPL-1.1), as FRAGPIPE-GUI-THIRD-PARTY.md"
              + " names it.")),
      new Entry("javax.servlet:javax.servlet-api", "3.1.0", null, "Apache-2.0", List.of(
          "javax.servlet-api's jar carries the CDDL 1.0 as its LICENSE.txt, but its source files name the CDDL 1.1"
              + " (https://glassfish.dev.java.net/public/CDDL+GPL_1_1.html), as FRAGPIPE-GUI-THIRD-PARTY.md"
              + " names it. 40 of them incorporate work of the Apache Software Foundation (Copyright 2004), under the"
              + " Apache License"
              + " 2.0; license-texts/Apache-2.0.txt is its text.")),
      new Entry("javax.ws.rs:jsr311-api", "1.1.1", null, "Apache-2.0", List.of(
          "jsr311-api's javax.ws.rs.core.GenericEntity incorporates work of Google Inc. (Copyright (C) 2006), under the"
              + " Apache License 2.0; license-texts/Apache-2.0.txt is its text.")),
      new Entry("org.apache.commons:commons-math3", "3.6.1", null, "BSD-3-Clause AND BSD-2-Clause AND Minpack",
          List.of(
          "commons-math3 holds code of others under their own licenses, whose notices and texts the"
              + " META-INF/LICENSE.txt of its jar gives: org.apache.commons.math3.random.MersenneTwister"
              + " (Makoto Matsumoto and Takuji Nishimura, 3-clause BSD), the Sobol direction numbers"
              + " assets/org/apache/commons/math3/random/new-joe-kuo-6.1000 that SobolSequenceGenerator reads (Frances"
              + " Y. Kuo and Stephen Joe, 3-clause BSD), BracketFinder, PowellOptimizer and in part BrentOptimizer of"
              + " optim and optimization (from SciPy, 3-clause BSD), GraggBulirschStoerIntegrator and"
              + " GraggBulirschStoerStepInterpolator of ode.nonstiff (from E. Hairer's odex, 2-clause BSD), and the"
              + " LevenbergMarquardtOptimizer classes of optimization.general, optim.nonlinear.vector.jacobian and"
              + " fitting.leastsquares, and util.MathArrays.safeNorm (from MINPACK, Copyright 1999 University of"
              + " Chicago, under the Minpack license).")),
      new Entry("org.apache.curator:curator-client", "5.2.0", null, "MPL-2.0", List.of(
          "curator-client holds Guava 27.0.1-jre, relocated to org.apache.curator.shaded.com.google. Its"
              + " PublicSuffixPatterns holds " + PSL + ", as Guava's commit"
              + " 94863a0c8957efba6b443c2b316a0d8b46b8790c of 2018-10-16 updated it. Its source is"
              + " https://github.com/google/guava/blob/v27.0.1/guava/src/com/google/thirdparty/publicsuffix/"
              + "PublicSuffixPatterns.java; that of the list is at " + PSL_SOURCE + "."),
          List.of(guavaPsl("the PublicSuffixPatterns of the Guava 27.0.1-jre it holds", "v27.0.1"))),
      new Entry("org.apache.hadoop:hadoop-common", "3.4.3", null, "BSD-3-Clause", List.of(
          "hadoop-common's package org.apache.hadoop.util.bloom is Copyright (c) 2005, European Commission project"
              + " OneLab, under a 3-clause BSD license; lib/licenses/hadoop-common/licenses/LICENSE-bloomfilter.txt"
              + " is the text Hadoop's LICENSE.txt points to. Its org.apache.hadoop.util.PureJavaCrc32C states that"
              + " some portions of it are Copyright (c) 2004-2006 Intel Corporation and licensed under the BSD"
              + " license, and names no text of it; lib/licenses/hadoop-common/NOTICE-PureJavaCrc32C.txt gives that"
              + " notice.")),
      new Entry("org.apache.hadoop:hadoop-yarn-common", "3.4.3", null, "MIT", List.of(
          "hadoop-yarn-common's webapps/static/ holds jQuery 3.6.0, jQuery UI 1.13.2 with the theme of jQuery UI"
              + " 1.9.1, DataTables 1.11.5 and jsTree 1.0-rc3, under the MIT License (jsTree under the MIT License"
              + " or the GPL 2.0, which Hadoop takes under the MIT License); lib/licenses/hadoop-yarn-common/licenses/"
              + " holds the texts Hadoop's LICENSE.txt points to (LICENSE-jquery.txt, LICENSE-datatables.txt and"
              + " LICENSE-jstree.txt).")),
      new Entry("org.apache.hadoop.thirdparty:hadoop-shaded-guava", "1.5.0", null, "MIT AND MPL-2.0", List.of(
          "hadoop-shaded-guava holds checker-qual 3.51.1, under the MIT License, relocated to"
              + " org.apache.hadoop.thirdparty.org.checkerframework. checker-qual's LICENSE.txt of that version, to"
              + " which hadoop-shaded-guava's LICENSE.txt points in licenses-binary/, is the text of the"
              + " META-INF/LICENSE.txt of lib/'s checker-qual jar.",
          "hadoop-shaded-guava holds Guava 33.4.8-jre, relocated to org.apache.hadoop.thirdparty.com.google. Its"
              + " PublicSuffixPatterns holds " + PSL + ", as Guava's commit"
              + " d25d62fc843ece1c3866859bc8639b815093eac8 of 2025-03-11 updated it. Its source is"
              + " https://github.com/google/guava/blob/v33.4.8/guava/src/com/google/thirdparty/publicsuffix/"
              + "PublicSuffixPatterns.java; that of the list is at " + PSL_SOURCE + "."),
          List.of(guavaPsl("the PublicSuffixPatterns of the Guava 33.4.8-jre it holds", "v33.4.8"))),
      new Entry("org.apache.hadoop.thirdparty:hadoop-shaded-protobuf_3_25", "1.5.0", null, "BSD-3-Clause", List.of(
          "hadoop-shaded-protobuf_3_25 is protobuf-java 3.25.5, under the 3-clause BSD license, relocated to"
              + " org.apache.hadoop.thirdparty.protobuf; lib/licenses/hadoop-shaded-protobuf_3_25/licenses-binary/"
              + "LICENSE.protobuf.txt, from its jar, is protobuf's license.")),
      new Entry("org.apache.httpcomponents:httpclient", "4.5.13", null, "MPL-2.0", List.of(
          "httpclient's mozilla/public-suffix-list.txt is " + PSL + ", from"
              + " https://publicsuffix.org/list/effective_tld_names.dat; the file is its own source."
              + " lib/licenses/httpclient/LICENSE.txt, httpclient's LICENSE.txt of release 4.5.13, gives its notice"
              + " and the license's text."),
          List.of("the Public Suffix List (MPL-2.0) in its mozilla/public-suffix-list.txt: the file itself, which is"
              + " in source form")),
      new Entry("org.apache.kerby:kerb-util", "2.0.3", null, null, List.of(
          "kerb-util's ccache.txt and keytab.txt, descriptions of the Kerberos credential cache and keytab file"
              + " formats, are Copyright (C) 2006-2013 Simon Josefsson and Copyright (C) 2006 Michael B Allen. Each"
              + " ends with a permission notice of its own (copying, modification and distribution are granted"
              + " provided that the copyright notice is included in all copies), which the jar's copies keep.")),
      new Entry("org.apache.parquet:parquet-jackson", "1.17.0", null, "MIT AND BSD-2-Clause AND BSL-1.0", List.of(
          "parquet-jackson holds jackson-core 2.19.2, relocated to shaded.parquet.com.fasterxml.jackson, with"
              + " FastDoubleParser (MIT, Copyright (c) 2023 Werner Randelshofer), which has code derived from"
              + " fast_double_parser (BSL-1.0), fast_float (MIT) and bigint (BSD-2-Clause), and Schubfach (MIT,"
              + " Copyright 2018-2020 Raffaello Giulietti). lib/licenses/parquet-jackson/ holds FastDoubleParser's"
              + " MIT license as FastDoubleParser-MIT-LICENSE, from the commit its FastDoubleParser-NOTICE names"
              + " (the jar's FastDoubleParser-LICENSE is the Apache License 2.0), and Schubfach's notice as"
              + " schubfach-LICENSE.")),
      new Entry("org.codehaus.plexus:plexus-utils", "3.6.0", null,
          "Apache-1.1 AND BSD-3-Clause AND BSD-2-Clause AND xpp", List.of(
          "plexus-utils has ten classes of org.codehaus.plexus.util under the Apache Software License 1.1"
              + " (DirectoryScanner, ExceptionUtils, Expand, FileUtils, IOUtil, InterpolationFilterReader, Os,"
              + " SelectorUtils, StringInputStream and StringUtils); lib/licenses/plexus-utils/apache-1.1-notices.txt"
              + " gives their notices.",
          "plexus-utils's org.codehaus.plexus.util.xml.pull.MXParser is Copyright (c) 2003 Extreme! Lab, Indiana"
              + " University, under the Indiana University Extreme! Lab Software License, Version 1.2 that its source"
              + " gives, whose text matches SPDX's template of the XPP License (xpp);"
              + " lib/licenses/plexus-utils/MXParser-LICENSE.txt is that text, with its copyright line, from the end"
              + " of MXParser.java. The jar keeps version 1.1.1 of that license as"
              + " licenses/extreme.indiana.edu.license.TXT.",
          "plexus-utils's MXSerializer and the XmlPull API classes XmlPullParser, XmlSerializer and"
              + " XmlPullParserException of org.codehaus.plexus.util.xml.pull say that their license is in an"
              + " accompanying LICENSE.txt, available also at http://www.xmlpull.org/; plexus-utils holds no such"
              + " file. In XPP3's source distribution xpp3-1.1.3.4d_b4_src.tgz, the LICENSE.txt beside the sources of"
              + " the XmlPull API states that the API is in the public domain; there MXSerializer has no such line,"
              + " and the distribution's LICENSE.txt is the Extreme! Lab Software License 1.1.1 that the jar keeps.",
          "plexus-utils's Commandline, StreamConsumer and StreamPumper of org.codehaus.plexus.util.cli come from"
              + " CruiseControl, Copyright (c) 2001-2003, ThoughtWorks, Inc., under the 3-clause BSD license of"
              + " licenses/thoughtworks.TXT. Its NOTICE names Javolution, whose 2-clause BSD license it keeps as"
              + " licenses/javolution.license.TXT. Its CachedMap, FastMap and TypeFormat of org.codehaus.plexus.util"
              + " come from J.A.D.E. (http://jade.dautelle.com/) and state that they are public domain (not"
              + " copyrighted).")),
      new Entry("org.eclipse.jetty:jetty-util", "9.4.57.v20241219", null, "MIT", List.of(
          "jetty-util's org.eclipse.jetty.util.Utf8Appendable holds the UTF-8 decoder of Bjoern Hoehrmann,"
              + " Copyright (c) 2008-2009, under the MIT License; lib/licenses/jetty-util/Utf8Appendable-LICENSE.txt"
              + " gives its notice. Its org.eclipse.jetty.util.security.UnixCrypt is Copyright 1996 Aki Yoshida,"
              + " modified in April 2001 by Iris Van den Broeke and Daniel Deville, under a permission notice of its"
              + " own (use, copying, modification and distribution are granted provided that the copyright notice"
              + " appears in all copies), which lib/licenses/jetty-util/NOTICE.txt gives.")),
      new Entry("org.hipparchus:hipparchus-core", "1.8", null, "BSD-3-Clause AND CC-BY-SA-2.5", List.of(
          "hipparchus-core's org.hipparchus.random.MersenneTwister is translated from the MT19937 C code, Copyright"
              + " (C) 1997-2002 Makoto Matsumoto and Takuji Nishimura, and its"
              + " assets/org/hipparchus/random/new-joe-kuo-6.1000 holds the Sobol direction numbers of Frances Y. Kuo"
              + " and Stephen Joe, Copyright (c) 2008, which SobolSequenceGenerator reads; both are under 3-clause BSD"
              + " licenses, and lib/licenses/hipparchus-core/LICENSE.txt gives both texts. Its"
              + " org.hipparchus.exception.UTF8Control is, as its documentation says, very slightly adapted from"
              + " BalusC's answer to the Stack Overflow question 'How to use UTF-8 in resource properties with"
              + " ResourceBundle' (https://stackoverflow.com/a/4660195), posted on 2011-01-11 and so under CC BY-SA"
              + " 2.5, Stack Overflow's license for content posted before April 2011; no text of it comes with the"
              + " jar. lib/licenses/hipparchus-core/NOTICE-UTF8Control.txt gives that attribution.")),
      new Entry("org.jetbrains.kotlin:kotlin-stdlib", "2.1.21", null, "BSD-3-Clause AND BSL-1.0", List.of(
          "kotlin-stdlib's kotlin.time has code of Stephen Colebourne & Michael Nascimento Santos under the 3-clause"
              + " BSD license (lib/licenses/kotlin-stdlib/third_party/threetenbp_license.txt), and its inverse"
              + " hyperbolic functions (MathJVM.kt) are derived from the special math functions of Boost, Copyright"
              + " Eric Ford & Hubert Holin 2001, under the Boost Software License 1.0"
              + " (third_party/boost_LICENSE.txt), as Kotlin's license/README.md of v2.1.21 says;"
              + " lib/licenses/kotlin-stdlib/NOTICE.txt is Kotlin's license/NOTICE.txt there.")),
      new Entry("org.jfree:jfreechart", "1.5.3", null, "Apache-2.0", List.of(
          "jfreechart's package org.jfree.data.json.impl (JSONArray, JSONAware, JSONObject, JSONStreamAware and"
              + " JSONValue) comes from JSON.simple by Fang Yidong (https://code.google.com/p/json-simple/), under"
              + " the Apache License 2.0, modified; license-texts/Apache-2.0.txt is its text.")),
      new Entry("org.jline:jline", "3.9.0", null, "Apache-2.0", List.of(
          "jline's org.jline.builtins.Options (code from Apache Felix Gogo Shell), org.jline.builtins.ScreenTerminal"
              + " (copied from the Apache Karaf WebConsole Gogo plugin), org.jline.reader.EOFError and SyntaxError,"
              + " and org.jline.utils.AnsiWriter and org.jline.terminal.impl.jansi.win.WindowsAnsiWriter come under"
              + " the Apache License 2.0; license-texts/Apache-2.0.txt is its text. The NOTICE files of Apache"
              + " Felix Gogo and Apache Karaf, which the headers of the first four point to, are"
              + " lib/licenses/jline/felix-gogo-NOTICE.txt and karaf-NOTICE.txt.")),
      new Entry("org.xerial.snappy:snappy-java", "1.1.10.7", null,
          "BSD-3-Clause AND MIT AND LicenseRef-MinGW-w64-runtime AND GPL-3.0-or-later WITH GCC-exception-3.1"
              + " AND Apache-2.0 WITH LLVM-exception", List.of(
          "snappy-java's native libraries hold Snappy (BSD-3-Clause) and BitShuffle (MIT), whose texts"
              + " third-party-licenses.py takes from their repositories (COPYING of google/snappy and LICENSE of"
              + " kiyo-masui/bitshuffle). Its Windows libraries for x86 and x86_64 were built with MXE"
              + " (GCC 5.5.0, mingw-w64 v6.0.0) and are statically linked against the MinGW-w64 runtime,"
              + " winpthreads and GCC 5.5.0's C++ runtime libraries libstdc++ and libsupc++ (GPL-3.0-or-later WITH"
              + " GCC-exception-3.1); that for aarch64 is statically linked against the MinGW-w64 runtime and LLVM's"
              + " libc++abi and libunwind (Apache-2.0 WITH LLVM-exception)."
              + " license-texts/LicenseRef-MinGW-w64-runtime.txt gives the runtime's notices,"
              + " and mingw-w64-libraries/winpthreads/COPYING of mingw-w64 those of winpthreads (the same from"
              + " v3.0.0 to v13.0.0). Its"
              + " other native libraries hold"
              + " code of GCC's runtime libraries too, under GPL-3.0-or-later WITH GCC-exception-3.1: those for Linux"
              + " (x86, x86_64, ppc, ppc64, ppc64le, s390x, aarch64 and riscv64) are statically linked against"
              + " libstdc++, libsupc++ and libgcc's unwinder of GCC 4.8.3, 4.8.5, 6.3.0, 8.5.0 or 11.3.0, those for"
              + " AIX (ppc and ppc64) against libstdc++, libsupc++ and libgcc (its unwinder, its rs6000 cxa_atexit"
              + " code and, for ppc, its 64-bit division) of GCC 4.8.1, and those for SunOS (sparc and x86) hold"
              + " libgcc's unwinder of GCC 4.5.2. Its"
              + " org.xerial.snappy.PureJavaCrc32C states that some portions of it are Copyright (c) 2004-2006 Intel"
              + " Corporation and licensed under the BSD license, and names no text of it;"
              + " lib/licenses/snappy-java/NOTICE-PureJavaCrc32C.txt gives that notice.")));

  /** The entries by module and version (see {@link #key}). */
  private final Map<String, Entry> byVersion = new LinkedHashMap<>();

  /** @throws IllegalArgumentException when two entries are for one version of one module */
  public LibraryLicenses(List<Entry> entries) {
    for (Entry e : entries) {
      if (byVersion.put(key(e.module(), e.version()), e) != null) {
        throw new IllegalArgumentException("LibraryLicenses has two entries for " + e.module() + " " + e.version());
      }
    }
  }

  private static String key(String module, String version) {
    return module + " " + version;
  }

  /** The entry for {@code library}'s module at its version, or null. */
  private Entry entry(MasterLicense.Library library) {
    return byVersion.get(key(library.name(), library.version()));
  }

  /** Those of the jars of FragPipe's lib/. */
  public static LibraryLicenses repository() {
    return new LibraryLicenses(REPOSITORY);
  }

  /** Every entry, in the order given. */
  public List<Entry> entries() {
    return List.copyOf(byVersion.values());
  }

  /**
   * The SPDX expression of {@code library}'s own license: its entry's, when that names one, else the one its POM names.
   *
   * @throws IllegalArgumentException when the POM's is the one and is not known (see {@link PomLicenses#expression})
   */
  public String own(MasterLicense.Library library) {
    Entry e = entry(library);
    return e != null && e.license() != null ? e.license() : PomLicenses.expression(library.name(), library.licenses());
  }

  /**
   * The SPDX expression of what {@code library}'s jar holds: its own license, AND the licenses of the code it bundles.
   *
   * @throws IllegalArgumentException as {@link #own} does
   */
  public String expression(MasterLicense.Library library) {
    Entry e = entry(library);
    return e == null || e.bundles() == null ? own(library) : and(own(library), e.bundles());
  }

  /** The bundles of {@code library}'s entry, null when it has no entry for its version or the entry names none. */
  public String bundles(MasterLicense.Library library) {
    Entry e = entry(library);
    return e == null ? null : e.bundles();
  }

  /** The sources of {@code library}'s entry, none when it has no entry for its version (see {@link Entry}). */
  public List<String> sources(MasterLicense.Library library) {
    Entry e = entry(library);
    return e == null ? List.of() : e.sources();
  }

  /**
   * The entries that are not for a jar of {@code libraries}: those of a module that lib/ holds no jar of, or holds only
   * at other versions; each as "module version: what lib/ holds".
   */
  public List<String> stale(Collection<MasterLicense.Library> libraries) {
    List<String> stale = new ArrayList<>();
    for (Entry e : byVersion.values()) {
      List<String> versions = libraries.stream().filter(l -> l.name().equals(e.module()))
          .map(MasterLicense.Library::version).toList();
      if (versions.isEmpty()) {
        stale.add(e.module() + " " + e.version() + ": lib/ holds no jar of it");
      } else if (!versions.contains(e.version())) {
        stale.add(e.module() + " " + e.version() + ": lib/ holds " + String.join(", ", versions));
      }
    }
    return stale;
  }

  /**
   * {@code expressions} joined with AND, each term once: an expression whose terms an OR outside parentheses joins is
   * put in parentheses; one whose terms ANDs join gives each of them.
   */
  static String and(String... expressions) {
    Set<String> terms = new LinkedHashSet<>();
    for (String expression : expressions) {
      String e = expression.strip();
      if (split(e, "OR").size() > 1) {
        terms.add("(" + e + ")");
      } else {
        terms.addAll(split(e, "AND"));
      }
    }
    return String.join(" AND ", terms);
  }

  /** The terms of {@code expression} that {@code operator} joins outside parentheses. */
  private static List<String> split(String expression, String operator) {
    String separator = " " + operator + " ";
    List<String> terms = new ArrayList<>();
    int depth = 0;
    int start = 0;
    for (int i = 0; i < expression.length(); i++) {
      char c = expression.charAt(i);
      if (c == '(') {
        depth++;
      } else if (c == ')') {
        depth--;
      } else if (depth == 0 && expression.startsWith(separator, i)) {
        terms.add(expression.substring(start, i).strip());
        start = i + separator.length();
        i = start - 1;
      }
    }
    terms.add(expression.substring(start).strip());
    return terms;
  }
}
