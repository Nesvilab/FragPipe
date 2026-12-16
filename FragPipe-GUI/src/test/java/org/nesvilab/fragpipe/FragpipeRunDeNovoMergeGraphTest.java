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

package org.nesvilab.fragpipe;

import static org.junit.Assert.assertEquals;
import static org.junit.Assert.assertThrows;
import static org.junit.Assert.assertTrue;

import java.nio.file.Path;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import org.jgrapht.Graph;
import org.jgrapht.Graphs;
import org.jgrapht.graph.DirectedAcyclicGraph;
import org.jgrapht.traverse.TopologicalOrderIterator;
import org.jooq.lambda.Seq;
import org.junit.Before;
import org.junit.Test;
import org.nesvilab.fragpipe.cmd.CmdAppendFile;
import org.nesvilab.fragpipe.cmd.CmdBase;
import org.nesvilab.fragpipe.cmd.CmdDeNovo;
import org.nesvilab.fragpipe.cmd.CmdDeNovoMerge;
import org.nesvilab.fragpipe.cmd.CmdDiann;
import org.nesvilab.fragpipe.cmd.CmdExtendedAAResultsEdit;
import org.nesvilab.fragpipe.cmd.CmdFpopReporter;
import org.nesvilab.fragpipe.cmd.CmdFragDia;
import org.nesvilab.fragpipe.cmd.CmdFragReporter;
import org.nesvilab.fragpipe.cmd.CmdFragSpecLib;
import org.nesvilab.fragpipe.cmd.CmdExportMatchedFragments;
import org.nesvilab.fragpipe.cmd.CmdGlycoReporter;
import org.nesvilab.fragpipe.cmd.CmdGlycoShepherd;
import org.nesvilab.fragpipe.cmd.CmdIonquant;
import org.nesvilab.fragpipe.cmd.CmdIprophet;
import org.nesvilab.fragpipe.cmd.CmdMBGMatch;
import org.nesvilab.fragpipe.cmd.CmdMsfraggerDigest;
import org.nesvilab.fragpipe.cmd.CmdOPair;
import org.nesvilab.fragpipe.cmd.CmdPairScans;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherAbacus;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherReport;
import org.nesvilab.fragpipe.cmd.CmdPtmshepherd;
import org.nesvilab.fragpipe.cmd.CmdSkyline;
import org.nesvilab.fragpipe.cmd.CmdTmtIntegrator;
import org.nesvilab.fragpipe.cmd.CmdTransferLearning;
import org.nesvilab.fragpipe.cmd.CmdWriteSubMzml;
import org.nesvilab.fragpipe.internal.DefEdge;

/**
 * Where the FragNovo merge into psm.tsv runs ({@link FragpipeRun#addDeNovoMergeToGraph}): after
 * FragNovo and before the tools that read psm.tsv after Philosopher's report, which the run's
 * topological order would otherwise run as soon as the report has. The graph holds the commands
 * from the report on, one of each as FragpipeRun builds them (three IonQuant, two FragReporter),
 * with the ordering edges FragpipeRun declares between them; nothing is executed.
 */
public class FragpipeRunDeNovoMergeGraphTest {

  private final Path wd = Path.of("wd");
  private final CmdBase report = new CmdPhilosopherReport(true, wd);
  private final CmdBase iprophet = new CmdIprophet(true, wd);
  private final CmdBase abacus = new CmdPhilosopherAbacus(true, wd);
  private final CmdBase deNovo = new CmdDeNovo(true, wd);
  private final CmdBase merge = new CmdDeNovoMerge(true, wd);
  private final CmdBase ptmShepherd = new CmdPtmshepherd(true, wd);
  private final CmdBase pairScans = new CmdPairScans(true, wd);
  private final CmdBase oPair = new CmdOPair(true, wd);
  private final CmdBase glycoShepherd = new CmdGlycoShepherd(true, wd);
  private final CmdBase appendFile = new CmdAppendFile(true, wd);
  private final CmdBase ptmShepherdAppend = new CmdAppendFile(true, wd);
  private final CmdBase mbgMatch = new CmdMBGMatch(true, wd);
  private final CmdBase ionQuant = new CmdIonquant(true, wd);
  private final CmdBase tmtIonQuant = new CmdIonquant(true, wd);
  private final CmdBase tmtIonQuantIsobaric = new CmdIonquant(true, wd);
  private final CmdBase tmt = new CmdTmtIntegrator(true, wd);
  private final CmdBase fragSpecLib = new CmdFragSpecLib(true, wd);
  private final CmdBase msfraggerDigest = new CmdMsfraggerDigest(true, wd);
  private final CmdBase transferLearning = new CmdTransferLearning(true, wd);
  private final CmdBase diann = new CmdDiann(true, wd);
  private final CmdBase fragDia = new CmdFragDia(true, wd);
  private final CmdBase fragReporter = new CmdFragReporter(true, wd);
  private final CmdBase glycoReporter = new CmdGlycoReporter(true, wd);
  private final CmdBase fpopReporter = new CmdFpopReporter(true, wd);
  private final CmdBase skyline = new CmdSkyline(true, wd);
  private final CmdBase fragReporterSkyline = new CmdFragReporter(true, wd, CmdFragReporter.NAME_SKYLINE);
  private final CmdBase writeSubMzml = new CmdWriteSubMzml(true, wd);
  private final CmdBase fragVizAnnotate = new CmdExportMatchedFragments(true, wd);
  private final CmdBase extendedAaResultsEdit = new CmdExtendedAAResultsEdit(true, wd);
  /** The commands that read psm.tsv after the report, each a vertex of its own. */
  private final List<CmdBase> readers = List.of(ptmShepherd, glycoShepherd, mbgMatch, oPair,
      ionQuant, tmtIonQuant, tmtIonQuantIsobaric, tmt, fragSpecLib, diann, fragDia, fragReporter,
      glycoReporter, fpopReporter, skyline, fragReporterSkyline, writeSubMzml,
      fragVizAnnotate, extendedAaResultsEdit);
  private Graph<CmdBase, DefEdge> graph;

  @Before
  public void setUp() {
    graph = new DirectedAcyclicGraph<>(DefEdge.class);
    // as declared in FragpipeRun, FragNovo first; the commands before the report are left out
    in(deNovo, report);
    in(iprophet, report);
    in(abacus, report, iprophet);
    in(ptmShepherd, report, abacus);
    in(pairScans, report, abacus);
    in(oPair, pairScans);
    in(glycoShepherd, report, abacus);
    FragpipeRun.addModMassListAppendToGraph(graph, appendFile, glycoShepherd, ionQuant, tmtIonQuant,
        tmtIonQuantIsobaric);
    FragpipeRun.addModMassListAppendToGraph(graph, ptmShepherdAppend, ptmShepherd, ionQuant, tmtIonQuant,
        tmtIonQuantIsobaric);
    in(mbgMatch, report, abacus, glycoShepherd, oPair, appendFile);
    in(ionQuant, report, abacus, ptmShepherd, glycoShepherd, mbgMatch);
    in(tmtIonQuant, report, abacus, ptmShepherd, glycoShepherd, oPair, mbgMatch);
    in(tmtIonQuantIsobaric, report, abacus, ptmShepherd, glycoShepherd, ionQuant);
    in(tmt, report, abacus, ptmShepherd, glycoShepherd, tmtIonQuant, tmtIonQuantIsobaric);
    in(fragSpecLib, report, oPair, glycoShepherd, ptmShepherd);
    in(msfraggerDigest, fragSpecLib);
    in(transferLearning, fragSpecLib, msfraggerDigest);
    in(diann, fragSpecLib, transferLearning);
    in(fragDia, fragSpecLib, transferLearning, report, oPair, glycoShepherd, ptmShepherd);
    in(fragReporter, diann);
    in(glycoReporter, report, abacus, glycoShepherd, mbgMatch, oPair, ionQuant, tmt, tmtIonQuant,
        tmtIonQuantIsobaric, diann, fragDia, fragReporter);
    in(fpopReporter, report, abacus, glycoShepherd, mbgMatch, oPair, ionQuant, tmt, tmtIonQuant,
        tmtIonQuantIsobaric, diann, fragDia, fragReporter);
    in(skyline, diann, fragDia, fragReporter, fragSpecLib, report, glycoReporter, fpopReporter);
    in(fragReporterSkyline, skyline);
    in(writeSubMzml, report);
    in(extendedAaResultsEdit, report, abacus, ionQuant, tmt, tmtIonQuant, tmtIonQuantIsobaric,
        diann, fragDia, fragReporter, glycoReporter, fpopReporter, glycoShepherd, oPair, mbgMatch,
        ptmShepherd, fragSpecLib, skyline, fragReporterSkyline,
        fragVizAnnotate, writeSubMzml);
    FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, fragVizAnnotate);
  }

  /** Taking a class out, or adding one, changes which tools can open psm.tsv before the merge. */
  @Test
  public void theReadersAreTheToolsAfterTheReportThatOpenPsmTsv() {
    assertEquals(Set.of(CmdPtmshepherd.class, CmdGlycoShepherd.class, CmdMBGMatch.class,
        CmdOPair.class, CmdIonquant.class, CmdTmtIntegrator.class, CmdFragSpecLib.class,
        CmdDiann.class, CmdFragDia.class, CmdFragReporter.class, CmdGlycoReporter.class,
        CmdFpopReporter.class, CmdSkyline.class, CmdWriteSubMzml.class,
        CmdExportMatchedFragments.class, CmdExtendedAAResultsEdit.class),
        FragpipeRun.PSM_TSV_READERS);
  }

  /** WriteSubMzml follows the report alone, so it is ready to run before FragNovo has finished. */
  @Test
  public void withoutTheEdgesAReaderCouldOpenPsmTsvBeforeTheMerge() {
    in(merge, deNovo);
    final List<CmdBase> order = order();
    assertTrue(order.toString(), order.indexOf(writeSubMzml) < order.indexOf(merge));
  }

  @Test
  public void theMergeRunsAfterFragNovoAndBeforeEveryReader() {
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    final List<CmdBase> order = order();
    assertTrue(order.toString(), order.indexOf(deNovo) < order.indexOf(merge));
    for (CmdBase reader : readers) {
      assertTrue(reader + " in " + order, order.indexOf(merge) < order.indexOf(reader));
    }
    // the report still runs before FragNovo, which reads psm.tsv to fine-tune
    assertTrue(order.toString(), order.indexOf(report) < order.indexOf(deNovo));
  }

  /**
   * PTM-Shepherd, preparing psm.tsv for IonQuant, writes the mass shifts of the merged psm.tsv, and the append of the masses
   * it wrote to IonQuant's --modlist runs after it and before every IonQuant.
   */
  @Test
  public void ptmShepherdsMassesReachEveryIonQuantAfterTheMerge() {
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    final List<CmdBase> order = order();
    assertTrue(order.toString(), order.indexOf(merge) < order.indexOf(ptmShepherd));
    assertTrue(order.toString(), order.indexOf(ptmShepherd) < order.indexOf(ptmShepherdAppend));
    for (CmdBase quant : List.of(ionQuant, tmtIonQuant, tmtIonQuantIsobaric)) {
      assertTrue(quant + " in " + order, order.indexOf(ptmShepherdAppend) < order.indexOf(quant));
    }
  }

  /** Each IonQuant and FragReporter instance gets its own edge, and no tool that skips psm.tsv does. */
  @Test
  public void theMergeOrdersEveryReaderInstanceAndNothingElse() {
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    assertEquals(new HashSet<>(readers), new HashSet<>(Graphs.successorListOf(graph, merge)));
    assertEquals(List.of(deNovo), Graphs.predecessorListOf(graph, merge));
  }

  /** The graph throws on an edge that would close a cycle, so adding the edges proves there is none. */
  @Test
  public void theEdgesAddNoCycle() {
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    assertEquals(readers.size() + 1, graph.edgesOf(merge).size());
  }

  /** Were FragNovo ordered after a psm.tsv reader, the merge could not run before that reader. */
  @Test
  public void aReaderBeforeFragNovoIsRefused() {
    in(deNovo, ionQuant);
    assertThrows(IllegalArgumentException.class,
        () -> FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge));
  }

  @Test
  public void declaringTheEdgesTwiceAddsNothing() {
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    final int edges = graph.edgeSet().size();
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    assertEquals(edges, graph.edgeSet().size());
  }

  private List<CmdBase> order() {
    return Seq.seq(new TopologicalOrderIterator<>(graph)).toList();
  }

  /** {@code node} after each of {@code deps}, as FragpipeRun's addToGraph with DIRECTION.IN. */
  private void in(CmdBase node, CmdBase... deps) {
    graph.addVertex(node);
    for (CmdBase dep : deps) {
      graph.addVertex(dep);
      graph.addEdge(dep, node);
    }
  }
}
