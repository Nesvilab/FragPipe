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
import org.nesvilab.fragpipe.cmd.CmdExtendedAAResultsEdit;
import org.nesvilab.fragpipe.cmd.CmdExportMatchedFragments;
import org.nesvilab.fragpipe.cmd.CmdFragViz;
import org.nesvilab.fragpipe.cmd.CmdGlycoReporter;
import org.nesvilab.fragpipe.cmd.CmdGlycoShepherd;
import org.nesvilab.fragpipe.cmd.CmdIonquant;
import org.nesvilab.fragpipe.cmd.CmdMBGMatch;
import org.nesvilab.fragpipe.cmd.CmdOPair;
import org.nesvilab.fragpipe.cmd.CmdPairScans;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherAbacus;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherReport;
import org.nesvilab.fragpipe.cmd.CmdPtmshepherd;
import org.nesvilab.fragpipe.cmd.CmdTmtIntegrator;
import org.nesvilab.fragpipe.cmd.CmdWriteSubMzml;
import org.nesvilab.fragpipe.internal.DefEdge;

/**
 * FragViz's two steps: its annotation of psm.tsv ("Export matched fragments") after every tool that
 * reads or rewrites psm.tsv ({@link FragpipeRun#addPsmTsvAnnotationToGraph}), and the FragViz
 * project after every other step ({@link FragpipeRun#addAfterEveryOther}), so that the project
 * packs the annotated psm.tsv. The graph is an O-Pair glyco search quantified with TMT through
 * IonQuant (an MS1 run, then an isobaric one, then TMT-Integrator), with the ordering edges
 * FragpipeRun declares between them; nothing is executed.
 */
public class FragpipeRunFragVizGraphTest {

  private final Path wd = Path.of("wd");
  private final CmdBase report = new CmdPhilosopherReport(true, wd);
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
  private final CmdBase glycoReporter = new CmdGlycoReporter(true, wd);
  private final CmdBase writeSubMzml = new CmdWriteSubMzml(true, wd);
  private final CmdBase annotate = new CmdExportMatchedFragments(true, wd);
  private final CmdBase extendedAaResultsEdit = new CmdExtendedAAResultsEdit(true, wd);
  private final CmdBase project = new CmdFragViz(true, wd);
  /** The commands here that read or rewrite psm.tsv before the annotation, each a vertex of its own. */
  private final List<CmdBase> readers = List.of(ptmShepherd, oPair, glycoShepherd, mbgMatch,
      ionQuant, tmtIonQuant, tmtIonQuantIsobaric, tmt, glycoReporter, writeSubMzml);
  private Graph<CmdBase, DefEdge> graph;

  @Before
  public void setUp() {
    graph = new DirectedAcyclicGraph<>(DefEdge.class);
    // as declared in FragpipeRun, FragNovo first; the annotation's own edges are left to each test
    in(deNovo, report);
    in(abacus, report);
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
    in(glycoReporter, report, abacus, glycoShepherd, mbgMatch, oPair, ionQuant, tmt, tmtIonQuant,
        tmtIonQuantIsobaric);
    in(writeSubMzml, report);
    in(extendedAaResultsEdit, report, abacus, ionQuant, tmt, tmtIonQuant, tmtIonQuantIsobaric,
        glycoReporter, glycoShepherd, oPair, mbgMatch, ptmShepherd, annotate, writeSubMzml);
  }

  /**
   * The edges the annotation had before: the report and the tools that rewrite psm.tsv. Once the
   * FragNovo merge reorders the readers, the annotation lands between the two TMT IonQuant runs,
   * and the isobaric run reads its list-valued columns as channel intensities.
   */
  @Test
  public void withOnlyTheRewritersTheAnnotationCouldRunBeforeTheIsobaricIonQuant() {
    in(annotate, report, oPair, ptmShepherd, glycoShepherd, mbgMatch);
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    final List<CmdBase> order = order();
    assertTrue(order.toString(), order.indexOf(annotate) < order.indexOf(tmtIonQuantIsobaric));
  }

  @Test
  public void theAnnotationFollowsEveryToolThatReadsPsmTsv() {
    FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, annotate);
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    final List<CmdBase> order = order();
    for (CmdBase reader : readers) {
      assertTrue(reader + " in " + order, order.indexOf(reader) < order.indexOf(annotate));
    }
    assertTrue(order.toString(), order.indexOf(report) < order.indexOf(annotate));
    assertTrue(order.toString(), order.indexOf(merge) < order.indexOf(annotate));
    assertTrue(order.toString(), order.indexOf(annotate) < order.indexOf(extendedAaResultsEdit));
  }

  /** The search behind this ordering: O-Pair, then IonQuant MS1 and isobaric, then TMT-Integrator. */
  @Test
  public void theTmtQuantRunsAfterOPairAndBeforeTheAnnotation() {
    FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, annotate);
    FragpipeRun.addDeNovoMergeToGraph(graph, deNovo, merge);
    final List<CmdBase> order = order();
    for (CmdBase quant : List.of(tmtIonQuant, tmtIonQuantIsobaric, tmt)) {
      assertTrue(quant + " in " + order, order.indexOf(oPair) < order.indexOf(quant));
      assertTrue(quant + " in " + order, order.indexOf(mbgMatch) < order.indexOf(quant));
      assertTrue(quant + " in " + order, order.indexOf(quant) < order.indexOf(annotate));
    }
  }

  /** Each IonQuant instance gets its own edge, and no command that skips psm.tsv does. */
  @Test
  public void theAnnotationFollowsTheReportAndEveryReaderInstanceAndNothingElse() {
    FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, annotate);
    final Set<CmdBase> expected = new HashSet<>(readers);
    expected.add(report);
    assertEquals(expected, new HashSet<>(Graphs.predecessorListOf(graph, annotate)));
    assertEquals(List.of(extendedAaResultsEdit), Graphs.successorListOf(graph, annotate));
  }

  /** Were a reader ordered after the annotation, it would meet the appended columns: refused. */
  @Test
  public void aReaderAfterTheAnnotationIsRefused() {
    in(glycoReporter, annotate);
    assertThrows(IllegalArgumentException.class,
        () -> FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, annotate));
  }

  @Test
  public void declaringTheAnnotationEdgesTwiceAddsNothing() {
    FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, annotate);
    final int edges = graph.edgeSet().size();
    FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, annotate);
    assertEquals(edges, graph.edgeSet().size());
  }

  @Test
  public void theProjectPacksTheAnnotatedPsmTsv() {
    FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, annotate);
    FragpipeRun.addAfterEveryOther(graph, project);
    final List<CmdBase> order = order();
    assertTrue(order.toString(), order.indexOf(annotate) < order.indexOf(project));
    assertEquals(order.toString(), project, order.get(order.size() - 1));
  }

  @Test
  public void theProjectFollowsEveryOtherCommandDirectly() {
    FragpipeRun.addPsmTsvAnnotationToGraph(graph, report, annotate);
    final Set<CmdBase> others = new HashSet<>(graph.vertexSet());
    FragpipeRun.addAfterEveryOther(graph, project);
    assertEquals(others, new HashSet<>(Graphs.predecessorListOf(graph, project)));
    assertEquals(List.of(), Graphs.successorListOf(graph, project));

    final int edges = graph.edgeSet().size();
    FragpipeRun.addAfterEveryOther(graph, project);
    assertEquals("declaring it twice adds nothing", edges, graph.edgeSet().size());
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
