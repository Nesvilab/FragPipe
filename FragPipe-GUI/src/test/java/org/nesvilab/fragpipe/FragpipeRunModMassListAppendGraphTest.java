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
import org.nesvilab.fragpipe.cmd.CmdGlycoShepherd;
import org.nesvilab.fragpipe.cmd.CmdIonquant;
import org.nesvilab.fragpipe.cmd.CmdPhilosopherReport;
import org.nesvilab.fragpipe.cmd.CmdPtmshepherd;
import org.nesvilab.fragpipe.internal.DefEdge;

/**
 * The appends to IonQuant's modification mass list ({@link FragpipeRun#addModMassListAppendToGraph}): GlycoShepherd's
 * glycan masses, and the mass shifts PTM-Shepherd writes into Assigned Modifications when it prepares psm.tsv for
 * IonQuant. Each runs after the tool that writes its masses and before every IonQuant (label-free, and the MS1 and
 * isobaric runs for TMT), which fail on an assigned mass their --modlist lacks. Nothing is executed.
 */
public class FragpipeRunModMassListAppendGraphTest {

  private final Path wd = Path.of("wd");
  private final CmdBase report = new CmdPhilosopherReport(true, wd);
  private final CmdBase ptmShepherd = new CmdPtmshepherd(true, wd);
  private final CmdBase glycoShepherd = new CmdGlycoShepherd(true, wd);
  private final CmdBase glycoAppend = new CmdAppendFile(true, wd);
  private final CmdBase ptmShepherdAppend = new CmdAppendFile(true, wd);
  private final CmdBase ionQuant = new CmdIonquant(true, wd);
  private final CmdBase tmtIonQuant = new CmdIonquant(true, wd);
  private final CmdBase tmtIonQuantIsobaric = new CmdIonquant(true, wd);
  private Graph<CmdBase, DefEdge> graph;

  @Before
  public void setUp() {
    graph = new DirectedAcyclicGraph<>(DefEdge.class);
    in(ptmShepherd, report);
    in(glycoShepherd, report);
    in(ionQuant, report, ptmShepherd, glycoShepherd);
    in(tmtIonQuant, report, ptmShepherd, glycoShepherd);
    in(tmtIonQuantIsobaric, report, ptmShepherd, glycoShepherd, ionQuant);
  }

  @Test
  public void eachAppendFollowsItsToolAndPrecedesEveryIonQuantAndNothingElse() {
    appendBoth();
    assertEquals(List.of(ptmShepherd), Graphs.predecessorListOf(graph, ptmShepherdAppend));
    assertEquals(List.of(glycoShepherd), Graphs.predecessorListOf(graph, glycoAppend));
    final Set<CmdBase> ionQuants = Set.of(ionQuant, tmtIonQuant, tmtIonQuantIsobaric);
    assertEquals(ionQuants, Set.copyOf(Graphs.successorListOf(graph, ptmShepherdAppend)));
    assertEquals(ionQuants, Set.copyOf(Graphs.successorListOf(graph, glycoAppend)));
  }

  @Test
  public void ptmShepherdsMassShiftsAreInTheListBeforeAnyIonQuantRuns() {
    appendBoth();
    final List<CmdBase> order = Seq.seq(new TopologicalOrderIterator<>(graph)).toList();
    assertTrue(order.toString(), order.indexOf(ptmShepherd) < order.indexOf(ptmShepherdAppend));
    for (CmdBase quant : List.of(ionQuant, tmtIonQuant, tmtIonQuantIsobaric)) {
      assertTrue(quant + " in " + order, order.indexOf(ptmShepherdAppend) < order.indexOf(quant));
    }
  }

  /** An IonQuant ordered before PTM-Shepherd could not read the masses it writes: refused. */
  @Test
  public void anIonQuantBeforeTheToolThatWritesTheMassesIsRefused() {
    graph = new DirectedAcyclicGraph<>(DefEdge.class);
    in(ptmShepherd, ionQuant);
    assertThrows(IllegalArgumentException.class,
        () -> FragpipeRun.addModMassListAppendToGraph(graph, ptmShepherdAppend, ptmShepherd, ionQuant));
  }

  @Test
  public void declaringTheEdgesTwiceAddsNothing() {
    appendBoth();
    final int edges = graph.edgeSet().size();
    appendBoth();
    assertEquals(edges, graph.edgeSet().size());
  }

  /** As FragpipeRun declares them. */
  private void appendBoth() {
    FragpipeRun.addModMassListAppendToGraph(graph, glycoAppend, glycoShepherd, ionQuant, tmtIonQuant, tmtIonQuantIsobaric);
    FragpipeRun.addModMassListAppendToGraph(graph, ptmShepherdAppend, ptmShepherd, ionQuant, tmtIonQuant,
        tmtIonQuantIsobaric);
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
