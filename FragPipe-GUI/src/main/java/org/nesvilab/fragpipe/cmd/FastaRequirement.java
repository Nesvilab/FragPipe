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

package org.nesvilab.fragpipe.cmd;

import java.nio.file.Path;
import java.util.Collection;
import java.util.Set;
import org.nesvilab.fragpipe.messages.NoteConfigDatabase;
import org.nesvilab.utils.PathUtils;
import org.nesvilab.utils.StringUtils;

/**
 * Decides whether a run needs a FASTA file. Every enabled command needs one except those in
 * {@link #FASTA_FREE}. A command missing from that set is assumed to need it, so a newly added tool
 * never starts without a FASTA it reads.
 */
public final class FastaRequirement {

  /**
   * Commands that never read the FASTA. CmdDeNovo only augments one, and only when it is given.
   * CmdDiaTracer only converts spectra; whatever searches its output needs the FASTA itself.
   */
  private static final Set<Class<? extends CmdBase>> FASTA_FREE =
      Set.of(CmdStart.class, CmdCheckCentroid.class, CmdDeNovo.class, CmdDiaTracer.class);

  private FastaRequirement() {}

  /**
   * The FASTA file the Database tab validated, or null when there is none: the box is empty, holds
   * something that is not a readable FASTA (a fresh install puts the databases folder there), or
   * the file has been deleted since.
   */
  public static String usableFastaPath(NoteConfigDatabase configDb) {
    if (configDb == null || configDb.path == null || StringUtils.isBlank(configDb.path.toString())) {
      return null;
    }
    Path existing = PathUtils.existing(configDb.path.toString());
    return existing == null ? null : existing.toString();
  }

  /** True when any command set to run needs a FASTA file. */
  public static boolean isRequired(Collection<? extends CmdBase> commands) {
    return commands.stream()
        .filter(CmdBase::isRun)
        .anyMatch(cmd -> !FASTA_FREE.contains(cmd.getClass()));
  }
}
