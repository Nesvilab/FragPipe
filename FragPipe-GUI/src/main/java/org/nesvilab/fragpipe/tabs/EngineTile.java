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

package org.nesvilab.fragpipe.tabs;

import java.awt.Color;
import java.awt.Font;
import java.util.Objects;
import javax.swing.JLabel;
import javax.swing.JPanel;
import net.miginfocom.layout.AC;
import net.miginfocom.layout.CC;
import net.miginfocom.layout.LC;
import net.miginfocom.swing.MigLayout;
import org.nesvilab.fragpipe.Fragpipe;
import org.nesvilab.fragpipe.tabs.EngineState.Kind;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.WrappingLabel;

/**
 * One engine's tile on the Config tab: the icon of how it stands ({@link StatusIcon}), its name, a link to its docs that
 * shows as one under the mouse ({@link LinkLabel#quiet}), and beside the name its version or what is wrong
 * ({@link #status}, named {@code fragpipe-config.<key>.version-info}); under them the line of a commercial license, and
 * what it does. The tooltip of all but the name holds the binary, the license's terms and the full error
 * ({@link EngineState#tooltip}); the name's is the address of the docs. It shows an {@link EngineState} ({@link #show}).
 */
final class EngineTile extends JPanel {

  /** The most the wrapping lines of a tile ask for before they are laid out, before scaling. */
  private static final int ASK = 320;

  final ConfigEngine engine;
  private final JLabel icon;
  private final LinkLabel name;
  private final WrappingLabel status;
  private final WrappingLabel licenseLine;
  private final WrappingLabel description;
  private EngineState state;

  EngineTile(ConfigEngine engine) {
    super(new MigLayout(new LC().insets("8 12 8 12").fillX().hideMode(3).gridGap("8", "2"),
        new AC().gap("8").grow().fill(), new AC()));
    this.engine = Objects.requireNonNull(engine, "engine");
    setOpaque(true);
    setBackground(new Color(ConfigSection.cardBackground().getRGB()));

    icon = new JLabel();
    name = LinkLabel.quiet(engine.displayName, engine.url);
    final Font f = name.getFont();
    name.setFont(f.deriveFont(Font.BOLD, f.getSize2D() + 2));
    status = new WrappingLabel("", ASK);
    Fragpipe.renameNoCache(status, engine.versionInfoName());
    licenseLine = new WrappingLabel("", ASK);
    licenseLine.setForeground(FragPipeTheme.secondaryForeground(Color.GRAY));
    description = new WrappingLabel(html(engine.description), ASK);

    // the name and its status on one line, the status wrapping under itself when the tile is narrow: both at the top,
    // the status lowered so that its first line stands on the name's baseline (a label of wrapped text has none)
    final JPanel title = new JPanel(new MigLayout(new LC().insets("0").fillX().gridGap("8", "0"),
        new AC().gap("8").fill().grow(), new AC().align("top")));
    title.setOpaque(false);
    title.add(name);
    final int lower = name.getFontMetrics(name.getFont()).getAscent()
        - status.getFontMetrics(status.getFont()).getAscent();
    title.add(status, new CC().growX().width("0:pref:").gapTop(Math.max(0, lower) + "px"));

    add(icon, new CC().cell(0, 0).alignY("top").gapTop(iconGapTop() + "px"));
    add(title, new CC().cell(1, 0).growX().width("0:pref:"));
    add(licenseLine, new CC().cell(1, 1).growX().width("0:pref:"));
    add(description, new CC().cell(1, 2).growX().width("0:pref:"));

    show(EngineState.checking(engine.displayName));
  }

  /** Shows {@code s}: the icon, the status in its color, the license line, the tooltip of all but the name. */
  void show(EngineState s) {
    final boolean wasShown = licenseLine.isVisible();
    final String before = status.getText();
    state = s;
    icon.setIcon(new StatusIcon(s.kind));
    status.setText(html(s.status));
    status.setForeground(statusColor(s.kind));
    licenseLine.setText(s.licenseLine == null ? "" : html(s.licenseLine));
    licenseLine.setVisible(s.licenseLine != null);
    final String tip = s.tooltip.isEmpty() ? null : SwingUtils.makeHtml(escape(s.tooltip));
    for (JLabel c : new JLabel[] {icon, status, licenseLine, description}) {
      c.setToolTipText(tip);
    }
    setToolTipText(tip);
    if (wasShown != licenseLine.isVisible() || !before.equals(status.getText())) {
      FormLayouts.relayout(status);
    }
  }

  /** What the tile shows. */
  EngineState state() {
    return state;
  }

  /** The status beside the name, as the tile shows it, without its markup. */
  String statusText() {
    return state.status;
  }

  JLabel statusLabel() {
    return status;
  }

  JLabel licenseLabel() {
    return licenseLine;
  }

  JLabel descriptionLabel() {
    return description;
  }

  /** The name, the link to the engine's docs. */
  LinkLabel link() {
    return name;
  }

  /** The color of the status beside the name: the secondary text color for a version, else the color of the state. */
  static Color statusColor(Kind kind) {
    if (kind == Kind.OK) {
      return FragPipeTheme.secondaryForeground(Color.DARK_GRAY);
    }
    return StatusIcon.color(kind);
  }

  /** Room above the icon, so that its middle is on the middle of the name's first line. */
  private int iconGapTop() {
    final int line = name.getFontMetrics(name.getFont()).getHeight();
    return Math.max(0, (line - new StatusIcon(Kind.OK).getIconHeight()) / 2);
  }

  private static String html(String text) {
    return "<html>" + escape(text) + "</html>";
  }

  private static String escape(String s) {
    return s.replace("&", "&amp;").replace("<", "&lt;").replace(">", "&gt;");
  }

  @Override
  public void updateUI() {
    super.updateUI();
    if (licenseLine != null) {
      licenseLine.setForeground(FragPipeTheme.secondaryForeground(Color.GRAY));
      status.setForeground(statusColor(state.kind));
      setBackground(new Color(ConfigSection.cardBackground().getRGB()));
    }
  }
}
