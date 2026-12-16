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

package org.nesvilab.fragpipe.dialogs;

import com.formdev.flatlaf.FlatClientProperties;
import java.awt.BasicStroke;
import java.awt.Color;
import java.awt.Component;
import java.awt.Container;
import java.awt.Graphics;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.Window;
import java.awt.event.KeyEvent;
import java.awt.geom.Line2D;
import java.awt.geom.Path2D;
import javax.swing.Icon;
import javax.swing.JButton;
import javax.swing.JComponent;
import javax.swing.JDialog;
import javax.swing.JEditorPane;
import javax.swing.JLabel;
import javax.swing.JScrollPane;
import javax.swing.KeyStroke;
import javax.swing.SwingUtilities;
import javax.swing.UIManager;
import org.nesvilab.fragpipe.cmd.ToolingUtils;
import org.nesvilab.fragpipe.theme.FragPipeTheme;
import org.nesvilab.fragpipe.tools.glyco.GlycanDefinitionsCheck.Severity;
import org.nesvilab.utils.SwingUtils;
import org.nesvilab.utils.swing.Dialogs;
import org.nesvilab.utils.swing.FormLayouts;
import org.nesvilab.utils.swing.GroupHeader;
import org.nesvilab.utils.swing.Note;
import org.nesvilab.utils.swing.WorkArea;
import org.nesvilab.utils.swing.WrappingLabel;

/**
 * Shared pieces of the mass offset, glycan definition and glycan database dialogs: help buttons and the help window,
 * secondary text and headings, and the colors and icons that mark errors, warnings, and notes.
 */
public final class GlycanEditorUi {

    public static final Color ERROR_COLOR = new Color(0xC62828);
    public static final Color WARNING_COLOR = new Color(0xE69100);
    public static final Color INFO_COLOR = new Color(0x1E6FD9);
    /** Cell backgrounds for cells with an error or warning */
    public static final Color ERROR_BACKGROUND = new Color(0xFDE3E3);
    public static final Color WARNING_BACKGROUND = new Color(0xFFF3D1);
    public static final Color HINT_COLOR = new Color(0x6B6B6B);
    /** The width of a help window's text, in characters (digits): its tables of examples fit without scrolling. */
    static final int HELP_CHARS = 104;
    /** The most lines a help window's text shows before it scrolls, on a screen with the room. */
    static final int HELP_LINES = 32;
    /**
     * The width, in px, a {@link #hint} asks for before it is laid out, as before the dialogs were converted, so that
     * the MSFragger tab's mass offsets lines lay out as they did: in their growing cells they wrap at the width of the
     * cell all the same.
     */
    private static final int HINT_WIDTH = 640;

    private GlycanEditorUi() {
    }

    public static Color color(Severity severity) {
        switch (severity) {
            case ERROR:
                return ERROR_COLOR;
            case WARNING:
                return WARNING_COLOR;
            default:
                return INFO_COLOR;
        }
    }

    public static Icon icon(Severity severity) {
        return new SeverityIcon(severity, 14);
    }

    /** A round "?" button that shows the given help text */
    public static JButton helpButton(String tooltip, String helpTitle, String helpHtml) {
        JButton b = new JButton();
        b.putClientProperty(FlatClientProperties.BUTTON_TYPE, FlatClientProperties.BUTTON_TYPE_HELP);
        b.setToolTipText(tooltip);
        b.addActionListener(e -> showHelp(b, helpTitle, helpHtml));
        return b;
    }

    /** A non-modal, resizable window with scrolling HTML help text */
    public static void showHelp(Component parent, String title, String html) {
        Window owner = parent == null ? null : SwingUtilities.getWindowAncestor(parent);
        JDialog d = createHelp(owner, title, html);
        // the text, which Dialogs.content adds first
        JScrollPane scroll = (JScrollPane) ((Container) d.getContentPane()).getComponent(0);
        d.setLocationRelativeTo(owner);
        d.setVisible(true);
        SwingUtilities.invokeLater(() -> scroll.getVerticalScrollBar().setValue(0));
    }

    /**
     * The window {@link #showHelp} shows, packed and not shown: {@code html} in a scroll pane {@value #HELP_CHARS}
     * characters wide and at most {@value #HELP_LINES} lines tall, capped to the work area of the screen it opens on,
     * then the Close button at the right. It can be resized, the text taking the room, and not made smaller than it
     * packs to.
     */
    static JDialog createHelp(Window owner, String title, String html) {
        JDialog d = new JDialog(owner, title);
        d.setIconImages(ToolingUtils.loadIcon());
        // the theme's editor background, white, as before; a plain color, which FlatLaf paints behind a read-only text
        // too (a UIResource color there gives way to the theme's inactive background)
        final Color background = UIManager.getColor("EditorPane.background");
        JEditorPane text = SwingUtils.createClickableHtml(html, true, false,
                background == null ? Color.WHITE : new Color(background.getRGB()));
        JScrollPane scroll = WorkArea.capScroll(Dialogs.scrollText(text, HELP_CHARS, HELP_LINES));
        JButton close = new JButton("Close");
        close.addActionListener(e -> d.dispose());
        d.setContentPane(Dialogs.resizable(Dialogs.content(scroll, close)));
        d.getRootPane().registerKeyboardAction(e -> d.dispose(), KeyStroke.getKeyStroke(KeyEvent.VK_ESCAPE, 0),
                JComponent.WHEN_IN_FOCUSED_WINDOW);
        d.getRootPane().setDefaultButton(close);
        d.pack();
        return d;
    }

    /**
     * Secondary text on the MSFragger tab (its mass offsets warnings, and the summary of {@code MassOffsetsField}): in
     * the theme's secondary text color, at the size of the text around it, wrapped at the width its cell gives it, and
     * before it is laid out at {@value #HINT_WIDTH} px at the most. Give it a growing cell with no minimum width
     * (MigLayout: {@code growx, wmin 0}). No dialog uses it: a dialog has {@link #status} for text that changes as the
     * user works, and {@link Note}s for explanations that do not (GUI-LAYOUT.md, R4).
     */
    public static JLabel hint(String html) {
        return secondary(new WrappingLabel(SwingUtils.makeHtml(html), HINT_WIDTH));
    }

    /**
     * Secondary text in a converted dialog that changes as the user works, such as a status line, a preview, or the
     * problems with a field: as {@link #hint}, but wrapped at the width of a message ({@link Dialogs#MESSAGE_CHARS})
     * before it is laid out, so that a long text never makes the window wide. Laid out in a growing cell, it wraps at
     * the cell's width. After a {@code setText} that can change its height, call {@link FormLayouts#relayout}.
     */
    static JLabel status(String html) {
        final int width = Dialogs.width(new JLabel(), Dialogs.MESSAGE_CHARS);
        return secondary(new WrappingLabel(SwingUtils.makeHtml(html), width));
    }

    /** {@code l} in the theme's secondary text color. */
    private static JLabel secondary(JLabel l) {
        l.setForeground(FragPipeTheme.secondaryForeground(HINT_COLOR));
        return l;
    }

    /**
     * A heading in the font and color of a group's title ({@link GroupHeader#titleLabel}), without the rule. No dialog
     * uses it since every dialog was converted: a dialog has none over its only section (R2), and its sections are
     * {@link GroupHeader}s.
     */
    public static JLabel heading(String text) {
        return GroupHeader.titleLabel(text);
    }

    /** Filled circle (error, note) or triangle (warning) with a white glyph */
    static final class SeverityIcon implements Icon {
        private final Severity severity;
        private final int size;

        SeverityIcon(Severity severity, int size) {
            this.severity = severity;
            this.size = size;
        }

        @Override
        public void paintIcon(Component c, Graphics g, int x, int y) {
            Graphics2D g2 = (Graphics2D) g.create();
            g2.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);
            g2.translate(x, y);
            float s = size;
            g2.setColor(color(severity));
            if (severity == Severity.WARNING) {
                Path2D triangle = new Path2D.Float();
                triangle.moveTo(s / 2, 0.5f);
                triangle.lineTo(s - 0.5f, s - 1f);
                triangle.lineTo(0.5f, s - 1f);
                triangle.closePath();
                g2.fill(triangle);
            } else {
                g2.fillOval(0, 0, size - 1, size - 1);
            }
            g2.setColor(Color.WHITE);
            g2.setStroke(new BasicStroke(Math.max(1.5f, s / 8), BasicStroke.CAP_ROUND, BasicStroke.JOIN_ROUND));
            float m = s / 2 - 0.5f;
            switch (severity) {
                case ERROR:
                    float d = s * 0.22f;
                    g2.draw(new Line2D.Float(m - d, m - d, m + d, m + d));
                    g2.draw(new Line2D.Float(m - d, m + d, m + d, m - d));
                    break;
                case WARNING:
                    g2.draw(new Line2D.Float(s / 2, s * 0.36f, s / 2, s * 0.6f));
                    g2.draw(new Line2D.Float(s / 2, s * 0.77f, s / 2, s * 0.77f));
                    break;
                default:
                    g2.draw(new Line2D.Float(m, s * 0.45f, m, s * 0.72f));
                    g2.draw(new Line2D.Float(m, s * 0.27f, m, s * 0.27f));
            }
            g2.dispose();
        }

        @Override
        public int getIconWidth() {
            return size;
        }

        @Override
        public int getIconHeight() {
            return size;
        }
    }
}
