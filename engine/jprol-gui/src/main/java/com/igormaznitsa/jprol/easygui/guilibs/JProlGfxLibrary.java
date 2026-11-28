/*
 * Copyright 2014 Igor Maznitsa (http://www.igormaznitsa.com).
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package com.igormaznitsa.jprol.easygui.guilibs;

import static com.igormaznitsa.jprol.data.TermType.ATOM;
import static com.igormaznitsa.jprol.data.TermType.STRUCT;
import static com.igormaznitsa.jprol.data.TermType.VAR;
import static java.util.Objects.requireNonNull;

import com.igormaznitsa.jprol.annotations.JProlPredicate;
import com.igormaznitsa.jprol.data.Term;
import com.igormaznitsa.jprol.data.TermStruct;
import com.igormaznitsa.jprol.data.Terms;
import com.igormaznitsa.jprol.easygui.MainFrame;
import com.igormaznitsa.jprol.easygui.UiUtils;
import com.igormaznitsa.jprol.exceptions.ProlDomainErrorException;
import com.igormaznitsa.jprol.exceptions.ProlException;
import com.igormaznitsa.jprol.exceptions.ProlExistenceErrorException;
import com.igormaznitsa.jprol.exceptions.ProlInstantiationErrorException;
import com.igormaznitsa.jprol.exceptions.ProlPermissionErrorException;
import com.igormaznitsa.jprol.libs.AbstractJProlLibrary;
import com.igormaznitsa.jprol.logic.JProlChoicePoint;
import com.igormaznitsa.jprol.logic.JProlContext;
import java.awt.BorderLayout;
import java.awt.Color;
import java.awt.Component;
import java.awt.Graphics;
import java.awt.Toolkit;
import java.awt.datatransfer.Clipboard;
import java.awt.datatransfer.DataFlavor;
import java.awt.datatransfer.Transferable;
import java.awt.datatransfer.UnsupportedFlavorException;
import java.awt.event.ActionEvent;
import java.awt.event.ActionListener;
import java.awt.event.MouseEvent;
import java.awt.event.MouseListener;
import java.awt.event.MouseMotionListener;
import java.awt.event.MouseWheelEvent;
import java.awt.event.MouseWheelListener;
import java.awt.event.WindowEvent;
import java.awt.event.WindowListener;
import java.awt.image.BufferedImage;
import java.io.File;
import java.io.FileOutputStream;
import java.io.IOException;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Modifier;
import java.nio.file.Files;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.Semaphore;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;
import java.util.logging.Level;
import java.util.logging.Logger;
import javax.imageio.ImageIO;
import javax.sound.sampled.AudioFormat;
import javax.sound.sampled.AudioSystem;
import javax.sound.sampled.SourceDataLine;
import javax.swing.ImageIcon;
import javax.swing.JFileChooser;
import javax.swing.JFrame;
import javax.swing.JLabel;
import javax.swing.JMenu;
import javax.swing.JMenuBar;
import javax.swing.JMenuItem;
import javax.swing.JOptionPane;
import javax.swing.JPanel;
import javax.swing.SwingUtilities;
import javax.swing.Timer;
import javax.swing.filechooser.FileFilter;

/**
 * Built-ins that draw on the pad window and play sound.
 */
public final class JProlGfxLibrary extends AbstractJProlLibrary
    implements WindowListener, ActionListener, MouseListener, MouseMotionListener,
    MouseWheelListener {

  private static final Set<String> allowedMouseActions =
      Set.of("clicked", "pressed", "released", "entered", "exited", "wheel", "moved", "dragged");
  private static final Logger LOGGER = Logger.getLogger(JProlGfxLibrary.class.getName());
  private final Map<String, JProlAction> registeredActions =
      new ConcurrentHashMap<>();
  private final Map<String, List<JProlMouseAction>> registeredMouseActions =
      new ConcurrentHashMap<>();
  private final Map<String, TimerActionRecord> registeredTimerActions =
      new ConcurrentHashMap<>();
  private final AtomicReference<JFrame> graphicFrame = new AtomicReference<>();
  private final AtomicReference<JLabel> label = new AtomicReference<>();
  private final JMenu boundActionsMenu = new JMenu("Actions");
  private final JMenuBar menuBar = new JMenuBar();
  private final Map<String, BufferedImage> imageSpriteMap = new ConcurrentHashMap<>();
  private final Map<String, SoundClip> soundClipMap = new ConcurrentHashMap<>();
  private final AtomicReference<Color> penColor = new AtomicReference<>();
  private final AtomicReference<Color> brushColor = new AtomicReference<>();
  private final AtomicReference<SourceDataLine> soundDataLine = new AtomicReference<>();
  private final Semaphore soundAccessLocker = new Semaphore(1);
  private final Semaphore gfxBufferAccessLocker = new Semaphore(1);
  private final AtomicBoolean repaintQueued = new AtomicBoolean();
  private final AtomicInteger publishedFrame = new AtomicInteger();
  private File lastSavedImage = null;
  private BufferedImage bufferedImage;
  private Graphics bufferGraphics;
  private final AtomicInteger lastPlotPointX = new AtomicInteger();
  private final AtomicInteger lastPlotPointY = new AtomicInteger();

  /**
   * Creates a new JProlGfxLibrary.
   */
  public JProlGfxLibrary() {
    super("ProlGfxLib");

    this.penColor.set(Color.green);
    this.brushColor.set(Color.black);

    try {
      SwingUtilities.invokeAndWait(() -> {
        final JLabel theLabel = new JLabel() {
          @Override
          protected void paintComponent(final Graphics g) {
            final BufferedImage image = bufferedImage;
            if (image != null) {
              g.drawImage(image, 0, 0, null);
            }
          }
        };
        theLabel.setDoubleBuffered(false);

        theLabel.addMouseListener(this);
        theLabel.addMouseMotionListener(this);
        theLabel.addMouseWheelListener(this);

        this.label.set(theLabel);

        final JFrame frame = new JFrame("JProl Graphics");
        frame.setDefaultCloseOperation(JFrame.DO_NOTHING_ON_CLOSE);
        frame.setResizable(false);
        frame.addWindowListener(this);

        final JPanel rootPanel = new JPanel(new BorderLayout(0, 0));
        rootPanel.add(theLabel, BorderLayout.CENTER);

        final JMenu saveMenu = new JMenu("Save");

        final JMenuItem menuItemSaveImage = new JMenuItem("To Disk", UiUtils.loadIcon("disk"));
        menuItemSaveImage.setActionCommand("DISK");
        menuItemSaveImage.addActionListener(this);

        final JMenuItem menuItemCopyToClipboard =
            new JMenuItem("To Clipboard", UiUtils.loadIcon("page_copy"));
        menuItemCopyToClipboard.addActionListener(this);
        menuItemCopyToClipboard.setActionCommand("CLIPBOARD");

        menuItemSaveImage.setToolTipText("Save graphics in PNG file");
        menuItemCopyToClipboard.setToolTipText(
            "Save current screenshot from the graphics window into system clipboard");

        saveMenu.add(menuItemSaveImage);
        saveMenu.add(menuItemCopyToClipboard);

        this.menuBar.add(saveMenu);
        frame.setJMenuBar(this.menuBar);

        frame.setContentPane(rootPanel);

        this.lastPlotPointX.set(0);
        this.lastPlotPointY.set(0);

        changeResolution(128, 128);

        frame.setAlwaysOnTop(true);
        frame.setVisible(false);

        frame.setIconImage(UiUtils.loadIcon("appico").getImage());

        frame.pack();

        final JFrame mainFrame = MainFrame.MAIN_FRAME_INSTANCE.get();
        if (mainFrame != null) {
          frame.setLocationRelativeTo(mainFrame);
        }

        this.graphicFrame.set(frame);
      });
    } catch (InterruptedException ex) {
      Thread.currentThread().interrupt();
    } catch (InvocationTargetException ex) {
      throw new RuntimeException(ex);
    }
  }

  /**
   * Inside function to convert a string representation of a color (as an
   * example 'red' or '#FF0000') into its Color object representation
   *
   * @param text the text to be decoded, must not be null
   * @return the Color object or null if it is impossible to decode the text
   * value
   */
  private static Color textToColor(String text) {
    if (text.isEmpty()) {
      return null;
    }
    try {
      final Field field = Color.class.getField(text);
      if (field.getType() == Color.class && Modifier.isStatic(field.getModifiers())) {
        return (Color) field.get(null);
      }
    } catch (NoSuchFieldException ex) {
      // do nothing
    } catch (Exception ex) {
      LOGGER.log(Level.WARNING, "textToColor(" + text + ")", ex);
      return null;
    }

    if (text.charAt(0) == '#') {
      text = text.substring(1);
      try {
        return new Color(Integer.parseInt(text, 16) & 0xFF000000);
      } catch (NumberFormatException ex) {
        // ignore
      }
    }
    return null;
  }

  private static Color getColorForName(final String color) {
    final Color result;
    if (color.charAt(0) == '#') {
      final int hex = Integer.parseInt(color.substring(1), 16);
      result = new Color(hex);
    } else {
      result = textToColor(color);
      if (result == null) {
        throw new IllegalArgumentException("Wrong color name '" + color + '\'');
      }
    }
    return result;
  }

  /**
   * Inside function to convert a Java Color into its Term representation
   *
   * @param color a Color object to be converted, must not be null
   * @return a Term which represents the color from the argument, the RGB
   * color as #RRGGBB
   */
  private static Term getColorAsTerm(final Color color) {
    final String colorHex = Integer.toHexString(color.getRGB() & 0xFFFFFF).toUpperCase();
    final int len = colorHex.length();

    final StringBuilder buffer = new StringBuilder(7);
    buffer.append('#');

    if (len < 6) {
      buffer.append("00000".substring(len - 1));
    }
    buffer.append(colorHex);

    return Terms.newAtom(buffer.toString());
  }

  /**
   * Make a short sound. It depends on the OS ({@code beep/0}).
   *
   * @param goal      choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "beep/0", reference = "Make a short sound. It depends on the OS.")
  public static void predicateBEEP(final JProlChoicePoint goal, final TermStruct predicate) {
    Toolkit.getDefaultToolkit().beep();
  }

  private static String decodeMouseButton(final MouseEvent event) {
    if (SwingUtilities.isLeftMouseButton(event)) {
      return "left";
    } else if (SwingUtilities.isRightMouseButton(event)) {
      return "right";
    } else if (SwingUtilities.isMiddleMouseButton(event)) {
      return "middle";
    } else {
      return "none";
    }
  }

  private void doMouseAction(
      final int x,
      final int y,
      final String button,
      final int clicks,
      final String actionId
  ) {
    final List<JProlMouseAction> actions = this.registeredMouseActions.get(actionId);
    if (actions != null) {
      actions.forEach(action -> action.execute(x, y, button, clicks, actionId));
    }
  }

  @Override
  public void mouseClicked(final MouseEvent e) {
    this.doMouseAction(e.getX(), e.getY(), decodeMouseButton(e), e.getClickCount(), "clicked");
  }

  @Override
  public void mousePressed(MouseEvent e) {
    this.doMouseAction(e.getX(), e.getY(), decodeMouseButton(e), e.getClickCount(), "pressed");
  }

  @Override
  public void mouseReleased(MouseEvent e) {
    this.doMouseAction(e.getX(), e.getY(), decodeMouseButton(e), e.getClickCount(), "released");
  }

  @Override
  public void mouseEntered(MouseEvent e) {
    this.doMouseAction(e.getX(), e.getY(), decodeMouseButton(e), e.getClickCount(), "entered");
  }

  @Override
  public void mouseExited(MouseEvent e) {
    this.doMouseAction(e.getX(), e.getY(), decodeMouseButton(e), e.getClickCount(), "exited");
  }

  @Override
  public void mouseDragged(MouseEvent e) {
    this.doMouseAction(e.getX(), e.getY(), decodeMouseButton(e), e.getClickCount(), "dragged");
  }

  @Override
  public void mouseMoved(MouseEvent e) {
    this.doMouseAction(e.getX(), e.getY(), decodeMouseButton(e), e.getClickCount(), "moved");
  }

  @Override
  public void mouseWheelMoved(MouseWheelEvent e) {
    this.doMouseAction(e.getX(), e.getY(), decodeMouseButton(e), e.getWheelRotation(), "wheel");
  }

  private void saveImageAsFile(final BufferedImage image) {
    final JFileChooser fileChooser = new JFileChooser(this.lastSavedImage);
    fileChooser.setFileSelectionMode(JFileChooser.FILES_ONLY);
    fileChooser.setFileFilter(new FileFilter() {

      @Override
      public boolean accept(final File f) {
        if (f == null) {
          return false;
        }
        return f.isDirectory() || f.getName().toLowerCase().endsWith(".png");
      }

      @Override
      public String getDescription() {
        return "PNG file (*.png)";
      }
    });

    final JFrame frame = this.graphicFrame.get();
    if (frame != null) {
      if (fileChooser.showSaveDialog(frame) == JFileChooser.APPROVE_OPTION) {
        File selectedFile = fileChooser.getSelectedFile();
        if (selectedFile != null) {
          this.lastSavedImage = selectedFile;
          try {
            if (!selectedFile.getName().toLowerCase().endsWith(".png")) {
              selectedFile =
                  new File(selectedFile.getParentFile(), selectedFile.getName() + ".png");
            }

            if (!ImageIO.write(image, "png", selectedFile)) {
              throw new IOException("Can't find the png encoder");
            }
          } catch (Exception ex) {
            LOGGER.log(Level.WARNING, "Can't save an image file", ex);
            JOptionPane.showMessageDialog(frame,
                "Can't save the image as a file [" + ex.getMessage() + ']', "Error",
                JOptionPane.ERROR_MESSAGE);
          }
        }
      }
    }
  }

  @Override
  public void actionPerformed(final ActionEvent e) {
    if (e == null) {
      return;
    }

    // make snapshot of current buffer
    BufferedImage bufferCopy;
    if (bufferedImage == null) {
      return;
    }
    final int imageWidth = bufferedImage.getWidth();
    final int imageHeight = bufferedImage.getHeight();

    if (imageWidth <= 0 || imageHeight <= 0) {
      return;
    }

    bufferCopy = new BufferedImage(imageWidth, imageHeight, BufferedImage.TYPE_INT_RGB);
    bufferCopy.getGraphics().drawImage(bufferedImage, 0, 0, null);

    final String command = e.getActionCommand();
    if ("DISK".equals(command)) {
      saveImageAsFile(bufferCopy);
    } else if ("CLIPBOARD".equals(command)) {
      final Clipboard clipboard = Toolkit.getDefaultToolkit().getSystemClipboard();

      if (clipboard != null) {
        try {
          clipboard.setContents(new ImageToClipboard(bufferCopy), null);
        } catch (IllegalStateException ex) {
          final JFrame frame = this.graphicFrame.get();
          if (frame != null) {
            JOptionPane.showMessageDialog(frame, "Clipboard is unavailable", "Error",
                JOptionPane.ERROR_MESSAGE);
          }
        }
      }
    }
  }

  /**
   * Draw a point in the coordinates (X,Y) with the current pen color ({@code dot/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "dot/2", validate = {
      "+number,+number"}, reference = "Draw a point in the coordinates (X,Y) with the current pen color.")
  public void predicateDOT2(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term termArgX = predicate.getArgumentAt(0).tryGround();
    final Term termArgY = predicate.getArgumentAt(1).tryGround();

    this.drawPoint(termArgX.toNumber().intValue(), termArgY.toNumber().intValue());
  }

  /**
   * Remove all actions from the action menu ({@code bindaction/0}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "bindaction/0", reference = "Remove all actions from the action menu")
  public void predicateBINDACTION0(final JProlChoicePoint goal, final TermStruct predicate) {
    this.registeredActions.clear();
    this.safeSwingCall(() -> {
      boundActionsMenu.removeAll();
      menuBar.remove(boundActionsMenu);
      menuBar.invalidate();
      menuBar.repaint();
    });
  }

  private void stopAllTimersAndRemoveThem() {
    try {
      this.registeredTimerActions.values().forEach(r -> r.timer.stop());
      this.registeredTimerActions.clear();
    } catch (Throwable ex) {
      ex.printStackTrace();
    }
  }

  /**
   * Remove all registered timers ({@code bindtimer/0}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "bindtimer/0", reference = "Remove all registered timers")
  public void predicateBINDTIMER0(final JProlChoicePoint goal, final TermStruct predicate) {
    safeSwingCall(this::stopAllTimersAndRemoveThem);
  }

  /**
   * Remove registered timer ({@code bindtimer/1}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "bindtimer/1", validate = {
      "+term"}, reference = "Remove registered timer")
  public void predicateBINDTIMER1(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term timerId = predicate.getArgumentAt(0).tryGround();
    final String timerName = timerId.forWrite();
    final TimerActionRecord record = this.registeredTimerActions.remove(timerName);
    if (record != null) {
      safeSwingCall(record.timer::stop);
    }
  }

  /**
   * Bind a goal to a timer (timerId, delay, action) which can be selected by user ({@code
   * bindtimer/3}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "bindtimer/3", validate = {
      "+atom,+integer,+callable"}, reference = "Bind a goal to a timer (timerId, delay, action) which can be selected by user.")
  public void predicateBINDTIMER3(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term timerId = predicate.getArgumentAt(0).tryGround();
    final Term delay = predicate.getArgumentAt(1).tryGround();
    final Term action = predicate.getArgumentAt(2).tryGround();

    final String timerName = timerId.forWrite();
    final int delayMs = delay.toNumber().intValue();
    if (delayMs <= 0) {
      throw new ProlDomainErrorException("integer", "Expected positive timer delay", timerId);
    }

    if (action.getTermType() != STRUCT || ((TermStruct) action).getArity() != 1) {
      throw new ProlInstantiationErrorException("Expected callable structure with arity 1",
          action);
    }

    final JProlAction newTimerAction =
        new JProlAction(timerName, (TermStruct) action, goal.getContext());

    final Timer timer = new Timer(delayMs, e ->
        newTimerAction.execute(timerName, goal.getAssociatedObject())
    );

    final TimerActionRecord prev =
        this.registeredTimerActions.put(timerName, new TimerActionRecord(timer, newTimerAction));
    if (prev != null) {
      prev.timer.stop();
    }
    timer.start();
  }

  /**
   * List in format [x,y,clicksOrWheel,mouseAction]. Bind mouse actions ({@code bindmouse/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "bindmouse/2",
      validate = "+atom,+callable",
      reference = "List in format [x,y,clicksOrWheel,mouseAction]. Bind mouse actions.")
  public void predicateBINDMOUSE(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term action = predicate.getArgumentAt(0).tryGround();
    final Term callable = predicate.getArgumentAt(1).tryGround();

    final String actionType = action.getTermType() == ATOM ? action.forWrite() : "";

    if (!allowedMouseActions.contains(actionType)) {
      throw new ProlInstantiationErrorException("Not-allowed mouse action: " + actionType,
          callable);
    }

    if (callable.getTermType() != STRUCT || ((TermStruct) callable).getArity() != 5) {
      throw new ProlInstantiationErrorException("Expected callable structure with arity 5",
          callable);
    }

    final List<JProlMouseAction> list = this.registeredMouseActions.computeIfAbsent(actionType,
        name -> new CopyOnWriteArrayList<>());
    list.add(
        new JProlMouseAction((TermStruct) callable, goal.getAssociatedObject(), goal.getContext()));
  }

  /**
   * Remove a goal bound to an action menu item ({@code bindaction/1}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "bindaction/1", validate = {
      "+term"}, reference = "Remove a goal bound to an action menu item.")
  public void predicateBINDACTION1(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term menuItem = predicate.getArgumentAt(0).tryGround();

    final String menuItemName = menuItem.forWrite();
    final JProlAction registeredAction = this.registeredActions.remove(menuItemName);

    if (registeredAction != null) {
      this.safeSwingCall(() -> {
        final Component[] components = boundActionsMenu.getMenuComponents();
        for (final Component compo : components) {
          final JMenuItem item = (JMenuItem) compo;
          if (item.getClientProperty("jprol-action") != null) {
            if (item.getText().equals(menuItemName)) {
              boundActionsMenu.remove(item);
              break;
            }
          }
        }
      });
    }
  }

  /**
   * Bind a goal to an action menu item (menu_item_name, action) which can be selected by user
   * ({@code bindaction/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "bindaction/2", validate = {
      "+term,+callable"}, reference = "Bind a goal to an action menu item (menu_item_name, action) which can be selected by user.")
  public void predicateBINDACTION2(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term menuItem = predicate.getArgumentAt(0).tryGround();
    final Term action = predicate.getArgumentAt(1).tryGround();

    if (action.getTermType() != STRUCT || ((TermStruct) action).getArity() != 1) {
      throw new ProlInstantiationErrorException("Expected callable structure with arity 1", action);
    }

    final String menuItemName = menuItem.forWrite();

    final JProlAction registeredAction =
        new JProlAction(menuItemName, (TermStruct) action, goal.getContext());

    this.registeredActions.put(menuItemName, registeredAction);

    this.safeSwingCall(() -> {
      JMenuItem foundItem = null;

      final Component[] components = boundActionsMenu.getMenuComponents();
      for (final Component compo : components) {
        final JMenuItem item = (JMenuItem) compo;
        if (item.getClientProperty("jprol-action") != null) {
          if (item.getText().equals(menuItemName)) {
            foundItem = item;
            break;
          }
        }
      }

      if (foundItem == null) {
        foundItem = new JMenuItem(menuItemName);
        foundItem.putClientProperty("jprol-action", true);
        boundActionsMenu.add(foundItem);
      } else {
        for (final ActionListener l : foundItem.getActionListeners()) {
          foundItem.removeActionListener(l);
        }
      }

      foundItem.addActionListener((ActionEvent e) -> {
        if (registeredAction.execute(menuItemName, goal.getAssociatedObject())) {
          menuBar.revalidate();
        } else {
          registeredActions.remove(registeredAction.menuText);
          menuBar.remove((JMenuItem) e.getSource());
          menuBar.revalidate();
        }
      });
      if (boundActionsMenu.getParent() == null) {
        menuBar.add(boundActionsMenu);
      }
      menuBar.invalidate();
      menuBar.repaint();
    });
  }

  /**
   * Draw a rectangle in the coordinates (X,Y,Width,Height) with the current pen color ({@code
   * rectangle/4}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "rectangle/4", validate = {
      "+number,+number,+number,+number"}, reference = "Draw a rectangle in the coordinates (X,Y,Width,Height) with the current pen color.")
  public void predicateRECTANGLE(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term term0 = predicate.getArgumentAt(0).tryGround();
    final Term term1 = predicate.getArgumentAt(1).tryGround();
    final Term term2 = predicate.getArgumentAt(2).tryGround();
    final Term term3 = predicate.getArgumentAt(3).tryGround();

    final int x = term0.toNumber().intValue();
    final int y = term1.toNumber().intValue();
    final int w = term2.toNumber().intValue();
    final int h = term3.toNumber().intValue();

    this.drawOnBuffer(graphics -> {
      graphics.setColor(this.penColor.get());
      graphics.drawRect(x, y, w, h);
    });
  }

  /**
   * Fill a rectangle in the coordinates (X,Y,Width,Height) with the current brush color
   * ({@code fillrectangle/4}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "fillrectangle/4", validate = {
      "+number,+number,+number,+number"}, reference = "Fill a rectangle in the coordinates (X,Y,Width,Height) with the current brush color.")
  public void predicateFILLRECTANGLE(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term term0 = predicate.getArgumentAt(0).tryGround();
    final Term term1 = predicate.getArgumentAt(1).tryGround();
    final Term term2 = predicate.getArgumentAt(2).tryGround();
    final Term term3 = predicate.getArgumentAt(3).tryGround();

    final int argumentTargetX = term0.toNumber().intValue();
    final int argumentTargetY = term1.toNumber().intValue();
    final int argumentTargetWidth = term2.toNumber().intValue();
    final int argumentTargetHeight = term3.toNumber().intValue();

    this.drawOnBuffer(graphics -> {
      graphics.setColor(this.brushColor.get());
      graphics.fillRect(argumentTargetX, argumentTargetY, argumentTargetWidth,
          argumentTargetHeight);
    });
  }

  /**
   * Draw a line (X1,Y1,X2,Y2) with the current pen color ({@code plot/4}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "plot/4", validate = {
      "+number,+number,+number,+number"}, reference = "Draw a line (X1,Y1,X2,Y2) with the current pen color.")
  public void predicatePLOT(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term targx = predicate.getArgumentAt(0).tryGround();
    final Term targy = predicate.getArgumentAt(1).tryGround();
    final Term targxx = predicate.getArgumentAt(2).tryGround();
    final Term targyy = predicate.getArgumentAt(3).tryGround();

    final int x1 = targx.toNumber().intValue();
    final int y1 = targy.toNumber().intValue();
    final int x2 = targxx.toNumber().intValue();
    final int y2 = targyy.toNumber().intValue();

    this.drawOnBuffer(graphics -> {
      graphics.setColor(this.penColor.get());
      graphics.drawLine(x1, y1, x2, y2);
    }, () -> {
      this.lastPlotPointX.set(x2);
      this.lastPlotPointY.set(y2);
    });
  }

  /**
   * Draw a line from the last point to (X,Y) with the current pen color ({@code plot/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "plot/2", validate = {
      "+number,+number"}, reference = "Draw a line from the last point to (X,Y) with the current pen color.")
  public void predicatePLOT2(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term targetX = predicate.getArgumentAt(0).tryGround();
    final Term targetY = predicate.getArgumentAt(1).tryGround();

    final int x = targetX.toNumber().intValue();
    final int y = targetY.toNumber().intValue();
    this.drawOnBuffer(graphics -> {
      graphics.setColor(this.penColor.get());
      graphics.drawLine(this.lastPlotPointX.get(), this.lastPlotPointY.get(), x, y);
    }, () -> {
      this.lastPlotPointX.set(x);
      this.lastPlotPointY.set(y);
    });
  }

  /**
   * Draw an oval into a rectangle area with parameters (X,Y,Width,Height) with the current pen
   * color ({@code oval/4}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "oval/4", validate = {
      "+number,+number,+number,+number"}, reference = "Draw an oval into a rectangle area with parameters (X,Y,Width,Height) with the current pen color.")
  public void predicateOVAL(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term termX = predicate.getArgumentAt(0).tryGround();
    final Term termY = predicate.getArgumentAt(1).tryGround();
    final Term termW = predicate.getArgumentAt(2).tryGround();
    final Term termH = predicate.getArgumentAt(3).tryGround();

    final int x = termX.toNumber().intValue();
    final int y = termY.toNumber().intValue();
    final int w = termW.toNumber().intValue();
    final int h = termH.toNumber().intValue();

    this.drawOnBuffer(graphics -> {
      graphics.setColor(this.penColor.get());
      graphics.drawOval(x, y, w, h);
    });
  }

  /**
   * Fill an oval into a rectangular area with coordinates (X,Y,Width,Height) with the current
   * pen color ({@code filloval/4}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "filloval/4", validate = {
      "+number,+number,+number,+number"}, reference = "Fill an oval into a rectangular area with coordinates (X,Y,Width,Height) with the current pen color.")
  public void predicateFILLOVAL(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term termX = predicate.getArgumentAt(0).tryGround();
    final Term termY = predicate.getArgumentAt(1).tryGround();
    final Term termW = predicate.getArgumentAt(2).tryGround();
    final Term termH = predicate.getArgumentAt(3).tryGround();

    final int x = termX.toNumber().intValue();
    final int y = termY.toNumber().intValue();
    final int w = termW.toNumber().intValue();
    final int h = termH.toNumber().intValue();

    this.drawOnBuffer(graphics -> {
      graphics.setColor(this.brushColor.get());
      graphics.fillOval(x, y, w, h);
    });
  }

  /**
   * Fill all screen by the brush color ({@code fillscreen/0}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "fillscreen/0", reference = "Fill all screen by the brush color.")
  public void predicateFILLSCREEN(final JProlChoicePoint goal, final TermStruct predicate) {
    this.drawOnBuffer(graphics -> {
      final BufferedImage image = this.bufferedImage;
      if (image != null) {
        graphics.setColor(this.brushColor.get());
        graphics.fillRect(0, 0, image.getWidth(), image.getHeight());
      }
    });
  }

  /**
   * Change or get the current brush color. If it can't set color then it will return false
   * ({@code brushcolor/1}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(signature = "brushcolor/1", validate = {
      "?atom"}, reference = "Change or get the current brush color. If it can't set color then it will return false")
  public boolean predicateBRUSHCOLOR(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term arg = predicate.getArgumentAt(0).tryGround();
    if (arg.getTermType() == VAR) {
      return arg.unifyWith(getColorAsTerm(brushColor.get()));
    }

    final String text = arg.getText();

    final Color color;
    try {
      color = getColorForName(text);
    } catch (Exception ex) {
      LOGGER.log(Level.WARNING, "brushcolor/1", ex);
      return false;
    }
    this.brushColor.set(color);
    return true;
  }

  /**
   * Set the title for the current graphic screen ({@code settitle/1}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "settitle/1", validate = {
      "+atom"}, reference = "Set the title for the current graphic screen")
  public void predicateSETTITLE(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term term = predicate.getArgumentAt(0).tryGround();
    final String title = term.getText();
    this.safeSwingCall(() -> {
      final JFrame frame = this.graphicFrame.get();
      if (frame != null) {
        frame.setTitle(title);
      }
    });
  }

  /**
   * Change or get the current pen color. If it can't set color then it will return false
   * ({@code pencolor/1}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "pencolor/1", validate = {
      "?atom"}, reference = "Change or get the current pen color. If it can't set color then it will return false")
  public boolean predicatePENCOLOR(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term arg = predicate.getArgumentAt(0).tryGround();
    if (arg.getTermType() == VAR) {
      return arg.unifyWith(getColorAsTerm(penColor.get()));
    }

    final String text = arg.getText();

    final Color color;
    try {
      color = getColorForName(text);
    } catch (Exception ex) {
      LOGGER.log(Level.WARNING, "pencolor/1", ex);
      return false;
    }

    this.penColor.set(color);

    return true;
  }

  private void drawPoint(final int x, final int y) {
    this.gfxBufferAccessLocker.acquireUninterruptibly();
    try {
      final BufferedImage image = this.bufferedImage;
      if (image != null && x >= 0 && y >= 0 && x < image.getWidth() && y < image.getHeight()) {
        image.setRGB(x, y, this.penColor.get().getRGB());
      }
    } finally {
      this.lastPlotPointX.set(x);
      this.lastPlotPointY.set(y);
      this.gfxBufferAccessLocker.release();
    }
    this.requestRepaint();
  }

  private void drawOnBuffer(final Consumer<Graphics> draw) {
    this.drawOnBuffer(draw, null);
  }

  private void drawOnBuffer(final Consumer<Graphics> draw, final Runnable afterDraw) {
    this.gfxBufferAccessLocker.acquireUninterruptibly();
    try {
      final Graphics graphics = this.bufferGraphics;
      if (graphics != null) {
        draw.accept(graphics);
      }
      if (afterDraw != null) {
        afterDraw.run();
      }
    } finally {
      this.gfxBufferAccessLocker.release();
    }
    this.requestRepaint();
  }

  private void requestRepaint() {
    this.publishedFrame.incrementAndGet();
    this.scheduleRepaint();
  }

  private void scheduleRepaint() {
    if (this.repaintQueued.compareAndSet(false, true)) {
      SwingUtilities.invokeLater(this::flushRepaint);
    }
  }

  private void flushRepaint() {
    this.repaintQueued.set(false);
    final int seen = this.publishedFrame.get();
    final JLabel theLabel = this.label.get();
    if (theLabel != null) {
      theLabel.repaint();
    }
    if (this.publishedFrame.get() != seen) {
      this.scheduleRepaint();
    }
  }

  private void writeTone(final SourceDataLine line, final int frequencyHz, final int durationMs,
                         final JProlContext context) {
    final int sampleRate = 44100;
    final int iterations = Math.round(durationMs * (sampleRate / 1000.0f));
    final double samplesPerHalfTurn = (sampleRate / (double) frequencyHz) / 2.0;
    final byte[] chunk = new byte[4096];
    int produced = 0;
    while (produced < iterations && !context.isDisposed()) {
      final int samples = Math.min(iterations - produced, chunk.length / 2);
      for (int i = 0; i < samples; i++) {
        final short sample =
            (short) (Math.sin((produced + i) / samplesPerHalfTurn * Math.PI) * 32767);
        final int offset = i * 2;
        chunk[offset] = (byte) (sample & 0xFF);
        chunk[offset + 1] = (byte) (sample >> 8);
      }
      line.write(chunk, 0, samples * 2);
      produced += samples;
    }
  }

  /**
   * Internal function to save current graphic buffer state
   *
   * @param folder    base folder
   * @param name      the image file name
   * @param type      the type of the image format (jpg, png or gif, remember that
   *                  it relates to possibilities of the ImageIO API from JRE)
   * @param predicate the predicate which is calling the operation
   */
  private void saveCurrentBuffer(final File folder, final String name, final String type,
                                 final TermStruct predicate) {
    this.safeSwingSynchroCall(() -> {
      try (final FileOutputStream fileOutputStream = new FileOutputStream(new File(folder, name),
          false)) {
        ImageIO.write(bufferedImage, type, fileOutputStream);
      } catch (IOException e) {
        LOGGER.log(Level.WARNING, "saveCurrentBuffer()", e);
        throw new ProlPermissionErrorException("write", "image_output", predicate, e);
      }
    });
  }

  /**
   * Arguments (frequency_hz,length_ms). Generate sound tone with frequency in hertz and length
   * in milliseconds ({@code play_sound/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "play_sound/2", validate = {
      "+number,+number"}, reference = "Arguments (frequency_hz,length_ms). Generate sound tone with frequency in hertz and length in milliseconds.")
  public void predicatePLAYSOUND(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term freqHz = predicate.getArgumentAt(0).tryGround();
    final Term lengthMs = predicate.getArgumentAt(1).tryGround();

    final int frequency = 44100;

    this.soundAccessLocker.acquireUninterruptibly();
    try {
      SourceDataLine sourceDataLine = this.soundDataLine.get();
      if (sourceDataLine == null) {
        try {
          final AudioFormat audioFormat;
          audioFormat = new AudioFormat((float) frequency, 16, 1, true, false);

          sourceDataLine = AudioSystem.getSourceDataLine(audioFormat);
          sourceDataLine.open();
          sourceDataLine.start();

          this.soundDataLine.set(sourceDataLine);
        } catch (Exception ex) {
          LOGGER.log(Level.SEVERE, "Can't open sound channel in PLAY_SOUND/2", ex);
          try {
            Thread.sleep(Math.max(1, lengthMs.toNumber().intValue()));
          } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
          }
          return;
        }
      }

      try {
        this.writeTone(
            sourceDataLine,
            Math.max(1, freqHz.toNumber().intValue()),
            Math.max(lengthMs.toNumber().intValue(), 0),
            goal.getContext());
      } catch (Exception ex) {
        LOGGER.log(Level.SEVERE, "Error during PLAY_SOUND/2", ex);
      }
    } finally {
      this.soundAccessLocker.release();
    }
  }

  /**
   * Arguments (sprite_id, x, y). Draw a sprite by its sprite id at coordinates ({@code
   * draw_sprite/3}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "draw_sprite/3", validate = {
      "+atom, +number, +number"}, reference = "Arguments (sprite_id, x, y). Draw a sprite by its sprite id at coordinates.")
  public boolean predicateDRAWSPRITE(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term path = predicate.getArgumentAt(0).tryGround();
    final Term x = predicate.getArgumentAt(1).tryGround();
    final Term y = predicate.getArgumentAt(2).tryGround();

    final BufferedImage sprite = this.imageSpriteMap.get(path.getText());
    if (sprite == null) {
      return false;
    } else {
      final int spriteX = x.toNumber().intValue();
      final int spriteY = y.toNumber().intValue();
      this.drawOnBuffer(graphics -> graphics.drawImage(sprite, spriteX, spriteY, null));
      return true;
    }
  }

  /**
   * Arguments (sprite_id, image_path). Format can be 'png','jpg' or 'gif'. Load sprite from
   * file and keep it as named by sprite id. It can throw 'permission_error' exception if it is
   * not possible to read the image ({@code load_sprite/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "load_sprite/2", validate = {
      "+atom,+atom"}, reference = "Arguments (sprite_id, image_path). Format can be 'png','jpg' or 'gif'. Load sprite from file and keep it as named by sprite id. It can throw 'permission_error' exception if it is not possible to read the image.")
  public boolean predicateLOADSPRITE(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term spriteId = predicate.getArgumentAt(0).tryGround();
    final Term path = predicate.getArgumentAt(1).tryGround();

    final File spriteFile = new File(goal.getContext().getCurrentFolder(), path.getText());

    if (!spriteFile.isFile()) {
      throw new ProlExistenceErrorException("file",
          "Can't find file: " + spriteFile.getAbsolutePath(), predicate);
    }

    if (!spriteFile.canRead()) {
      throw new ProlPermissionErrorException("read", "image_input", predicate);
    }

    try {
      final BufferedImage image = ImageIO.read(spriteFile);
      this.imageSpriteMap.put(spriteId.getText(), image);
      return true;
    } catch (Exception ex) {
      return false;
    }
  }

  /**
   * Arguments (soundclip_id, loop). Play sound clip ({@code play_soundclip/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "play_soundclip/2", validate = {
      "+atom, +number"}, reference = "Arguments (soundclip_id, loop). Play sound clip.")
  public boolean predicatePLAYSOUNDCLIP2(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term soundClipId = predicate.getArgumentAt(0).tryGround();
    final Term loop = predicate.getArgumentAt(1).tryGround();

    final SoundClip soundClip = this.soundClipMap.get(soundClipId.getText());
    if (soundClip == null) {
      return false;
    } else {
      soundClip.play(loop.toNumber().intValue());
      return true;
    }
  }

  /**
   * Arguments (soundclip_id). Play sound clip ({@code play_soundclip/1}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "play_soundclip/1", validate = {
      "+atom"}, reference = "Arguments (soundclip_id). Play sound clip.")
  public boolean predicatePLAYSOUNDCLIP1(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term soundClipId = predicate.getArgumentAt(0).tryGround();

    final SoundClip soundClip = this.soundClipMap.get(soundClipId.getText());
    if (soundClip == null) {
      return false;
    } else {
      soundClip.play();
      return true;
    }
  }

  /**
   * Arguments (soundclip_id). Stop play sound clip ({@code stop_soundclip/1}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "stop_soundclip/1", validate = {
      "+atom"}, reference = "Arguments (soundclip_id). Stop play sound clip.")
  public boolean predicateSTOPSOUNDCLIP(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term soundClipId = predicate.getArgumentAt(0).tryGround();

    final SoundClip soundClip = this.soundClipMap.get(soundClipId.getText());
    if (soundClip == null) {
      return false;
    } else {
      soundClip.stop();
      return true;
    }
  }

  /**
   * Arguments (soundclip_id). Check sound clip play status ({@code is_soundclip_playing/1}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "is_soundclip_playing/1", validate = {
      "+atom"}, reference = "Arguments (soundclip_id). Check sound clip play status.")
  public boolean predicateISSOUNDCLIPPLAYING(final JProlChoicePoint goal,
                                             final TermStruct predicate) {
    final Term soundClipId = predicate.getArgumentAt(0).tryGround();

    final SoundClip soundClip = this.soundClipMap.get(soundClipId.getText());
    if (soundClip == null) {
      return false;
    } else {
      return soundClip.isPlaying();
    }
  }

  /**
   * Arguments (soundclip_id, soundclip_path). Format can be AIFF, AU or WAV. Load sound clip
   * from file and keep it as named by sound clip id. It can throw 'permission_error' exception
   * if it is not possible to read the file ({@code load_soundclip/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "load_soundclip/2", validate = {
      "+atom,+atom"}, reference = "Arguments (soundclip_id, soundclip_path). Format can be AIFF, AU or WAV. Load sound clip from file and keep it as named by sound clip id. It can throw 'permission_error' exception if it is not possible to read the file.")
  public boolean predicateLOADSOUNDCLIP(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term soundClipId = predicate.getArgumentAt(0).tryGround();
    final Term path = predicate.getArgumentAt(1).tryGround();

    final File soundClipFile = new File(goal.getContext().getCurrentFolder(), path.getText());

    if (!soundClipFile.isFile()) {
      throw new ProlExistenceErrorException("file",
          "Can't find file: " + soundClipFile.getAbsolutePath(), predicate);
    }

    if (!soundClipFile.canRead()) {
      throw new ProlPermissionErrorException("read", "soundclip_input", predicate);
    }

    try {
      final byte[] fileData = Files.readAllBytes(soundClipFile.toPath());
      this.soundClipMap.put(soundClipId.getText(), new SoundClip(fileData));
      return true;
    } catch (Exception ex) {
      return false;
    }
  }

  /**
   * Arguments (image_name,format_name). Format can be 'png','jpg' or 'gif'. Save the current
   * graphic buffer state as a named image with the type. It can throw 'permission_error'
   * exception if it is not possible to write the image ({@code saveimage/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   */
  @JProlPredicate(determined = true, signature = "saveimage/2", validate = {
      "+atom,+atom"}, reference = "Arguments (image_name,format_name). Format can be 'png','jpg' or 'gif'. Save the current graphic buffer state as a named image with the type. It can throw 'permission_error' exception if it is not possible to write the image.")
  public void predicateSAVEIMAGE(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term arg = predicate.getArgumentAt(0).tryGround();
    final Term format = predicate.getArgumentAt(1).tryGround();

    saveCurrentBuffer(goal.getContext().getCurrentFolder(), arg.getText(),
        format.getText().trim().toLowerCase(), predicate);
  }

  /**
   * Change or get the graphic screen size (width,height) and fill it with the current
   * background color. Pay attention, the predicate creates the new offscreen buffer so don't
   * use it to clear screen ({@code graphics/2}).
   *
   * @param goal choice point proving this goal
   * @param predicate goal whose arguments are the predicate arguments
   * @return {@code true} when the call succeeds
   */
  @JProlPredicate(determined = true, signature = "graphics/2", validate = {
      "?integer,?integer"}, reference = "Change or get the graphic screen size (width,height) and fill it with the current background color. Pay attention, the predicate creates the new offscreen buffer so don't use it to clear screen.")
  public boolean predicateGRAPHICS(final JProlChoicePoint goal, final TermStruct predicate) {
    final Term width = predicate.getArgumentAt(0).tryGround();
    final Term height = predicate.getArgumentAt(1).tryGround();

    this.safeSwingSynchroCall(() -> {
      final int widthOrig = bufferedImage.getWidth();
      final int heightOrig = bufferedImage.getHeight();

      int width2 = widthOrig;
      int height2 = heightOrig;

      if (width.getTermType() == VAR) {
        width.unifyWith(Terms.newLong(widthOrig));
      } else {
        width2 = width.toNumber().intValue();
      }

      if (height.getTermType() == VAR) {
        height.unifyWith(Terms.newLong(heightOrig));
      } else {
        height2 = height.toNumber().intValue();
      }

      final int newW = Math.max(1, width2);
      final int newH = Math.max(1, height2);

      if (widthOrig != newW || heightOrig != newH) {
        this.changeResolution(newW, newH);
      }
      activateFrame();
    });

    return true;
  }

  private void clearResources() {
    safeSwingCall(() -> {
      this.registeredTimerActions.values().forEach(x -> {
        try {
          x.timer.stop();
        } catch (Exception ex) {
          ex.printStackTrace();
        }
      });
      this.registeredTimerActions.clear();
    });

    this.registeredActions.clear();
    this.registeredMouseActions.clear();
    this.imageSpriteMap.clear();

    try {
      final SourceDataLine sourceDataLine = this.soundDataLine.getAndSet(null);
      if (sourceDataLine != null) {
        try {
          sourceDataLine.drain();
          sourceDataLine.stop();
          sourceDataLine.flush();
        } catch (Exception ex) {
          ex.printStackTrace();
        } finally {
          try {
            sourceDataLine.close();
          } catch (Exception ex) {
            ex.printStackTrace();
          }
        }
      }
    } finally {
      try {
        this.soundClipMap.values().forEach(soundClip -> {
          try {
            soundClip.close();
          } catch (Exception ex) {
            ex.printStackTrace();
          }
        });
      } finally {
        this.soundClipMap.clear();
      }
    }
  }

  @Override
  public void release() {
    this.gfxBufferAccessLocker.release();
    this.soundAccessLocker.release();
    try {
      this.clearResources();
    } finally {
      super.release();
    }
  }

  @Override
  protected void onCallContextDispose(final JProlContext context,
                                      final Map<String, Object> contextNamedObjects) {
    super.onCallContextDispose(context, contextNamedObjects);
    if (context.isRootContext()) {
      try {
        this.clearResources();

        final JFrame frame = this.graphicFrame.getAndSet(null);
        this.safeSwingCall(() -> {
          this.gfxBufferAccessLocker.acquireUninterruptibly();
          try {
            try {
              if (this.bufferGraphics != null) {
                this.bufferGraphics.dispose();
              }
            } finally {
              this.bufferGraphics = null;
              this.bufferedImage = null;
              if (frame != null) {
                try {
                  frame.dispose();
                } catch (Exception ex) {
                  // do nothing
                }
              }
            }
          } finally {
            this.gfxBufferAccessLocker.release();
            this.soundAccessLocker.release();
          }
        });
      } catch (Throwable ex) {
        ex.printStackTrace();
      } finally {
        this.gfxBufferAccessLocker.release();
      }
    }
  }

  /**
   * Internal function allows to change the back buffer resolution for new
   * values
   *
   * @param width  the new width of the back buffer at pixels, must be more
   *               than zero
   * @param height the new height of the back buffer at pixels, must be more
   *               than zero
   */
  private void changeResolution(final int width, final int height) {
    if (width <= 0 || height <= 0) {
      return;
    }

    final BufferedImage newImage = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB);
    final Graphics gfx = newImage.getGraphics();
    gfx.setColor(this.brushColor.get());
    gfx.fillRect(0, 0, width, height);

    this.gfxBufferAccessLocker.acquireUninterruptibly();
    try {
      this.bufferedImage = newImage;
      if (this.bufferGraphics != null) {
        this.bufferGraphics.dispose();
      }
      this.bufferGraphics = gfx;
    } finally {
      this.gfxBufferAccessLocker.release();
    }

    this.safeSwingSynchroCall(() -> {
      final JLabel theLabel = this.label.get();
      if (theLabel != null) {
        theLabel.setIcon(new ImageIcon(newImage));
        theLabel.invalidate();

        final JFrame frame = this.graphicFrame.get();
        if (frame != null) {
          frame.invalidate();
          frame.pack();
          frame.repaint();
        }
      }
    });
  }


  private void safeSwingCall(final Runnable action) {
    if (SwingUtilities.isEventDispatchThread()) {
      action.run();
    } else {
      SwingUtilities.invokeLater(action);
    }
  }

  private boolean safeSwingSynchroCall(final Runnable action) {
    if (SwingUtilities.isEventDispatchThread()) {
      action.run();
    } else {
      try {
        SwingUtilities.invokeAndWait(action);
      } catch (InterruptedException ex) {
        Thread.currentThread().interrupt();
        return false;
      } catch (InvocationTargetException ex) {
        if (ex.getCause() instanceof ProlException) {
          throw ((ProlException) ex.getCause());
        }
        LOGGER.log(Level.SEVERE, "Can't change size", ex);
        return false;
      }
    }
    return true;
  }

  private void activateFrame() {
    final JFrame frame = this.graphicFrame.get();
    if (frame != null) {
      frame.setVisible(true);
      frame.toFront();
    }
  }

  @Override
  public void windowOpened(WindowEvent e) {
  }

  @Override
  public void windowClosing(WindowEvent e) {
    final JFrame frame = this.graphicFrame.get();
    if (frame != null) {
      frame.setExtendedState(JFrame.ICONIFIED);
    }
  }

  @Override
  public void windowClosed(WindowEvent e) {
  }

  @Override
  public void windowIconified(WindowEvent e) {
  }

  @Override
  public void windowDeiconified(WindowEvent e) {
  }

  @Override
  public void windowActivated(WindowEvent e) {
  }

  @Override
  public void windowDeactivated(WindowEvent e) {
  }

  private static class TimerActionRecord {
    final Timer timer;
    final JProlAction action;

    TimerActionRecord(final Timer timer, final JProlAction action) {
      this.timer = requireNonNull(timer);
      this.action = requireNonNull(action);
    }
  }

  /**
   * Transfers a buffered image through the system clipboard.
   */
  public static class ImageToClipboard implements Transferable {

    private final BufferedImage image;

    /**
     * Creates a new ImageToClipboard.
     *
     * @param image image placed on the clipboard
     */
    public ImageToClipboard(final BufferedImage image) {
      this.image = image;
    }

    @Override
    public DataFlavor[] getTransferDataFlavors() {
      return new DataFlavor[] {DataFlavor.imageFlavor};
    }

    @Override
    public boolean isDataFlavorSupported(final DataFlavor flavor) {
      return DataFlavor.imageFlavor.equals(flavor);
    }

    @Override
    public Object getTransferData(final DataFlavor flavor) throws UnsupportedFlavorException {
      if (!DataFlavor.imageFlavor.equals(flavor)) {
        throw new UnsupportedFlavorException(flavor);
      }
      return image;
    }
  }

  private static class JProlMouseAction {
    private final TermStruct action;
    private final JProlContext context;
    private final Object choicePointAssociatedObject;

    JProlMouseAction(final TermStruct action, final Object choicePointAssociatedObject,
                     final JProlContext context) {
      this.choicePointAssociatedObject = choicePointAssociatedObject;
      this.action = requireNonNull(action);
      this.context = requireNonNull(context);
      if (action.getArity() != 5) {
        throw new IllegalArgumentException("Unsupported action term: " + action);
      }
    }

    boolean execute(
        final int x,
        final int y,
        final String button,
        final int clicksOrWheel,
        final String actionId) {
      if (this.context.isDisposed()) {
        return false;
      }

      final TermStruct clone = (TermStruct) this.action.makeClone();
      final TermStruct args = Terms.newStruct(clone.getFunctor(),
          Terms.newLong(x), Terms.newLong(y), Terms.newAtom(button),
          Terms.newLong(clicksOrWheel),
          Terms.newAtom(actionId));
      if (clone.unifyWith(args)) {
        try {
          this.context.asyncProveAll(clone, this.choicePointAssociatedObject,
              this.context.isShareKnowledgeBaseWithAsyncTasks());
          return true;
        } catch (Throwable thr) {
          LOGGER.log(Level.SEVERE, "Can't execute registered mouse action " + actionId, thr);
        }
      }
      return false;
    }
  }

  private static class JProlAction {

    private final String menuText;
    private final TermStruct action;
    private final JProlContext context;

    JProlAction(final String menuText, final TermStruct action,
                final JProlContext context) {
      this.menuText = requireNonNull(menuText);
      this.action = requireNonNull(action);
      this.context = requireNonNull(context);
    }

    boolean execute(final String id, final Object choicePointAssociatedObject) {
      if (this.context.isDisposed()) {
        return false;
      }
      try {
        final TermStruct clone = (TermStruct) this.action.makeClone();
        final TermStruct args = Terms.newStruct(clone.getFunctor(), new Term[] {Terms.newAtom(id)});

        if (clone.unifyWith(args)) {
          this.context.asyncProveAll(clone, choicePointAssociatedObject,
              this.context.isShareKnowledgeBaseWithAsyncTasks());
          return true;
        }
      } catch (Throwable thr) {
        LOGGER.log(Level.SEVERE, "Can't execute registered action " + this.menuText, thr);
      }
      return false;
    }
  }
}
