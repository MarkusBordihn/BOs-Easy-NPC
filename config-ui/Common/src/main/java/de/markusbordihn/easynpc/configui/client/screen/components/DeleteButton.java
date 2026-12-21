/*
 * Copyright 2023 Markus Bordihn
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this software and
 * associated documentation files (the "Software"), to deal in the Software without restriction,
 * including without limitation the rights to use, copy, modify, merge, publish, distribute,
 * sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all copies or
 * substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT
 * NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 * NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package de.markusbordihn.easynpc.configui.client.screen.components;

import net.minecraft.client.gui.components.Button.OnPress;

public class DeleteButton extends IconButton {

  private static final int HEIGHT = 18;
  private static final int SMALL_WIDTH = 18;
  private static final Icon ICON = new Icon(4, 4, 65, 155);

  public DeleteButton(int left, int top, OnPress onPress) {
    this(left, top, SMALL_WIDTH, onPress);
  }

  public DeleteButton(int left, int top, int width, OnPress onPress) {
    this(left, top, width, HEIGHT, onPress);
  }

  public DeleteButton(int left, int top, int width, int height, OnPress onPress) {
    super(left, top, width, height, width > SMALL_WIDTH ? "delete" : "", ICON, onPress);
  }

  public DeleteButton(int left, int top, int width, String label, OnPress onPress) {
    super(left, top, width, HEIGHT, label, ICON, onPress);
  }
}
