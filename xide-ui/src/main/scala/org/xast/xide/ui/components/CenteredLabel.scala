package org.xast.xide.ui.components

import scala.swing.Label

import org.xast.xide.ui.utils.XideStyle

final class CenteredLabel(text: String, width: Int, fontSize: Float)
   extends Label(s"<html><div style='text-align: center; width: ${width}px;'>$text</div></html>"):

   font = XideStyle.getCurrent().uiFont.deriveFont(fontSize)
