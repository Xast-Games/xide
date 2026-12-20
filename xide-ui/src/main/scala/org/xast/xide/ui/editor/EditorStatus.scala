package org.xast.xide.ui.editor;

import java.awt.Color

import scala.swing.{BorderPanel, Label, Swing}
import org.xast.xide.ui.utils.XideStyle

class EditorStatus extends BorderPanel:
    
    private var currentLine: Int = 0;
    private var currentChar: Int = 0;
    private val displayData: Label = new Label();
    private val activity: Label = new Label();

    val style = XideStyle.getCurrent()

    displayData.font = style.uiFont
    displayData.foreground = Color(0x8a8f98)
    displayData.border = Swing.EmptyBorder(0, 0, 0, 12)

    activity.font = style.uiFont
    activity.foreground = Color(0x8a8f98)
    activity.border = Swing.EmptyBorder(0, 12, 0, 0)

    layout(displayData) = BorderPanel.Position.East
    layout(activity) = BorderPanel.Position.West

    updateDisplayData()

    def setCurrentLine(line: Int): Unit =
        if line > 0 then
            currentLine = line
            updateDisplayData()

    def setCurrentChar(ch: Int): Unit = 
        if ch > 0 then
            currentChar = ch
            updateDisplayData()

    def setActivity(text: Option[String]): Unit =
        val shown = text.getOrElse("")
        if activity.text != shown then
            activity.text = shown

    def updateDisplayData(): Unit =
        if currentChar == 0 || currentLine == 0 then
            displayData.text = "Ln -, Ch -"
        else
            displayData.text = "Ln "+currentLine+", Ch "+currentChar
