package com.sageserpent.kineticmerge.core

import org.jline.terminal.TerminalBuilder

import java.nio.charset.{Charset, StandardCharsets}
import scala.util.Try

case class TerminalCapabilities(
    width: Int,
    useColor: Boolean,
    useUnicode: Boolean
)

object TerminalCapabilities:
  val defaultWidth: Int = 80
  val minimumWidth: Int = 40

  /** Detects interactive terminal capabilities. Returns `None` when the process
    * is not attached to an interactive console (e.g. stdout/stdin is piped or
    * redirected), matching [[ConsoleProgressRecording]].
    */
  def detect(): Option[TerminalCapabilities] =
    Option(System.console()).map { _ =>
      val width    = detectWidth().getOrElse(defaultWidth) max minimumWidth
      val useColor =
        sys.env.get("NO_COLOR").forall(_.isEmpty) &&
          !sys.env.get("TERM").contains("dumb")
      val useUnicode = Charset.defaultCharset() == StandardCharsets.UTF_8
      TerminalCapabilities(
        width = width,
        useColor = useColor,
        useUnicode = useUnicode
      )
    }

  private def detectWidth(): Option[Int] =
    val jlineWidth = Try {
      val terminal = TerminalBuilder.builder().system(true).dumb(true).build()
      try
        val cols = terminal.getWidth
        Option.when(cols > 0)(cols)
      finally terminal.close()
      end try
    }.toOption.flatten

    jlineWidth.orElse(
      sys.env.get("COLUMNS").flatMap(_.trim.toIntOption).filter(_ > 0)
    )
  end detectWidth
end TerminalCapabilities
