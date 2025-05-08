package com.jcube.quickbooks.reporting

import java.nio.file.{Files, Path}
import java.time.LocalDateTime
import java.time.format.DateTimeFormatter

trait CsvLogger {
  def writeHeader(path: Path, header: String): Unit = {
    if (path.toFile.exists() && Files.size(path) == 0) {
      Files.write(path, (header + "\n").getBytes)
    }
  }

  def reformatError(error: String): String = if(error.nonEmpty)error.replace("\n", " ").replace(",",";") else error

  def now: String = LocalDateTime.now().format(DateTimeFormatter.ofPattern("yyyy-MM-dd HH:mm:ss.SSS"))
}
