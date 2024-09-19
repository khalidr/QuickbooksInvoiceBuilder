package com.jcube.quickbooks.reporting

import java.nio.file.{Files, Path}

trait CsvLogger {
  def writeHeader(path: Path, header: String): Unit = {
    if (path.toFile.exists() && Files.size(path) == 0) {
      Files.write(path, header.getBytes)
    }
  }

  def reformatError(error: String): String = error.replace("\n", " ").replace(",",";")
}
