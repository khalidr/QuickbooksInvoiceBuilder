package com.jcube.quickbooks.model

sealed trait AppError {
  def message: String
}

object MappingError extends AppError{val message = ""}
