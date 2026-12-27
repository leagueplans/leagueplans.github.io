package com.leagueplans.ui.storage.migrations

import com.leagueplans.ui.storage.model.SchemaVersion

enum MigrationError(val message: String) {
  case UnsupportedInputSchema(
    input: SchemaVersion,
    supported: SchemaVersion
  ) extends MigrationError(s"Unsupported schema version [$input] supplied to migrator [$supported]")

  /** The site has been updated since the page was loaded, and the plan was saved after that */
  case FromNewerVersion extends MigrationError("The plan is from a newer version of the site")

  case NotDownloaded(cause: String) extends MigrationError(cause)

  case Custom(override val message: String) extends MigrationError(message)
}
