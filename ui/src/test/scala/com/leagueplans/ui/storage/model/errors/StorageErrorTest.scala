package com.leagueplans.ui.storage.model.errors

import com.leagueplans.codec.decoding.DecodingFailure
import com.leagueplans.ui.storage.migrations.MigrationError
import com.leagueplans.ui.storage.model.PlanID
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class StorageErrorTest extends AnyFreeSpec with Matchers {
  private val id = PlanID.fromString("plan")
  private val damaged = FileSystemError.Damaged("settings.bin: No data")

  "StorageError" - {
    "shows the plain words first, then the detail to share" in {
      damaged.message shouldEqual
        "Some saved data can't be read. It may be damaged, or from a newer version of the site, so try reloading the page." +
          " For help, message @granarder on Discord, and include this: settings.bin: No data"
    }

    "shows only the plain words if there's no more to know" in {
      FileSystemError.OutOfSpace.message shouldEqual
        "There isn't enough space left to save plans. Free up some space on your computer, then reload the page."
      UpdateError.OutOfSync.message shouldEqual "This page missed a change that was made to the plan in another tab."
    }

    "keeps the cause of refused storage for the console, as the player is told what to do" in {
      val refused = FileSystemError.Refused("SecurityError: No")
      refused.message shouldEqual refused.plain
      refused.detail shouldEqual Some("SecurityError: No")
    }

    "says the same about a file whatever was being done with it" in {
      List(damaged, FileSystemError.Refused("SecurityError: No"), FileSystemError.OutOfSpace).foreach { error =>
        List[StorageError](UpdateError.FileSystem(error), SubscriptionError.FileSystem(error), DeletionError.FileSystem(error))
          .foreach(wrapped => (wrapped.message, wrapped.detail) shouldEqual (error.message, error.detail))
      }
    }

    "gives the browser's reason when a plan can't be locked" in {
      SubscriptionError.LockUnavailable("AbortError").message should endWith("include this: Plan lock: AbortError")
      DeletionError.LockUnavailable("AbortError").message should endWith("include this: Plan lock: AbortError")
    }

    "says that a plan is from an older version when it can't be brought up to date, rather than to reload" in {
      List(
        StoredPlanError.updating(DecodingFailure("No root"), id),
        StoredPlanError.updating(MigrationError.Custom("No root"), id),
        StoredPlanError.copying(MigrationError.Custom("No root"), id)
      ).foreach(
        _.message shouldEqual "This plan was made with an older version of the site, and couldn't be brought up to date." +
          " For help, message @granarder on Discord, and include this: No root"
      )
    }

    "says to reload when a plan is from a newer version, rather than that it's damaged" in {
      StoredPlanError.migrating(MigrationError.FromNewerVersion).message shouldEqual
        "This plan was made with a newer version of the site. Reload the page, then try again."
    }

    "says to reload when what's needed to bring a plan up to date can't be downloaded" in {
      val error = StoredPlanError.updating(MigrationError.NotDownloaded("TypeError: Failed to fetch"), id)
      error.message should startWith(
        "This plan was made with an older version of the site, and couldn't be brought up to date." +
          " Reload the page, then try again."
      )
      error.message should endWith("include this: TypeError: Failed to fetch")
    }

    "says that an up to date plan is damaged when it can't be decoded to copy it" in {
      StoredPlanError.copying(DecodingFailure("No data"), id) shouldEqual FileSystemError.Damaged("No data")
    }

    "passes on storage's own errors when updating or copying a plan" in {
      StoredPlanError.updating(FileSystemError.OutOfSpace, id) shouldEqual FileSystemError.OutOfSpace
      StoredPlanError.copying(FileSystemError.OutOfSpace, id) shouldEqual FileSystemError.OutOfSpace
    }
  }
}
