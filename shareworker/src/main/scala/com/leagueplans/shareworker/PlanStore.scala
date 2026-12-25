package com.leagueplans.shareworker

import com.leagueplans.shareworker.cloudflare.{R2Bucket, R2HTTPMetadata, R2PutOptions}

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js
import scala.scalajs.js.Thenable.Implicits.thenable2future
import scala.scalajs.js.typedarray.AB2TA

/** Where shared plans are kept. Everything in it can be read by anyone who has a plan's ID. */
trait PlanStore {
  def save(id: ShareID, owner: OwnerToken.Hash, plan: SharedPlan, preview: String): Future[Unit]
  /** What to check a token against to know whether it's from whoever shared the plan */
  def owner(id: ShareID): Future[Option[OwnerToken.Hash]]
  /** Removes the plan, but keeps note of its owner. Follow it with `delete` once no copies are left, so
    * that if removing those fails, the owner can still ask again. */
  def clear(id: ShareID, owner: OwnerToken.Hash): Future[Unit]
  def delete(id: ShareID): Future[Unit]
}

object PlanStore {
  /** Everything stored for a plan, by the names that they can be read under */
  def keys(id: ShareID): List[String] =
    List(previewKey(id), planKey(id))

  private def previewKey(id: ShareID): String = id
  private def planKey(id: ShareID): String = s"$id.plan.gz"

  private val ownerKey = "ownerTokenHash"

  final class R2(bucket: R2Bucket)(using ExecutionContext) extends PlanStore {
    def save(id: ShareID, ownerHash: OwnerToken.Hash, plan: SharedPlan, preview: String): Future[Unit] =
      for {
        _ <- bucket.put(planKey(id), plan.file.toTypedArray, new R2PutOptions {
          httpMetadata = new R2HTTPMetadata {
            contentType = "application/octet-stream"
            // So that a browser never shows a file as a page
            contentDisposition = "attachment"
            cacheControl = browserCaching
          }
          customMetadata = js.Dictionary(ownerKey -> ownerHash.asString)
        })
        // Last, so that a link never leads to a plan that isn't there
        _ <- bucket.put(previewKey(id), preview, new R2PutOptions {
          httpMetadata = new R2HTTPMetadata {
            contentType = "text/html; charset=utf-8"
            cacheControl = browserCaching
          }
        })
      } yield ()

    def owner(id: ShareID): Future[Option[OwnerToken.Hash]] =
      bucket.head(planKey(id)).map(plan =>
        Option(plan).flatMap(_.customMetadata.get(ownerKey)).map(OwnerToken.Hash.fromString)
      )

    def clear(id: ShareID, ownerHash: OwnerToken.Hash): Future[Unit] =
      for {
        _ <- bucket.delete(js.Array(previewKey(id)))
        _ <- bucket.put(planKey(id), "", new R2PutOptions {
          customMetadata = js.Dictionary(ownerKey -> ownerHash.asString)
        })
      } yield ()

    def delete(id: ShareID): Future[Unit] =
      bucket.delete(js.Array(keys(id)*)).map(_ => ())
  }

  // Cloudflare's own copies are purged when a plan changes, but a browser's can't be
  private val browserCaching = "public, max-age=60"
}
