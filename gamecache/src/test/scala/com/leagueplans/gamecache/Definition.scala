package com.leagueplans.gamecache

import net.runelite.cache.fs.{ArchiveFiles, Container, FSFile}
import net.runelite.cache.index.{ArchiveData, FileData, IndexData}

import java.io.{ByteArrayOutputStream, DataOutputStream}

object Definition {
  /** An item with a noted form, and its note */
  def noted(id: Int, noteID: Int, name: String = "Pot"): List[Definition] =
    List(
      Definition(id, name = Some(name), notedID = Some(noteID)),
      Definition(noteID, notedID = Some(id), notedTemplate = Some(noteTemplate))
    )

  /** What a note is drawn on */
  val noteTemplate: Int = 799

  /** As many items with notes as the reader expects of a real cache, and the notes' template. Their
    * IDs start at 10,000. */
  val realistic: List[Definition] =
    Definition(noteTemplate) ::
      List.tabulate(GameItems.minNoteable)(n => noted(id = 10000 + 2 * n, noteID = 10001 + 2 * n)).flatten

  /** The two files that a cache would hold these items in: the index, and the items */
  def toFiles(definitions: List[Definition]): (index: Array[Byte], items: Array[Byte]) = {
    val sorted = definitions.sortBy(_.id)
    val contents = ArchiveFiles()
    sorted.foreach { definition =>
      val file = FSFile(definition.id)
      file.setContents(definition.toBytes)
      contents.addFile(file)
    }
    val items = compress(contents.saveContents())

    val group = ArchiveData()
    group.setId(10)
    group.setCrc(Container.decompress(items, null).crc)
    group.setFiles(
      sorted.map { definition =>
        val file = FileData()
        file.setId(definition.id)
        file
      }.toArray
    )
    val index = IndexData()
    index.setProtocol(6)
    index.setArchives(Array(group))
    (compress(index.writeIndexData()), items)
  }

  private def compress(data: Array[Byte]): Array[Byte] = {
    val container = Container(/* compression = */ 2, /* revision = */ -1)
    container.compress(data, null)
    container.data
  }
}

/** An item as the game's cache stores it, for tests to write one */
final case class Definition(
  id: Int,
  name: Option[String] = None,
  examine: Option[String] = None,
  stackable: Int = 0,
  wearPositions: List[Int] = List.empty,
  notedID: Option[Int] = None,
  notedTemplate: Option[Int] = None,
  placeholderID: Option[Int] = None,
  placeholderTemplate: Option[Int] = None,
  /** Put before everything else */
  unknown: List[Int] = List.empty
) {
  /** Each field is a number that says which it is, followed by its value. A zero ends the item. */
  def toBytes: Array[Byte] = {
    val bytes = ByteArrayOutputStream()
    val out = DataOutputStream(bytes)

    def text(field: Int, value: String): Unit = {
      out.writeByte(field)
      out.write(value.getBytes("windows-1252"))
      out.writeByte(0)
    }

    def id(field: Int, value: Int): Unit = {
      out.writeByte(field)
      out.writeShort(value)
    }

    unknown.foreach(out.writeByte)
    name.foreach(text(2, _))
    examine.foreach(text(3, _))
    if (stackable == 1) out.writeByte(11)
    if (stackable == 2) out.writeByte(160)
    wearPositions.zip(List(13, 14, 27)).foreach { (position, field) =>
      out.writeByte(field)
      out.writeByte(position)
    }
    notedID.foreach(id(97, _))
    notedTemplate.foreach(id(98, _))
    placeholderID.foreach(id(148, _))
    placeholderTemplate.foreach(id(149, _))
    out.writeByte(0)
    bytes.toByteArray
  }
}
