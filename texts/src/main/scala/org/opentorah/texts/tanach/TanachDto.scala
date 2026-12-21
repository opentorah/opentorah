package org.opentorah.texts.tanach

import org.opentorah.util.Collections
import org.podval.metadata.{Name, Names}
import org.podval.xml.XmlCodec
import zio.blocks.schema.{Modifier, Schema}

/** Derived XML shape of a Tanach `<book>` (and its weeks / psalm spans). */
private[tanach] final case class BookDto(
  n: Option[String] = None,
  names: Seq[Name] = Seq.empty,
  chapters: Seq[ChapterDto] = Seq.empty,
  weeks: Seq[ParshaWeekDto] = Seq.empty,
  @Modifier.config(XmlCodec.Element, "day") days: Seq[NumberedSpanDto] = Seq.empty,
  @Modifier.config(XmlCodec.Element, "weekDay") weekDays: Seq[NumberedSpanDto] = Seq.empty,
  @Modifier.config(XmlCodec.Element, "book") books: Seq[NumberedSpanDto] = Seq.empty
) derives CanEqual, Schema:
  def bookNames: Names = Names.fromDefaultName(n, names)
  def chapterLengths: Chapters =
    Collections.requireConsecutive(chapters, _.n, "chapter")
    Chapters(chapters.map(_.length))

private[tanach] object BookDto:
  val codec: XmlCodec[BookDto] = XmlCodec.derived

private[tanach] final case class ChapterDto(
  n: Int,
  length: Int
) derives CanEqual, Schema

private[tanach] object ChapterDto:
  val codec: XmlCodec[ChapterDto] = XmlCodec.derived

@Modifier.config(XmlCodec.Element, "maftir")
private[tanach] final case class SpanDto(
  from: Option[String] = None,
  to: Option[String] = None
) derives CanEqual, Schema:
  def span: SpanParsed = SpanParsed(VerseParsed.parseOpt(from), VerseParsed.parseOpt(to))

private[tanach] object SpanDto:
  val codec: XmlCodec[SpanDto] = XmlCodec.derived

private[tanach] final case class NumberedSpanDto(
  n: Int,
  from: Option[String] = None,
  to: Option[String] = None
) derives CanEqual, Schema:
  def numbered: WithNumber[SpanParsed] =
    WithNumber(n, SpanParsed(VerseParsed.parseOpt(from), VerseParsed.parseOpt(to)))
  def numberedSemi: Torah.Numbered =
    WithNumber(n, SpanParsed(VerseParsed.parseOpt(from), VerseParsed.parseOpt(to)).semiResolve)

private[tanach] final case class DayDto(
  n: Int,
  custom: Option[String] = None,
  combined: Option[Boolean] = None,
  from: Option[String] = None,
  to: Option[String] = None
) derives CanEqual, Schema:
  def span: Torah.Numbered =
    WithNumber(n, SpanParsed(VerseParsed.parseOpt(from), VerseParsed.parseOpt(to)).semiResolve)

private[tanach] object DayDto:
  val codec: XmlCodec[DayDto] = XmlCodec.derived

@Modifier.config(XmlCodec.Element, "week")
private[tanach] final case class ParshaWeekDto(
  from: Option[String] = None,
  to: Option[String] = None,
  names: Seq[Name] = Seq.empty,
  @Modifier.config(XmlCodec.Element, "aliyah") aliyot: Seq[NumberedSpanDto] = Seq.empty,
  days: Seq[DayDto] = Seq.empty,
  maftirs: Seq[SpanDto] = Seq.empty
) derives CanEqual, Schema:
  def weekNames: Names = Names.fromDefaultName(None, names)
  def span: SpanSemiResolved =
    SpanParsed(VerseParsed.parseOpt(from), VerseParsed.parseOpt(to)).semiResolve

private[tanach] object ParshaWeekDto:
  val codec: XmlCodec[ParshaWeekDto] = XmlCodec.derived
