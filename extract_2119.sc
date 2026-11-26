#!/usr/bin/env -S scala-cli shebang -S 3

//> using scala "3.3.6"

//> using dep "com.lihaoyi::mainargs:0.5.1"
//> using dep "com.lihaoyi::fastparse:3.0.0"
//> using dep "com.lihaoyi::os-lib:0.9.1"

import os.Path
import mainargs.*
import fastparse.*

// Split into paragraph, comments, and section markers.
trait Block
case class ReviewComment(comment: String) extends Block
case class DocSectionHeader(section: String) extends Block
case class PageBreak(pageNumber: Int, extraText: String) extends Block
case class DocPara(text: String) extends Block
type Blocks = Seq[Block]

object Parser {
  import NoWhitespace._

  def digits[_p: P] = P(CharsWhileIn("0-9"))
  def whitespace[_p: P] = P(CharsWhileIn(" \t"))
  def blockBreak[_p: P] = P((whitespace.? ~ ("\n" | "\r\n")).rep(2))
  def blockReviewComment[_p: P] =
    P(
      ("START" ~ " ".? ~ ("#".rep(1) ~/
        (!("END" ~ " ".? ~ "#".rep(1)) ~ AnyChar).rep).! ~
        "END" ~/ " ".? ~ "#".rep(1) ~/ (!blockBreak ~ AnyChar).rep)
    ).map(ReviewComment.apply)
  def normalReviewComment[_p: P] =
    P(("#".rep(1) ~/ (!blockBreak ~ AnyChar).rep).!).map(ReviewComment.apply)
  def appendixHdr[_p: P] =
    P("Appendix " ~/ (!blockBreak ~ AnyChar).rep).!.map(DocSectionHeader.apply)

  def docSectionHdr[_p: P] = P(
    (digits ~ ".").rep(1) ~ "  " ~/ (!blockBreak ~ AnyChar).rep
  ).!.map(DocSectionHeader.apply)
  def pageBreak[_p: P] = P(
    (!("\n" | "Expires") ~ AnyChar).rep ~ "Expires" ~ (!("\n" | "[P") ~ AnyChar).rep ~ "[Page " ~ digits.!.map(
      _.toInt
    ) ~/ "]\n" ~ "\f\n".? ~ (!"\n" ~ AnyChar).rep.!
  ).map { case (int, str) => PageBreak(int, str) }
  def docPara[_p: P] = P((!blockBreak ~ AnyChar).rep).!.map(DocPara.apply)

  def file[_p: P]: P[Seq[Block]] =
    P(
      Start ~ (blockReviewComment | normalReviewComment | docSectionHdr | appendixHdr | pageBreak | docPara)
        .rep(sep = blockBreak) ~ End
    )
}

// Output comment class.
case class Comment(
    sev: String,
    comment: String,
    page: Int,
    section: String,
    quotedPara: String
)
case class Rfc2119Para(text: String, page: Int, section: String)

def parseFile(draft: Path): Blocks =
  parse(os.read(draft), Parser.file(_)) match {
    case p: Parsed.Failure =>
      System.err.println(s"Failed to parse $draft:\n${p.trace().longMsg}");
      Seq()
    case p: Parsed.Success[Blocks] => p.value
  }

def extract2119(blocks: Seq[Block]) = {
  var curPage = 0
  var lastPara = ""
  var curSection = ""

  val rfc2119words =
    Seq("MUST", "SHOULD", "MAY", "SHALL", "RECOMMENDED", "REQUIRED", "OPTIONAL")

  blocks.flatMap {
    case PageBreak(pageNo, _) =>
      curPage = pageNo
      None
    case DocSectionHeader(header) =>
      curSection = header
      None
    case DocPara(text) =>
      if rfc2119words.exists(word => text.contains(word)) then
        Some(Rfc2119Para(text, curPage, curSection))
      else None

    case ReviewComment(comment) =>
      None
  }
}

def formatCommentsAdReview(rfc2119paras: Seq[Rfc2119Para]) =
  var blockNo = 0
  def formatComment(c: Rfc2119Para) =
    blockNo += 1
    s"($blockNo) p ${c.page}, sec ${c.section}\n\n" + c.text
  rfc2119paras.map(formatComment).mkString("", "\n\n", "\n")

def printStats(blocks: Blocks) = {
  println(s"Extraction stats:")
  println(s"  Review comments = ${blocks.count(_.isInstanceOf[ReviewComment])}")
  println(s"  Page break = ${blocks.count(_.isInstanceOf[PageBreak])}")
  println(s"  Doc paragraphs = ${blocks.count(_.isInstanceOf[DocPara])}")
  println(
    s"  Section headers = ${blocks.count(_.isInstanceOf[DocSectionHeader])}"
  )
  println("\n\n")
}

@main(doc =
  "Extracts review comments, inc section and paragraph.\n\n\n" +
    """|One line comments start with #, ##, or ###.
     |Multiline comments are 'START #/##/###' and 'END #/##/###.'""".stripMargin
)
def extract_2119_paras(
    @arg(doc = "Annotated text file")
    draft: String,
    @arg(doc = "Extraction stats (for debugging)")
    stats: Flag,
    @arg(doc = "Dump raw extracted blocks (for debugging)")
    `dump-blocks`: Flag
) = {
  System.out.println("Running")

  val draftPath = Path(draft)
  if (!draftPath.toIO.exists) {
    System.err.println(s"File '$draft' not found")
    System.exit(-1)
  }

  val blocks = parseFile(draftPath)

  if (`dump-blocks`.value) println(blocks.mkString("Blocks:\n", "\n", "\n\n"))
  if (stats.value) printStats(blocks)

  val comments = extract2119(blocks)
  val formattedComments =
    formatCommentsAdReview(comments)
  println(formattedComments)
}

// Hack to make main-args work with scala-cli.
ParserForMethods(this).runOrExit(args.toIndexedSeq)
