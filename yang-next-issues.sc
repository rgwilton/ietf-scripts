#!/usr/bin/env -S scala-cli shebang -S 3

//> using scala "3.4.2"

//> using dep "com.lihaoyi::mainargs:0.5.4"
//> using dep "com.lihaoyi::fastparse:3.0.0"
//> using dep "com.lihaoyi::os-lib:0.9.1"
//> using dep "com.lihaoyi::upickle:3.3.1"
//> using dep "com.lihaoyi::ujson:3.3.1"
//> using dep "com.lihaoyi::requests:0.9.0"
//> using dep "com.typesafe.scala-logging::scala-logging:3.9.5"
//> using dep "org.apache.logging.log4j:log4j-core:2.23.1"
//> using dep "ch.qos.logback:logback-classic:1.5.6"
//> using dep "org.apache.poi:poi-ooxml:5.2.5"
import org.apache.commons.math3.complex.Complex

import os.Path
import mainargs.*
import fastparse.*
import upickle.default._

case class Label(
    id: Int,
    node_id: String,
    url: String,
    name: String,
    color: String,
    default: Boolean,
    description: String
) derives ReadWriter

case class Issue(
    number: Int,
    url: String,
    title: String,
    body: String,
    labels: Seq[Label] = Seq.empty,
    state: String,
    assignee: String,
    comments: Int,
    created_at: String,
    updated_at: String
) derives ReadWriter

val log = org.slf4j.LoggerFactory.getLogger("yang-next-issues")

enum Importance:
  case Low, Medium, High, Unknown
def getImportance(issue: Issue): Importance =
  if issue.labels.exists(_.name == "importance-high") then Importance.High
  else if issue.labels.exists(_.name == "importance-med") then Importance.Medium
  else if issue.labels.exists(_.name == "importance-low") then Importance.Low
  else Importance.Unknown

enum BackwardsCompatibility:
  case Low, Medium, High, Unknown
def getBackwardsCompatibility(issue: Issue): BackwardsCompatibility =
  if issue.labels.exists(_.name == "backcompat-high") then
    BackwardsCompatibility.High
  else if issue.labels.exists(_.name == "backcompat-med") then
    BackwardsCompatibility.Medium
  else if issue.labels.exists(_.name == "backcompat-low") then
    BackwardsCompatibility.Low
  else BackwardsCompatibility.Unknown

enum Complexity:
  case Low, Medium, High, Unknown
def getComplexity(issue: Issue): Complexity =
  if issue.labels.exists(_.name == "complexity-high") then Complexity.High
  else if issue.labels.exists(_.name == "complexity-med") then Complexity.Medium
  else if issue.labels.exists(_.name == "complexity-low") then Complexity.Low
  else Complexity.Unknown

def getNextIssues(url: String): Seq[Issue] =
  log.debug(s"Reading next page of issues from github using: $url")
  val r = requests.get(url)
  val issues = read[Seq[Issue]](r.text())
  r.headers.get("link") match
    case Some(links) =>
      issues ++ links.head.split(",").map(_.split(";")).flatMap {
        case Array(url, rel) if rel.contains("next") =>
          val link = url.trim.replace("<", "").replace(">", "")
          getNextIssues(link)
        case _ =>
          Seq.empty
      }
    case None => issues

def issuesToXls(issues: Seq[Issue]): Unit = {
  log.debug("Converting issues to XLS")
  val xls = os.pwd / "yang-next-issues.xlsx"
  val wb = new org.apache.poi.xssf.usermodel.XSSFWorkbook()
  val sheet = wb.createSheet("Issues")
  val header = sheet.createRow(0)
  header.createCell(0).setCellValue("Issue Number")
  header.createCell(1).setCellValue("URL")
  header.createCell(2).setCellValue("Title")
  header.createCell(3).setCellValue("Body")
  header.createCell(4).setCellValue("Labels")
  header.createCell(5).setCellValue("Importance")
  header.createCell(6).setCellValue("Complexity")
  header.createCell(7).setCellValue("Backwards Compatibility")
  header.createCell(8).setCellValue("State")
  header.createCell(9).setCellValue("Assignee")
  header.createCell(10).setCellValue("Comments")
  header.createCell(11).setCellValue("Created At")
  issues.zipWithIndex.foreach { case (issue, i) =>
    val row = sheet.createRow(i + 1)
    row.createCell(0).setCellValue(issue.number)
    row.createCell(1).setCellValue(issue.url)
    row.createCell(2).setCellValue(issue.title)
    row.createCell(3).setCellValue(issue.body)
    row.createCell(4).setCellValue(issue.labels.map(_.name).mkString(","))
    row.createCell(5).setCellValue(getImportance(issue).toString)
    row.createCell(6).setCellValue(getComplexity(issue).toString)
    row.createCell(7).setCellValue(getBackwardsCompatibility(issue).toString)
    row.createCell(8).setCellValue(issue.state)
    row.createCell(9).setCellValue(issue.assignee)
    row.createCell(10).setCellValue(issue.comments)
    row.createCell(11).setCellValue(issue.created_at)
  }
  wb.write(os.write.outputStream(xls))
}

@main(doc = """Converts YANG Next Issues into XLS""".stripMargin)
def yangNextIssues() = {
  log.debug("Started")
  val outputFile = os.pwd / "yang-next-issues.json"

  if !os.exists(outputFile) then
    val remotePath = "https://api.github.com/repos/netmod-wg/yang-next/issues"
    log.info(s"Reading all issues from github: $remotePath")
    val issues = getNextIssues(remotePath)
    log.info(s"Found ${issues.size} issues")
    os.write.over(outputFile, write(issues, indent = 2))
    os.write.append(outputFile, "\n")

  val issues = read[Seq[Issue]](os.read(outputFile))
  issuesToXls(issues)
}

// Hack to make main-args work with scala-cli.
ParserForMethods(this).runOrExit(args.toIndexedSeq)
