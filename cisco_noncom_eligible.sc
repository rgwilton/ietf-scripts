#!/usr/bin/env -S scala-cli shebang -S 3

//> using scala "3.7.1"

//> using dep "net.ruippeixotog::scala-scraper:3.1.0"

import java.text.Normalizer
import net.ruippeixotog.scalascraper.browser.JsoupBrowser
import net.ruippeixotog.scalascraper.dsl.DSL._
import net.ruippeixotog.scalascraper.dsl.DSL.Extract._
import net.ruippeixotog.scalascraper.dsl.DSL.Parse._

def ciscoNoncomEligible(
    debug: Boolean = false
): Unit = {
  println("Analyzing Cisco attendee eligibility for nomcom...")

  val browser = JsoupBrowser()

  // Last 5 IETF meetings (IETF 122 is the most recent)
  val meetings = Seq(122, 121, 120, 119, 118)

  // Helper function to normalize strings by removing accents
  def normalizeString(str: String): String = {
    Normalizer
      .normalize(str, Normalizer.Form.NFD)
      .replaceAll("\\p{InCombiningDiacriticalMarks}+", "")
      .toLowerCase
  }

  case class Attendee(
      firstName: String,
      lastName: String,
      org: String,
      country: String,
      inPerson: Boolean,
      meeting: Int
  )

  // Fetch attendees for each of the last 5 meetings
  val allAttendees = meetings.flatMap { meetingNum =>
    try {
      println(s"Fetching attendees for IETF $meetingNum...")
      val doc =
        browser.get(s"https://registration.ietf.org/$meetingNum/participants/")
      val rows = doc >> elementList("div div table tbody tr")

      val attendees = for row <- rows yield
        val cols = row >> elementList("tr td")
        val lastName = cols(0).ownText
        val firstName = cols(1).ownText
        val org = cols(2).ownText
        val country = cols(3).ownText
        val regType = cols(4).ownText
        Attendee(
          firstName,
          lastName,
          org,
          country,
          regType == "Onsite",
          meetingNum
        )

      if (debug) {
        println(s"Found ${attendees.length} attendees for IETF $meetingNum")
      }
      attendees
    } catch {
      case e: Exception =>
        println(
          s"Warning: Could not fetch data for IETF $meetingNum: ${e.getMessage}"
        )
        Seq.empty[Attendee]
    }
  }

  // Filter attendees by company name containing "cisco" (case insensitive)
  val ciscoAttendees = allAttendees.filter(attendee =>
    normalizeString(attendee.org).contains("cisco")
  )

  // Get attendees from IETF 122 who are with Cisco (current employees)
  val currentCiscoEmployees = ciscoAttendees
    .filter(_.meeting == 122)
    .map(attendee =>
      normalizeString(s"${attendee.firstName} ${attendee.lastName}")
    )
    .toSet

  // Get attendees from IETF 122 who are NOT with Cisco (left Cisco)
  val ietf122NonCiscoAttendees = allAttendees
    .filter(_.meeting == 122)
    .filterNot(attendee => normalizeString(attendee.org).contains("cisco"))
    .map(attendee =>
      normalizeString(s"${attendee.firstName} ${attendee.lastName}")
    )
    .toSet

  if (debug) {
    println(
      s"Found ${ciscoAttendees.length} total Cisco attendees across all meetings"
    )
    println(
      s"Found ${currentCiscoEmployees.size} current Cisco employees at IETF 122"
    )
    println(
      s"Found ${ietf122NonCiscoAttendees.size} attendees at IETF 122 with non-Cisco companies"
    )
    ciscoAttendees.groupBy(_.meeting).foreach { case (meeting, attendees) =>
      println(s"  IETF $meeting: ${attendees.length} Cisco attendees")
    }
  }

  // Track attendance for each unique Cisco employee (by normalized name)
  case class CiscoEmployee(firstName: String, lastName: String):
    override def toString(): String = s"$firstName $lastName"
    def normalizedName: String = normalizeString(s"$firstName $lastName")

  val attendanceTracker =
    scala.collection.mutable.Map[String, (CiscoEmployee, Set[Int])]()

  // First pass: track all attendees with Cisco across all meetings
  for attendee <- ciscoAttendees do
    val employee = CiscoEmployee(attendee.firstName, attendee.lastName)
    val normalizedName = employee.normalizedName

    val (existingEmployee, currentMeetings) = attendanceTracker.getOrElse(
      normalizedName,
      (employee, Set.empty[Int])
    )
    attendanceTracker(normalizedName) =
      (existingEmployee, currentMeetings + attendee.meeting)

  // Filter to only include people who:
  // 1. Attended at least 3 meetings with Cisco, AND
  // 2. Either didn't attend IETF 122, OR attended IETF 122 with Cisco
  // Exclude people who attended IETF 122 with a non-Cisco company (they've left Cisco)
  val eligibleAttendanceTracker = attendanceTracker.filter {
    case (normalizedName, (employee, meetingsAttended)) =>
      val hasMinimumAttendance = meetingsAttended.size >= 3
      val attendedIetf122WithNonCisco =
        ietf122NonCiscoAttendees.contains(normalizedName)

      hasMinimumAttendance && !attendedIetf122WithNonCisco
  }

  if (debug) {
    for (normalizedName, (employee, meetingsAttended)) <-
        attendanceTracker.toSeq.sortBy(
          _._2._1.lastName
        )
    do
      val hasMinimumAttendance = meetingsAttended.size >= 3
      val attendedIetf122WithCisco =
        currentCiscoEmployees.contains(normalizedName)
      val attendedIetf122WithNonCisco =
        ietf122NonCiscoAttendees.contains(normalizedName)
      val isEligible = hasMinimumAttendance && !attendedIetf122WithNonCisco

      val attendedMeetings = meetingsAttended.toSeq.sorted.mkString(", ")
      val status =
        if isEligible then "ELIGIBLE"
        else if attendedIetf122WithNonCisco then
          "LEFT CISCO (attended 122 with non-Cisco)"
        else "INSUFFICIENT ATTENDANCE"
      println(
        s"${employee.firstName} ${employee.lastName}: $attendedMeetings (${meetingsAttended.size}/5) - $status"
      )
  }

  // Find employees who attended at least 3 of the last 5 meetings and are current Cisco employees
  val eligibleEmployees = eligibleAttendanceTracker.toSeq
    .sortBy(_._2._1.lastName)

  // Report results
  println(
    s"\nCisco employees eligible for nomcom (attended >= 3 of last 5 meetings & still with Cisco):"
  )
  println("=" * 85)

  if eligibleEmployees.isEmpty then
    println("No Cisco employees met the attendance criteria.")
  else
    for (normalizedName, (employee, meetingsAttended)) <- eligibleEmployees do
      val attendedMeetings = meetingsAttended.toSeq.sorted.mkString(", ")
      println(
        s"${employee.firstName} ${employee.lastName} (attended IETF: $attendedMeetings)"
      )

  println(s"\nTotal eligible: ${eligibleEmployees.length}")

  if (debug) {
    println("\nDetailed breakdown (all attendees):")
    println("-" * 50)
    // This debug output is now handled in the filtering section above
  }
}

// Parse command line arguments and run the function
val debugFlag = args.contains("--debug")
ciscoNoncomEligible(debug = debugFlag)
