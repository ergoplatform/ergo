package org.ergoplatform.nodeView.state

import java.nio.file.{Files, Paths}
import org.scalatest.matchers.should.Matchers
import org.scalatest.propspec.AnyPropSpec
import scala.sys.process.Process

/** The two consensus paths share epoch seeding so future vote changes affect them together. */
class SharedEpochInitializerSpec extends AnyPropSpec with Matchers {
  property("the compiled state transition and recovery both call the shared epoch initializer") {
    val executable = if (scala.util.Properties.isWin) "javap.exe" else "javap"
    val javaHome = Paths.get(System.getProperty("java.home"))
    val javap = Seq(
      javaHome.resolve("bin").resolve(executable),
      Option(javaHome.getParent).map(_.resolve("bin").resolve(executable)).getOrElse(javaHome)
    ).find(Files.isRegularFile(_)).getOrElse(
      throw new IllegalStateException(s"A JDK with $executable is required")
    )
    val classes = Paths.get(classOf[ErgoStateContext].getProtectionDomain.getCodeSource.getLocation.toURI)
    for (owner <- Seq(classOf[ErgoStateContext].getName, ErgoStateContext.getClass.getName)) {
      val instructions = Process(Seq(javap.toString, "-c", "-p", "-classpath", classes.toString, owner)).!!
      val calls = instructions.split("\n").filter(_.contains("invoke"))
      withClue(owner + " must delegate epoch initialization: ") {
        calls.exists(_.contains("/VotingData$.fromEpochHeader:")) shouldBe true
      }
    }
  }
}
