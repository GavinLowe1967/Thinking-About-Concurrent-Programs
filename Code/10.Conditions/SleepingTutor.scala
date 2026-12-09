package tacp.monitors

import ox.scl._

/** The trait for a Sleeping Tutor protocol. */
trait SleepingTutor{
  /** A tutor waits for students to arrive. */
  def tutorWait(): Unit

  /** A student arrives and waits for the tutorial. */
  def arrive(): Unit
  
  /** A student receives a tutorial. */
  def receiveTute(): Unit

  /** A tutor ends the tutorial. */
  def endTeach(): Unit
}

// =======================================================

import scala.util.Random

/** A simulation of the sleeping tutor example. */
object SleepingTutorSimulation{
  private val st: SleepingTutor = new SleepingTutorMonitor

  def student(me: String) = thread("Student"+me){
    while(true){
      Thread.sleep(Random.nextInt(2000))
      println("Student "+me+" arrives")
      st.arrive()
      println("Student "+me+" ready for tutorial")
      st.receiveTute()
      println("Student "+me+" leaves")
    }
  }

  def tutor = thread("Tutor"){
    while(true){
      println("Tutor waiting for students")
      st.tutorWait()
      println("Tutor starts to teach")
      Thread.sleep(1000)
      println("Tutor ends tutorial")
      st.endTeach()
      Thread.sleep(1000)
    }
  }

  def system = tutor || student("Alice") || student("Bob")

  def main(args: Array[String]) = run(system)
}

// =======================================================

/** An implementation using an SCL monitor. */
class SleepingTutorMonitor extends SleepingTutor{
  private var waiting = 0 // Number of students waiting.
  private var tutees = 0 // Number of students being taught.

  private val lock = new Lock

  /** Condition for tutor to wait on until two students have arrived. */
  private val tutorialStart = lock.newCondition

  /** Condition for student to wait on, either until other student has
    * arrived, or until tutorial has finished. */
  private val studentWait = lock.newCondition

  /** A tutor waits for students to arrive. */
  def tutorWait() = lock.mutex{
    tutorialStart.await(tutees == 2)  // Wait for students (1).
  }

  /** A student arrives and waits for the tutorial. */
  def arrive() = lock.mutex{
    if(waiting == 0){ // First student to arrive.
      waiting += 1
      studentWait.await() // Wait for second student (2).
      assert(waiting == 1 && tutees == 1)
      waiting = 0; tutees = 2; tutorialStart.signal() // Wake up tutor at (1).
    }
    else{ // Second student to arrive.
      assert(tutees == 0)
      tutees += 1; studentWait.signal() // Wake up other student at (2).
    }
  }

  /** A student receives a tutorial. */
  def receiveTute() = lock.mutex{
    studentWait.await(tutees == 0) // Wait for tute to finish (3).
  }

  /** A tutor ends the tutorial. */
  def endTeach() = lock.mutex{
    tutees = 0; studentWait.signalAll() // Wake up the students at (3).
  }
}

// =======================================================

/** An implementation using semaphores. */
class SleepingTutorSemaphore extends SleepingTutor{
  private var waiting = 0 // Number of students waiting.
  private var tutees = 0 // Number of students being taught.

  /** Semaphore to enfoce mutual exclusion on the shared variables. */
  private val mutex = new MutexSemaphore

  /** Semaphore to signal to the tutor that both students have arrived. */
  private val tutorialStart = new SignallingSemaphore

  /** Semaphore to signal to the students that the tutorial has ended. */
  private val tutorialEnd = new SignallingSemaphore

  /** Semaphore to signal to the first student that the tutorial is about to
    * start. */
  private val studentWait = new SignallingSemaphore

  // Note: it is tempting to try to combine the latter two semaphores into a
  // single one.  However, this can lead to a signal being mis-directed
  // towards a student on the next iteration of the protocol.

  /** A tutor waits for students to arrive. */
  def tutorWait() = {
    tutorialStart.down()  // Wait for tutees (1).
    assert(tutees == 2)
    mutex.up() // Last student left mutex down
  }

  /** A student arrives and waits for the tutorial. */
  def arrive() = {
    mutex.down()
    if(waiting == 0){ // First student to arrive.
      waiting = 1
      mutex.up(); studentWait.down() // Wait for signal (2).
      assert(waiting == 1 && tutees == 1)
      waiting = 0; tutees = 2
      tutorialStart.up() // Wake up tutor at (1).
    }
    else{ // second student to arrive
      assert(tutees == 0); tutees = 1
      studentWait.up() // Wake up other student at (2).
    }
  }

  /** A student receives a tutorial. */
  def receiveTute() = {
    tutorialEnd.down() // Wait for tute to finish (3).
    tutees -= 1
    if(tutees == 1) tutorialEnd.up() // Wake up partner at (3).
    else mutex.up()
  }

  /** A tutor ends the tutorial. */
  def endTeach() = {
    mutex.down()
    tutorialEnd.up() // Signal to student at (3).
  }
}

// ==================================================================

object SleepingTutorTest{
  val reps = 1000 // Number of tests to run.
  val iters = 1000 // Number of iterations per run.

  // Events for logging
  abstract class LogEvent
  case object StudentArrives extends LogEvent
  case object TutorTeaches extends LogEvent
  case object TutorEnds extends LogEvent
  case object StudentLeaves extends LogEvent

  def student(me: Int, st: SleepingTutor, log: Log[LogEvent])
  = thread("Student"+me){
    for(_ <- 0 until iters){
      log.add(me, StudentArrives); st.arrive()
      st.receiveTute(); log.add(me, StudentLeaves)
    }
  }

  def tutor(me: Int, st: SleepingTutor, log: Log[LogEvent]) = thread("Tutor"){
    for(_ <- 0 until iters){
      st.tutorWait(); log.add(me, TutorTeaches)
      log.add(me, TutorEnds); st.endTeach()
    }
  }
  /** Check the log from a run. */
  def checkLog(events: Array[LogEvent]): Boolean = {
    // Number of students present; is the tutor teaching?
    var students = 0; var teaching = false
    assert(events.length == 6*iters)
    for(i <- 0 until events.length) events(i) match{
      case StudentArrives => students += 1; assert(students <= 2)
      case TutorTeaches =>
        // Requirement 1: the tutor starts to teach only after both students
        // have arrived.
        assert(!teaching)
        if(students != 2) return false else teaching = true
      case TutorEnds => assert(teaching); teaching = false
      case StudentLeaves =>
        // Requirement 2: Students leave only after the tutor ends the
        // tutorial.
        assert(students >= 1)
        if(teaching) return false else students -= 1
    }
    true
  }

  /** Run a single test. */
  def runTest(stType: String) = {
    val st =
      if(stType == "monitor") new SleepingTutorMonitor
      else if(stType == "semaphore") new SleepingTutorSemaphore
      else sys.error(stType)
    val log = new Log[LogEvent](3)
    run(tutor(0, st, log) || student(1, st, log) || student(2, st, log))
    if(!checkLog(log.get)){ println(log.get.mkString("\n")); sys.exit() }
  }

  def main(args: Array[String]) = {
    // Parse command-line argument
    var stType = "monitor"
    if(args.nonEmpty) args(0) match{
      case "--monitor" => stType = "monitor"
      case "--semaphore" => stType = "semaphore"
    }

    for(i <- 0 until reps){ runTest(stType); if(i%10 == 0) print(".") }
    println()
  }
}
