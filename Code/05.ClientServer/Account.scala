package tacp.clientServer

import ox.scl._
import scala.collection.mutable.Queue

/** A bank account, implemented using a client-server architecture. */
class Account{
  /** Messages sent to the server. */
  private trait Message

  /** A message representing a credit of value. */
  private case class Credit(value: Int) extends Message

  /** A message representing an attempted debit of value; reply is a reply
    * channel. */
  private case class TryDebit(value: Int, reply: Chan[Boolean]) extends Message

  /** A message representing a debit of value (which might block); reply is a
    * reply channel. */
  private case class Debit(value: Int, reply: Chan[Unit]) extends Message

  /** Channel from clients to the server. */
  private val toServer = new SyncChan[Message]

  /** Credit the account with value. */
  def credit(value: Int): Unit = {
    require(value >= 0); toServer!Credit(value)
  }

  /** Try to debit the account by value.  Return true if successful. */
  def tryDebit(value: Int): Boolean = {
    require(value >= 0)
    val reply = new OnePlaceBuffChan[Boolean]
    toServer!TryDebit(value, reply)
    reply?()
  }

  /** Debit the account by value.  Blocks until sufficient funds are
    * available. */
  def debit(value: Int): Unit = {
    require(value >= 0)
    val reply = new OnePlaceBuffChan[Unit]
    toServer!Debit(value, reply)
    reply?()
  }

  def shutdown() = toServer.endOfStream()

  /** The server. */
  private def server = thread{
    val queue = new Queue[Debit] // Queue of blocked debits.
    var balance = 0
    repeat{
      toServer?() match{
        case Credit(value) => 
          balance += value
          // Try to release blocked debits.
          while(queue.nonEmpty && queue.head.value <= balance){
            val Debit(v, reply) = queue.dequeue(); balance -= v; reply!()
          }

        case TryDebit(value, reply) => 
          if(value <= balance){ balance -= value; reply!true } else reply!false

        case deb @ Debit(value, reply) => 
          if(value <= balance){ balance -= value; reply!() } 
          else queue.enqueue(deb) // Operation blocked. 
      }
    }
  }

  fork(server)
}

// =======================================================

/** Linearizability tester for an Account. */
object AccountTest{
  var iters = 20  // Number of iterations by each worker
  val MaxVal = 20 // Maximum value credited or debited by each transaction.
  val p = 6       // Number of workers.

  type S = Int // The type of specifications.

  /* Operations on sequential specifications. */
  def seqCredit(value: Int)(balance: S) = ((), balance+value)
  def seqTryDebit(value: Int)(balance: S) = 
    if(value <= balance) (true, balance-value) else (false, balance)
  def seqDebit(value: Int)(balance: S) = {
    require(value <= balance); ((), balance-value)
  }

  /** A worker.  Those with even identities only perform credits; those with odd
    * identities only perform debits.  */
  def worker(me: Int, log: LinearizabilityLog[S, Account]) = {
    val random = new scala.util.Random
    for(i <- 0 until iters){
      val value = random.nextInt(MaxVal)
      if(me%2 == 0) log(_.credit(value), s"credit($value)", seqCredit(value))
      else random.nextInt(2) match{
        case 0 => log(_.tryDebit(value), s"tryDebit($value)", seqTryDebit(value))
        case 1 => log(_.debit(value), s"debit($value)", seqDebit(value))
      }
    }
    if(me == 0){
      // Perform a large final credit, to unblock any blocked debits.
      val value = iters*MaxVal*p/2 // >= all previous debits.
      log(_.credit(value), s"credit($value)", seqCredit(value))
    }
  }

  /** Perform a single test. */
  def doTest() = {
    val account = new Account
    val tester = LinearizabilityTester[S,Account](0, account, p, worker)
    if(tester() <= 0) sys.exit()
    account.shutdown()
  }

  def main(args: Array[String]) = {
    for(i <- 0 until 5000){ doTest(); if(i%50 == 0) print(".") }
    println()
  }
}
