package tacp.clientServer

import ox.scl._

/** A bank account, implemented using a client-server architecture. */
object Account{
  /** Messages sent to the server. */
  private trait Message

  /** A message representing a credit of value. */
  private case class Credit(value: Int) extends Message

  /** A message representing an attempted debit of value; reply is a reply
    * channel. */
  private case class TryDebit(value: Int, reply: Chan[Boolean]) extends Message

  /** Channel from clients to the server. */
  private val toServer = new SyncChan[Message]

  /** Credit the account with value. */
  def credit(value: Int): Unit = toServer!Credit(value)

  /** Try to debit the account by value.  Return true if successful. */
  def tryDebit(value: Int): Boolean = {
    val reply = new OnePlaceBuffChan[Boolean]
    toServer!TryDebit(value, reply)
    reply?()
  }

  /** The server. */
  private def server = thread{
    var balance = 0
    repeat{
      toServer?() match{
        case Credit(value) => balance += value

        case TryDebit(value, reply) => 
          if(value <= balance){ balance -= value; reply!true} else reply!false
      }
    }
  }

  fork(server)
}
