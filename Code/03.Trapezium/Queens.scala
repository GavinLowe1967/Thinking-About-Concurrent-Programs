package tacp.trapezium

import ox.scl._
import scala.collection.mutable.ArrayBuffer

/** Find solutions to the `n` queens problem. */
class Queens(n: Int){
  /** A solution or partial solution will be represented by an array `a`,
    * containing values in [0..n), where a(i) = j indicates a queen in row i,
    * column j.  A complete solution will be of size `n`. */
  type Solution = Array[Int]

  /** A collection of complete solutions. */
  type Solutions = ArrayBuffer[Solution]

  /** Is it possible to extend `a` by adding a queen in row `i`, column `j`? */
  private def canPlay(a: Solution, i: Int, j: Int): Boolean = {
    var ok = true; var ii = 0
    while(ii < i && ok){   // Consider queen in (ii, a(ii)).
      val diff = a(ii)-j // Column separation.
      if(diff == 0 || diff == ii-i || diff == i-ii) ok = false
      else ii += 1
    }
    ok
  }

  /** Extend the partial solution `a` in all possible ways, and add each
    * complete solution to `ab`. */
  private def extend(a: Solution, ab: Solutions): Unit = { 
    val i = a.length
    if(i == n) ab += a
    else for(j <- 0 until n; if canPlay(a, i, j)){
      // Extend partial solution `a` by playing in `(i,j)`.
      val b = a :+ j; extend(b, ab)
    }
  }

  /** Sequential algorithm. */
  def seqApply: Solutions = {
    val solns = new Solutions; extend(new Array[Int](0), solns); solns
  }

  /* For the concurrent solution, each task corresponds to finding all
   * completions of a partial solution containing two entries. */

  /** Channel from bag to workers. */
  private val toWorkers = new SyncChan[Solution]

  /** Channel from workers to collector. */ 
  private val toCollector = new SyncChan[Solutions]

  /** A single worker. */
  private def worker = thread{
    var solns = new Solutions
    repeat{ val a = toWorkers?(); extend(a, solns) }
    toCollector!solns
  }

  /** The bag that distributes the tasks. */
  private def bag = thread{
    for(j0 <- 0 until n; j1 <- (0 until j0-1) ++ (j0+2 until n)){
      val a = Array(j0,j1); toWorkers!a
    }
    toWorkers.close()
  }

  /** Variable to hold the final result. */
  private var result = new Solutions

  /** Thread that accumulates results. */
  private def collector(numWorkers: Int) = thread{
    for(_ <- 0 until numWorkers) result = result ++ toCollector?() 
  }

  def apply(numWorkers: Int): Solutions = {
    val workers = || (for(_ <- 0 until numWorkers) yield worker)
    run(bag || collector(numWorkers) || workers)
    result
  }
}

// =======================================================

object Queens{
  def main(args: Array[String]) = {
    // parse arguments
    var i = 0; var n = 8; var seq = false; var print = false; var test = false
    while(i < args.length) args(i) match{
      case "--seq" => seq = true; i += 1
      case "--print" => print = true; i += 1
      case "--test" => test = true; i += 1
      case st => 
        if(st.forall(_.isDigit)){ n = st.toInt; i += 1 }
        else{ println(s"Illegal argument: $st"); sys.exit() }
    }

    val qs = new Queens(n)
    if(test){ 
      val conc = qs.apply(8); val seq = qs.seqApply
      assert(conc.length == seq.length)
      for(s <- seq) assert(conc.exists(_.sameElements(s)))
    }
    else{
      val start = System.currentTimeMillis()
      val solns = if(seq) qs.seqApply else qs.apply(8)
      val end = System.currentTimeMillis()
      println(solns.length)
      if(print) for(s <- solns) println(s.mkString(","))
      println((end-start).toString+" ms")
    }
  }
}
