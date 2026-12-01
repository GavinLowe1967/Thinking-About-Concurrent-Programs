package tacp.dataParallel

import ox.scl._
import scala.math.Ordering.Implicits._
import scala.collection.mutable.{Map,HashMap}

/** The superclass of the concurrent and sequential algorithm classes.  This
  * is a convenient place for common code. */
abstract class LargestComponent(image: Array[Array[Int]]){
  val Height = image.length; require(Height > 0)
  val Width = image(0).length; require(image.forall(_.length == Width))

  /** An index, giving the coordinates of a value. */
  type Index = (Int,Int)

  type IndexArray = Array[Array[Index]]

  /** The smallest index (in indexes) of (r,c) and its same-colour
    * neighbours. */
  protected def smallestNeighbourIndex(indexes: IndexArray, r: Int, c: Int)
      : Index = {
    var minIx = indexes(r)(c)
    for((r1,c1) <- List((r-1,c), (r+1,c), (r,c-1), (r,c+1)))
      if(r1 >= 0 && r1 < Height && c1 >= 0 && c1 < Width && 
          image(r)(c) == image(r1)(c1) && indexes(r1)(c1) < minIx)
        minIx = indexes(r1)(c1)
    minIx
  }

  /** Print a matrix of Indexes. */
  protected def printIndexes(indexes: IndexArray) = 
    for(r <- 0 until Height){
      for(c <- 0 until Width) print(indexes(r)(c).toString+"\t")
      println()
    }

  /** Maps, mapping each Index to its count within part of the IndexArray. */
  protected type IndexCount = Map[Index,Int]

  /** Return the minimum index in the largest connected component, and the size
    * of that component.  In the case of equal size largest components, return
    * the one with the smaller minimum index. */
  def apply(): (Index, Int)
}

// =======================================================

/** Concurrent program to find the largest connected component in an image. 
  * @param image the image to be worked on.  In the range of the array, each
  * value represents a different colour.*/
class ConcLargestComponent(image: Array[Array[Int]], p: Int) 
    extends LargestComponent(image){

  // ========= Stage 1.

  /** Combining barrier, used in stage 1 for coordination and deciding
    * termination. */
  private val barrier1 = new OrBarrier(p)

  /** Arrays that hold the indexes on alternate rounds. */
  private val indexes0, indexes1 = Array.ofDim[Index](Height,Width)

  /** Run stage 1.  Return the resulting IndexArray.*/
  private def stage1(id: Int, start: Int, end: Int): IndexArray = {
    for(r <- start until end; c <- 0 until Width) indexes0(r)(c) = (r,c)
    barrier1.sync(id, false) // dummy argument, or use a separate barrier
    var lastIndexes = indexes0; var theseIndexes = indexes1
    var done = false

    while(!done){
      var change = false // have we seen a change on this round?
        // Update my share of theseIndexes based on lastIndexes
      for(r <- start until end; c <- 0 until Width){
        // Find minimum index between (r,c) and its neighbours
        val minIx = smallestNeighbourIndex(lastIndexes, r, c)
        theseIndexes(r)(c) = minIx
        if(minIx != lastIndexes(r)(c)) change = true
      }
      // Sync with others; set done = true if no thread saw any change.
      done = ! barrier1.sync(id, change)
      // Swap theseIndexes and lastIndexes for the next round.
      if(!done){
        val t = theseIndexes; theseIndexes = lastIndexes; lastIndexes = t
      }
    } // end of while(!done)
    theseIndexes
  }

  // ========= Stage 2
  /** Merge counts1 and counts2. */
  private def merge(ic1: IndexCount, ic2: IndexCount) = {
    for((ix,n) <- ic2) ic1 += ix -> (n+ic1.getOrElse(ix,0)) 
  }
  // private def merge(counts1: IndexCount, counts2: IndexCount): IndexCount = {
  //   val counts = counts1.clone
  //   for((ix,n) <- counts2) counts += ix -> (n+counts.getOrElse(ix,0)) 
  //   counts
  // }

  /** Each workers counts on successive rounds. */
  private val counts = new Array[IndexCount](p)
  // private val counts1, counts2 = new Array[IndexCount](p)

  /** Combining barrier for stage 2. */
  private val barrier2 = new Barrier(p)

  /** Variable that holds the final result. */
  private var result: (Index, Int) = null

  private def stage2(me: Int, start: Int, end: Int, theseIndexes: IndexArray) = {
    // Build up counts for rows start to end in a map.
    val map = new scala.collection.mutable.HashMap[Index,Int]
    for(r <- start until end; c <- 0 until Width){
      val ix = theseIndexes(r)(c)
      map += ix -> (map.getOrElse(ix, 0)+1)
    }
    // Merge the workers' myCounts arrays.
    counts(me) = map; barrier2.sync(me)
    var r = 0; var gap = 1 //; var oldCounts = counts1; var newCounts = counts2
    // Inv: for each i that is a multiple of 2*gap, counts(i) = the merge of
    // the maps for workers [i..i+gap).
    while(gap < p){
      if(me%(2*gap) == 0){
        if(me+gap < p) merge(counts(me), counts(me+gap))
        // newCounts(me) =
        //   if(me+gap < p) merge(oldCounts(me), oldCounts(me+gap)) 
        //   else oldCounts(me)
      }
      r += 1; gap += gap
      //if(gap < p){ val t = oldCounts; oldCounts = newCounts; newCounts = t }
      barrier2.sync(me)
    }
    // worker(0) writes final result to result variable.
    // if(id == 0) result = counts(0).maxBy{ case(ix,c) => c }
    // Version for testing: largest index to break ties.
    if(me == 0) result = counts(0).maxBy{ case(ix,c) => (c,ix) }
    // if(me == 0) result = newCounts(0).maxBy{ case(ix,c) => (c,ix) }
  }

  /** A worker responsible for rows [start..end) where start = id*height, end =
    * (id+1)*height.  This worker may also read rows start-1 (if start > 0)
    * and end (if end < Height). */
  private def worker(id: Int) = thread("worker"+id){
    // Initialise my share of the indexes in indexes0
    val start = id*Height/p; val end = (id+1)*Height/p
    val theseIndexes = stage1(id, start, end)
    // Build up counts, and merge them.
    stage2(id, start, end, theseIndexes)
  } // end of worker


  /** Find the size of the largest connected component using p workers. */
  def apply(): (Index, Int) = {
    run(|| (for(i <- 0 until p) yield worker(i)))
    result
  }
}

// =======================================================

class SeqLargestComponent(image: Array[Array[Int]])
    extends LargestComponent(image){

  private def stage1: IndexArray = {
    // PART 1
    var lastIndexes = Array.tabulate(Height, Width){ case (r,c) => (r,c) }
    var theseIndexes = Array.ofDim[Index](Height, Width)
    var done = false
    while(!done){
      done = true
      for(r <- 0 until Height; c <- 0 until Width){
        // Find minimum index between (r,c) and its neighbours
        val minIx = smallestNeighbourIndex(lastIndexes, r, c)
        theseIndexes(r)(c) = minIx
        if(minIx != lastIndexes(r)(c)) done = false
      }
      if(!done){ // swap
        val t = theseIndexes; theseIndexes = lastIndexes; lastIndexes = t
      }
    }
    theseIndexes
  }

  private def getCounts(indexes: IndexArray): IndexCount = {
    val counts = new HashMap[Index,Int]
    for(r <- 0 until Height; c <- 0 until Width){
      val ix = indexes(r)(c)
      counts += ix -> (counts.getOrElse(ix, 0)+1)
    }
    counts
  }

  private def stage2(indexes: IndexArray): (Index,Int) = {
    val map = getCounts(indexes)
    map.maxBy(_._2)
    // // PART 2
    // val allIndexes = indexes.flatten.sorted // All indexes, in order
    // val size = Height*Width; assert(allIndexes.length == size)
    // // Index with most occurrences so far, and its count
    // var maxCount = -1; var maxIndex = (-1,-1); var i = 0
    // while(i < size){
    //   // Count occurrences of allIndexes(i)
    //   var j = i+1; while(j < size && allIndexes(j) == allIndexes(i)) j += 1
    //   val count = j-i
    //   if(count >= maxCount){ maxCount = count; maxIndex = allIndexes(i) }
    //   i = j
    // }
    // (maxIndex, maxCount)
  }

  def getMap: Map[Index,Int] = getCounts(stage1)

  def apply(): (Index, Int) = {
    val theseIndexes = stage1
    stage2(theseIndexes)
  }
}

// =======================================================

import scala.util.Random

/** Test harness, comparing the concurrent algorithm against the sequential
  * one. */
object LargestComponentTest{
  /** Run a single test. */
  def doTest() = {
    // Note: the sequential and concurrent implementations should give the
    // same count; but they might give different indexes in the case of ties.
    // We therefore extract the map from the sequential implementation, and
    // check that the concurrent result is compatible with it.
    val p = 2+Random.nextInt(10) // # threads
    val Height = p*(Random.nextInt(6))+1+Random.nextInt(10) // # rows
    val Width = 1+Random.nextInt(20)
    val colours = 2+Random.nextInt(2)
    // Generate and print random image
    val image = Array.fill(Height,Width)(Random.nextInt(colours))
    // Run the algorithm
    val seqMap = new SeqLargestComponent(image).getMap
    val concResult@(cIx,cm) = new ConcLargestComponent(image, p)()
    val seqResult@(sIx,sm) = seqMap.maxBy(_._2)
    if(sm != cm || seqMap(cIx) != cm){
      for(r <- 0 until Height){ 
        for(c <- 0 until Width) print(image(r)(c)); println()
      }
      println(s"seqResult = $seqResult; concResult = $concResult")
      sys.exit()
    }
  }

  def main(args: Array[String]) = {
    for(i <- 0 until 1000){ doTest(); if(i%10 == 0) print(".") }
    println()
  }
}
