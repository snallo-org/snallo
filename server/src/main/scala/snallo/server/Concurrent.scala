package snallo.server

import java.util.concurrent.{CountDownLatch, LinkedBlockingQueue}

/** Small, thread-safe building blocks with telling names, in the style of
  * https://github.com/bjornregnell/snackomaten
  */
object Concurrent:

  /** Run `action` concurrently in a virtual thread. */
  def run(name: String)(action: => Unit): Thread =
    Thread.ofVirtual().name(name).start(() => action)

  /** First in, first out: what is put first is also taken first. */
  class MutableFifoSeq[A]:
    private val underlying = LinkedBlockingQueue[A]()
    def put(a: A): Unit = underlying.put(a)
    def takeOrWait(): A = underlying.take()

  /** Starts as false and can become true once. */
  class MutableLatch:
    private val underlying = CountDownLatch(1)
    def setTrue(): Unit = underlying.countDown()
    def isTrue: Boolean = underlying.getCount == 0
    def waitUntilTrue(): Unit = underlying.await()
