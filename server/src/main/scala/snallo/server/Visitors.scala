package snallo.server

import java.net.{Inet6Address, InetAddress}

/** Keeps count of what comes from each place on the internet, so that no one can use up the server or guess for ever.
  *
  * It is asked by the threads of Jetty and by the owner thread, so all methods are synchronized.
  *
  * @param now nanoseconds from a clock that never goes backwards
  */
class Visitors(maxConnections: Int, maxFailures: Int, failurePeriod: java.time.Duration, now: () => Long = () => System.nanoTime()):
  import Visitors.Place

  private var connections = Map.empty[Place, Set[ConnectionId]]
  private var failures = Map.empty[Place, Vector[Long]] // when they happened, oldest first

  /** False if there are too many connections from this place, or too many failed attempts to sign in lately. */
  def isWelcome(place: Place): Boolean = synchronized:
    connections.getOrElse(place, Set.empty).size < maxConnections && recentFailures(place).size < maxFailures

  /** False if it is not welcome, and is then not counted. */
  def enter(place: Place, id: ConnectionId): Boolean = synchronized:
    val isOk = isWelcome(place)
    if isOk then connections = connections.updatedWith(place)(ids => Some(ids.getOrElse(Set.empty) + id))
    isOk

  /** Can be called more than once for the same connection. */
  def leave(place: Place, id: ConnectionId): Unit = synchronized:
    connections = connections.updatedWith(place)(_.map(_ - id).filter(_.nonEmpty))

  /** Someone has failed to sign in or to use an invitation. False if it was one time too many. */
  def mayTryAgain(place: Place): Boolean = synchronized:
    failures = failures.updated(place, recentFailures(place) :+ now())
    failures(place).size < maxFailures

  /** Forgets old failures, so that they do not fill the memory. */
  def tidy(): Unit = synchronized:
    failures = failures.keys.map(p => p -> recentFailures(p)).filter(_._2.nonEmpty).toMap

  private def recentFailures(place: Place): Vector[Long] =
    failures.getOrElse(place, Vector.empty).filter(now() - _ < failurePeriod.toNanos)

object Visitors:
  /** Where a connection comes from: an IPv4 address, or the first half of an IPv6 address, since a single home or server
    * normally has all addresses that begin in the same way.
    */
  opaque type Place = String

  object Place:
    /** @param peer      the address at the other end of the connection
      * @param forwarded the header X-Forwarded-For, if we are behind a proxy that can be trusted. The last address in it is
      *                  the one that the proxy itself has seen. The others can be made up by anyone.
      */
    def of(peer: String, forwarded: Option[String]): Place =
      forwarded.flatMap(_.split(",").lastOption).flatMap(parse).orElse(parse(peer)).getOrElse(peer)

    /** None if it is not an address. Never asks the network. */
    private def parse(text: String): Option[Place] =
      try
        InetAddress.ofLiteral(text.trim) match
          case v6: Inet6Address => Some(v6.getAddress.take(8).map(b => f"$b%02x").mkString)
          case v4               => Some(v4.getHostAddress) // also an IPv4 address that is written as IPv6
      catch case _: IllegalArgumentException => None
