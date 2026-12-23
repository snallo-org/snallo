package snallo.server

import java.time.Duration

class VisitorsSuite extends munit.FunSuite:
  import Visitors.Place

  test("tooManyConnections: a connection is counted once, and leaving twice does no harm"):
    val visitors = Visitors(maxConnections = 2, maxFailures = 1, failurePeriod = Duration.ofMinutes(1))
    val (here, there) = (Place.of("192.0.2.1", None), Place.of("192.0.2.2", None))
    assert(visitors.enter(here, ConnectionId(1)))
    assert(visitors.enter(here, ConnectionId(2)))
    assert(!visitors.enter(here, ConnectionId(3)))
    assert(visitors.enter(there, ConnectionId(4)))
    visitors.leave(here, ConnectionId(3)) // it was never let in
    assert(!visitors.isWelcome(here))
    for _ <- 1 to 2 do visitors.leave(here, ConnectionId(1))
    assert(visitors.enter(here, ConnectionId(5)))
    assert(!visitors.isWelcome(here))

  test("tooManyAttempts: failures are forgotten after a while, one by one"):
    var now = 0L
    val visitors = Visitors(maxConnections = 9, maxFailures = 2, failurePeriod = Duration.ofNanos(100), now = () => now)
    val here = Place.of("192.0.2.1", None)
    assert(visitors.mayTryAgain(here))
    now = 50
    assert(!visitors.mayTryAgain(here))
    assert(!visitors.isWelcome(here))
    now = 100
    visitors.tidy()
    assert(visitors.isWelcome(here))
    assert(!visitors.mayTryAgain(here))

  test("an address is read from the proxy, and what cannot be an address is not believed"):
    val proxy = "127.0.0.1"
    assertEquals(Place.of(proxy, Some("192.0.2.1")), Place.of("192.0.2.1", None))
    assertEquals(Place.of(proxy, Some("evil, 192.0.2.1")), Place.of("192.0.2.1", None))
    assertEquals(Place.of(proxy, Some("::ffff:192.0.2.1")), Place.of("192.0.2.1", None))
    assertEquals(Place.of("2001:db8:1:2::1", None), Place.of("2001:db8:1:2:3:4:5:6", None))
    assertNotEquals(Place.of("2001:db8:1:2::1", None), Place.of("2001:db8:1:3::1", None))
    for bad <- Seq("", "localhost", "192.0.2.x", ",") do assertEquals(Place.of(proxy, Some(bad)), Place.of(proxy, None), bad)
