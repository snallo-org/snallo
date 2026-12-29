package snallo

import Json.given

class JsonSuite extends munit.FunSuite:

  test("messages are the same after being written and read"):
    val snall: ToServer = ToServer.Snall(ChannelId("c1"), SendId("d1-1"), Content.Plain("Å \"citat\" \n 😀 \u2028"))
    assertEquals(Json.decode[ToServer](Json.encode(snall)), Some(snall))
    val entry = Entry(EntryNr(1), Event.Snalled(SnallianId("m1"), Millis(1798041600000L), SendId("x"), Content.Plain("hi")))
    val entries: ToClient = ToClient.Entries(ChannelId("c1"), Seq(entry), lastNr = EntryNr(1))
    assertEquals(Json.decode[ToClient](Json.encode(entries)), Some(entries))

  test("unknown fields are ignored"):
    assertEquals(Json.decode[ToServer]("""{"type":"Hello","version":1,"new":[1]}"""), Some(ToServer.Hello(1)))

  test("what cannot be understood gives None"):
    for json <- Seq("", "{", "[]", "1", "null", """{"type":"Dance"}""", """{"type":"Hello"}""", """{"version":1}""") do
      assertEquals(Json.decode[ToServer](json), None, json)

  test("null is not accepted inside a message"):
    for json <- Seq(
      """{"type":"SignIn","client":null,"signature":"s"}""",
      """{"type":"Snall","channel":"c1","sendId":"x","content":null}""",
      """{"type":"Snall","channel":"c1","sendId":"x","content":{"type":"Plain","text":null}}""",
    ) do assertEquals(Json.decode[ToServer](json), None, json)
    assertEquals(Json.decode[ToClient]("""{"type":"Entries","channel":"c1","entries":[null],"lastNr":1}"""), None)

  test("a missing inviter is written as null, and can be read"):
    val joined: ToClient = ToClient.SnallianJoined(Snallian(SnallianId("m1"), "Alma", invitedBy = None))
    assertEquals(Json.decode[ToClient](Json.encode(joined)), Some(joined))

  test("deeply nested JSON does no harm"):
    val deep = "[" * 30000 + "]" * 30000
    assertEquals(Json.decode[ToServer](deep), None)
    assertEquals(Json.decode[ToServer](s"""{"type":"Hello","version":1,"new":$deep}"""), None)

  test("deeply nested JSON does no harm, wherever it is, but brackets in a text are fine"):
    for n <- Seq(100, 1000, 15000); (open, close) <- Seq(("[", "]"), ("{\"a\":", "}")) do
      val deep = open * n + "1" + close * n
      // When the type comes last, uPickle has to keep the rest in memory until it knows what it is.
      for json <- Seq(s"""{"x":$deep,"type":"Hello","version":1}""", s"""{"type":"Hello","x":$deep,"version":1}""") do
        assertEquals(Json.decode[ToServer](json), None)
    val brackets = ToServer.Invite("\\\"" + "[{" * 1000)
    assertEquals(Json.decode[ToServer](Json.encode(brackets)), Some(brackets))
    assertEquals(Json.decode[ToServer]("""{"version":1,"x":[[{"a":[1]}]],"type":"Hello"}"""), Some(ToServer.Hello(1)))
