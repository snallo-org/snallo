package snallo

import Json.given

class JsonSuite extends munit.FunSuite:

  test("messages are the same after being written and read"):
    val snall: ToServer = ToServer.Snall(LeafId("c1"), SendId("d1-1"), Content.Plain("Å \"citat\" \n 😀 \u2028"))
    assertEquals(Json.decode[ToServer](Json.encode(snall)), Some(snall))
    val entry = Entry(EntryNr(1), Event.Snalled(SnallianId("m1"), Millis(1798041600000L), SendId("x"), Content.Plain("hi")))
    val entries: ToClient = ToClient.Entries(LeafId("c1"), Seq(entry), lastNr = EntryNr(1))
    assertEquals(Json.decode[ToClient](Json.encode(entries)), Some(entries))

  test("unknown fields are ignored"):
    assertEquals(Json.decode[ToServer]("""{"type":"Hello","version":1,"new":[1]}"""), Some(ToServer.Hello(1)))

  test("what cannot be understood gives None"):
    for json <- Seq("", "{", "[]", "1", "null", """{"type":"Dance"}""", """{"type":"Hello"}""", """{"version":1}""") do
      assertEquals(Json.decode[ToServer](json), None, json)

  test("null is not accepted inside a message"):
    for json <- Seq(
      """{"type":"SignIn","client":null,"signature":"s"}""",
      """{"type":"Snall","leaf":"c1","sendId":"x","content":null}""",
      """{"type":"Snall","leaf":"c1","sendId":"x","content":{"type":"Plain","text":null}}""",
    ) do assertEquals(Json.decode[ToServer](json), None, json)
    assertEquals(Json.decode[ToClient]("""{"type":"Entries","leaf":"c1","entries":[null],"lastNr":1}"""), None)

  test("what is missing is written as null, and can be read"):
    val invite: ToClient = ToClient.InviteFound(InviteCode("k"), InviteInfo.ForPerson(by = None, path = None))
    assertEquals(Json.decode[ToClient](Json.encode(invite)), Some(invite))

  test("channelTree: a path is a text, and a bad one is not accepted"):
    val create: ToServer = ToServer.CreateLeaf(Tree.Snallians / "alma" / "family", LeafType.Channel)
    assertEquals(Json.encode(create), """{"type":"CreateLeaf","path":"/snallian/alma/family","leafType":"Channel"}""")
    assertEquals(Json.decode[ToServer](Json.encode(create)), Some(create))
    assertEquals(Json.decode[ToServer]("""{"type":"CreateLeaf","path":"/Å/..","leafType":"Channel"}"""), None)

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
    val brackets = ToServer.Invite(LeafId("c1"), "\\\"" + "[{" * 1000)
    assertEquals(Json.decode[ToServer](Json.encode(brackets)), Some(brackets))
    assertEquals(Json.decode[ToServer]("""{"version":1,"x":[[{"a":[1]}]],"type":"Hello"}"""), Some(ToServer.Hello(1)))

  test("savedHistory: a snall that was written before snalls could be edited is read and written as before"):
    val line = """{"nr":1,"event":{"type":"Snalled","by":"m1","at":1798041600000,"sendId":"x","content":{"type":"Plain","text":"hi"}}}"""
    assertEquals(Json.decode[Entry](line).map(Json.encode(_)), Some(line))

  test("newVersion: a client can meet a server that tells more or less than it knows"):
    def welcome(more: String) = Json.decode[ToClient](s"""{"type":"Welcome","version":4,"challenge":"9fQz","canMail":true$more}""")
    assertEquals(welcome(""), Some(ToClient.Welcome(4, Challenge("9fQz"), canMail = true)))
    assertEquals(welcome(""","build":"v1.0.0-abc","somethingNew":[1]"""), Some(ToClient.Welcome(4, Challenge("9fQz"), canMail = true, "v1.0.0-abc")))
    assertEquals(welcome(""","purgeAfterDays":7"""), Some(ToClient.Welcome(4, Challenge("9fQz"), canMail = true, purgeAfterDays = 7)))
