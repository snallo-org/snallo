package snallo

class PathSuite extends munit.FunSuite:

  private val alma = UserId("alma")

  test("channelTree: a path is the same after being written and read"):
    for text <- Seq("/snallo", "/snallian/alma/me", "/a_1/2", "/friends/20261231-party") do assertEquals(Path.read(text).map(_.text), Some(text))
    assertEquals(Tree.me(alma).text, "/snallian/alma/me")
    assertEquals(Tree.me(alma).branch, Tree.home(alma))

  test("channelTree: what is not a path is refused"):
    for text <- Seq("", "/", "a", "a/b", "//", "/a/", "/a//b", "/A", "/å", "/a b", "/a/../b", "/a.b", "/%61", "/a-", "/-a", "/-", "/" + "x" * 31, "/a" * 11) do
      assertEquals(Path.read(text), None, text)

  test("channelTree: only what is below a branch is in it"):
    assert((Tree.Snallo / "help").isIn(Tree.Snallo))
    assert(!Tree.Snallo.isIn(Tree.Snallo))
    assert(!Path("snallowtail").isIn(Tree.Snallo))

  test("channelKinds: the path tells who can see a leaf"):
    assertEquals(Tree.audience(Tree.Help), Audience.Everyone)
    assertEquals(Tree.audience(Tree.me(alma)), Audience.OnlyMe)
    for path <- Seq(Tree.home(alma) / "family", Tree.home(UserId("bo")) / "snallo") do assertEquals(Tree.audience(path), Audience.Members)

  test("meChannel: only the leaf called me directly in the branch of a Snallian is me"):
    assert(Tree.isMe(Tree.me(alma)))
    for path <- Seq(Tree.home(alma), Tree.home(alma) / "family", Tree.home(alma) / "me" / "me", Tree.Snallo / "me", Tree.Open / "alma" / "me") do
      assert(!Tree.isMe(path), path)

  test("channelOwner, topBranch: a Snallian can create leaves directly in branches of their own"):
    val own = Seq(Tree.home(alma), Path("friends"))
    for path <- Seq(Tree.home(alma) / "family", Path("friends") / "all", Path("friends") / "new-year") do assert(Tree.mayCreate(own, path), path)
    for path <- Seq(
      Tree.home(UserId("bo")) / "family", Tree.home(alma), Tree.home(alma) / "a" / "b", Tree.home(alma) / "Å", Tree.Snallo / "x",
      Tree.Open / "alma", Path("friends"), Path("others") / "all",
    ) do assert(!Tree.mayCreate(own, path), path)

  test("directMessage: the name dm is kept free in the branch of a Snallian, and only there"):
    val own = Seq(Tree.home(alma), Path("friends"))
    assert(!Tree.mayCreate(own, Tree.home(alma) / "dm"))
    for path <- Seq(Tree.home(alma) / "dm2", Path("friends") / "dm") do assert(Tree.mayCreate(own, path), path)

  test("directMessage: the same channel has one path for each of the two"):
    val bo = UserId("bo")
    val path = Tree.direct(alma, bo)
    assertEquals(path.text, "/snallian/alma/dm/bo")
    assertEquals(Tree.fromOtherSide(path), Tree.direct(bo, alma))
    assertEquals(Tree.audience(path), Audience.Members)
    for other <- Seq("/snallian/alma/dm", "/snallian/alma/family", "/snallian/alma/dm/bo/x", "/friends/alma/dm/bo", "/snallian/alma/x/bo") do
      assert(!Tree.isDirect(Path.read(other).get), other)
    val leaf = Leaf(LeafId("c1"), path, LeafType.Channel, None, Seq(SnallianId("m1"), SnallianId("m2")))
    assertEquals(leaf.seenBy(alma), leaf)
    assertEquals(leaf.seenBy(bo).path, Tree.direct(bo, alma))
    assertEquals(leaf.seenBy(bo).seenBy(alma), leaf)

  test("topBranch: only members see what is in it, and some names cannot be used"):
    assertEquals(Tree.audience(Path("friends") / "all"), Audience.Members)
    assertEquals(Tree.audience(Path("friends") / "me"), Audience.Members)
    for ok <- Seq("friends", "runt_bord2", "old-friends") do assert(Tree.mayBeTopBranch(ok), ok)
    for bad <- Seq("", "snallian", "open", "snallo", "ws", "admin", "Friends", "a/b", "main.js", "a", "friends-", "-friends") do assert(!Tree.mayBeTopBranch(bad), bad)

  test("channelTree: a text becomes a name with the letters that are left"):
    assertEquals(Path.nameFrom("  Åsas nya båt! ", space = "_"), "asas_nya_bat")
    assertEquals(Path.nameFrom("Łukasz Strauß-Ærø", space = ""), "lukaszstrauss-aero")
    assertEquals(UserId.lettersFrom("Łukasz Strauß-Ærø"), "lukaszstraussaero")
    assertEquals(Path.nameFrom("中文 😀", space = ""), "")
    assertEquals(Path.nameFrom("Nyår-2027", space = "_"), "nyar-2027")
    for text <- Seq("-", "--", "- -") do assertEquals(Path.nameFrom(text, space = ""), "")
    for text <- Seq("--a-b--", "x" * 29 + "-y") do assert(Path.isNameOk(Path.nameFrom(text, space = "")), text)
    assertEquals(Path.nameFrom("ß" * 40, space = "").length, Path.MaxNameLength)

  test("userId: a suggestion comes from the name, with the next free number if it is taken"):
    assertEquals(UserId.from("Björn Regnell"), Some(UserId("bjornregnell")))
    assertEquals(UserId.from("Anna-Karin Ek"), Some(UserId("annakarinek")))
    for name <- Seq("", "A", "中文", "A-", "---") do assertEquals(UserId.from(name), None)
    val taken = Set("bo", "alma", "alma2", "alma4", "x" * 30).map(UserId(_))
    def firstFree(wanted: String) = UserId.firstFree(UserId(wanted), taken).value
    assertEquals(firstFree("cia"), "cia")
    assertEquals(firstFree("bo"), "bo2")
    assertEquals(firstFree("alma"), "alma3")
    assertEquals(firstFree("admin"), "admin2")
    assertEquals(firstFree("x" * 30), "x" * 29 + "2")

  test("userId: some cannot be chosen"):
    for ok <- Seq("bo", "alma_2", "007") do assert(UserId.isOk(UserId(ok)), ok)
    for bad <- Seq("", "a", "Alma", "åsa", "al ma", "a/b", "admin", "snallo", "me", "x" * 31, "anna-karin", "a-") do assert(!UserId.isOk(UserId(bad)), bad)
