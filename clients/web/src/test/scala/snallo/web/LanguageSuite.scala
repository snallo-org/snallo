package snallo.web

class LanguageSuite extends munit.FunSuite:

  test("chooseLanguage: the first language of the web browser that we have is used, and otherwise English"):
    assertEquals(Language.best(Seq("sv-SE", "en")), Language.Swedish)
    assertEquals(Language.best(Seq("nb-NO", "SV", "en-GB")), Language.Swedish)
    assertEquals(Language.best(Seq("en-US", "sv")), Language.English)
    assertEquals(Language.best(Seq("fr", "de")), Language.English)
    assertEquals(Language.best(Seq.empty), Language.English)

  test("chooseLanguage: dates are written in the variant that the web browser prefers"):
    assertEquals(Language.English.variant(Seq("sv-SE", "en-GB", "en-US")), "en-GB")
    assertEquals(Language.Swedish.variant(Seq("en-GB")), "sv")

  test("chooseLanguage: a choice that has been saved is found again"):
    for l <- Language.values do assertEquals(Language.withCode(l.code), Some(l))
    assertEquals(Language.withCode("xx"), None)
