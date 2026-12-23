package snallo

class ChecksSuite extends munit.FunSuite:

  test("familyChannel: empty and too long messages are not valid"):
    assert(Checks.isValid(Content.Plain("Hej!")))
    assert(Checks.isValid(Content.Plain("a" * Protocol.MaxTextLength)))
    assert(!Checks.isValid(Content.Plain("a" * (Protocol.MaxTextLength + 1))))
    assert(!Checks.isValid(Content.Plain("")))
    assert(!Checks.isValid(Content.Plain(" \n\t")))

  test("inviteLink: names are short, on one line and without space around them"):
    assert(Checks.isValidName("Åsa Öberg"))
    assert(!Checks.isValidName(""))
    assert(!Checks.isValidName(" Alma"))
    assert(!Checks.isValidName("Al\nma"))
    assert(!Checks.isValidName("a" * (Protocol.MaxNameLength + 1)))
