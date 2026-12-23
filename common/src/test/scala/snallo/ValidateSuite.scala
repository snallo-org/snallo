package snallo

class ValidateSuite extends munit.FunSuite:

  test("familyChannel: empty and too long messages are not valid"):
    assert(Validate.isContentOk(Content.Plain("Hej!")))
    assert(Validate.isContentOk(Content.Plain("a" * Protocol.MaxTextLength)))
    assert(!Validate.isContentOk(Content.Plain("a" * (Protocol.MaxTextLength + 1))))
    assert(!Validate.isContentOk(Content.Plain("")))
    assert(!Validate.isContentOk(Content.Plain(" \n\t")))

  test("inviteLink: names are short, on one line and without space around them"):
    assert(Validate.isNameOk("Åsa Öberg"))
    assert(!Validate.isNameOk(""))
    assert(!Validate.isNameOk(" Alma"))
    assert(!Validate.isNameOk("Al\nma"))
    assert(!Validate.isNameOk("a" * (Protocol.MaxNameLength + 1)))
