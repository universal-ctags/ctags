# Half-typed code: a missing '}' must not hide what follows.
a = f"{width"


def after_missing_brace():
    pass


b = f"{"


def after_lone_brace():
    pass


c = f"{width


def after_open_string():
    pass


class AfterClass:
    pass


d = f"{width


async def after_open_string_async():
    pass
