# Since Python 3.12 a replacement field may span lines, hold comments,
# and reuse the quotes of the f-string around it.
width = 10

print(f"{1 + 2 = # a comment with a " quote and a } brace
  }", width)


def after_comment():
    pass


def build(a, b):
    log(f"total={a +
                b}")


def after_call():
    pass


class Report:
    def render(self):
        return self.pad(f"{self.title(
        )}")

    def title(self):
        return f"{width:#x} {width:'^{width}} {{ {d["k"]!r} \{width}"

    def pad(self, text, sep=f"{width +
                              1}"):
        pass


def last(value=f"{"}"}", note: str = rf'{f'{width}'}'):
    pass


print(f"""{[
    "a",  # '''
]}""", f"\N{BULLET} {width}")


def after_all():
    pass
