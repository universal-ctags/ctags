<?php
namespace App;

#[Attribute(Attribute::TARGET_CLASS)]
final class Route
{
    public function __construct(public string $path = '/') {}
}

class Controller
{
    #[Required]
    public function setFactory(#[Target('console')] ?Factory $factory = null): void
    {
    }

    #[Route('/a')] public function inline(): void {}

    #[Route('/b'), Cache(maxage: 60)]
    #[IsGranted('ROLE_[ADMIN]', message: "no ] here")]
    public function multi(
        #[CurrentUser] User $user,
        #[MapQueryString(['a', 'b'])] array $query = [],
    ): void {
    }

    # a plain comment with [brackets] stays a comment
    public function plain(): void {}

    public function last(): void {}
}

function afterwards() {}

#[Foo(
    // don't stop at this ] one
    /* nor ] at this one, it isn't the end */
    # and this ] isn't either
    <<<TXT
    ] it's text
    TXT
)]
class AfterComments {}
