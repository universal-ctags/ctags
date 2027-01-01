<?php
namespace App;

interface Builder
{
    public function build(int|string $id): static;
    public function find(int $id): self|null;
}

abstract class Query implements Builder
{
    const FLAGS = \JSON_ERROR_NONE | \JSON_THROW_ON_ERROR;

    public $untyped;
    public int|string $id;
    public null|Model\User $owner = null;
    public (\Countable&\Traversable)|null $rows = null;
    protected ?Model\User $user = null;
    protected \Countable&\Traversable $result;
    private static int|float $total = 0;
    public self $next;
    public readonly string $name;
    public readonly ?string $alias;
    private readonly \Closure $callback;

    /* a local variable must not be tagged as a property */
    public function build(int|string $id): static
    {
        $built = clone $this;
        return $built;
    }

    public function find(int $id): self|null
    {
        $found = $id ? $this : null;
        return $found;
    }

    public function both(\Countable&\Traversable $a, (\Countable&\Traversable)|null $b, ?int &$count = null): \Countable&\Traversable
    {
        $both = $a;
        return $both;
    }

    public function maybe(): (\Countable&\Traversable)|null
    {
        $maybe = null;
        return $maybe;
    }

    public function handler(): callable
    {
        $handler = function (int|float $x): static|null {
            $inner = $x;
            return $inner ? $this : null;
        };
        return $handler;
    }

    public function relative(namespace\Model $m): namespace\Model
    {
        $relative = $m;
        return $relative;
    }

    abstract protected function last(): ?static;
}

function after(int|false $x): int|false
{
    $local = $x;
    return $local;
}
