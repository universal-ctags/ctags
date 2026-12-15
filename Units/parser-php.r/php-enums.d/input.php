<?php
namespace App\Enum;

enum Suit: string implements HasLabel, \JsonSerializable
{
    case Hearts = 'H';
    case Spades = 'S';

    const Wild = self::Spades;

    public static function fromChar(string $c): self
    {
        return self::from($c);
    }

    public function label(): string
    {
        return ucfirst($this->name);
    }
}

enum Status
{
    case Active;

    public function isOn(): bool
    {
        return true;
    }
}

final class Holder
{
    public Enum $kind;

    public function enum(Enum $e): Enum
    {
        return $e;
    }
}

function enum()
{
    return Enum::Foo;
}

$x = enum();
$y = Status::enum;

class After {}
