<?php
namespace App\Cache;

function pool(string $namespace): Pool
{
    return new Pool(namespace: $namespace, size: 10);
}

class Pool
{
    public function __construct(string $namespace, int $size)
    {
        namespace\check($namespace, $size);
    }

    public static function create(): self
    {
        return new namespace\Pool('app', 10);
    }
}

function check() {}
