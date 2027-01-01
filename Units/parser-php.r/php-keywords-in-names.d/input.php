<?php
namespace App\Themes\Default\Concerns;

use App\Output\Default;
use App\Output\Default\Printer;
use App\Output\Default\{Line, Block as DefaultBlock};
use function App\Output\Default\dump;

class Theme extends \App\Output\Default\Base implements \App\Interface\Colors, Named
{
    public function printer(): \App\Output\Default\Printer
    {
        $local = new Printer;
        return $local;
    }
}

function last() {}
