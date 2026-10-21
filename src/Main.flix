use Fs.FileRead
use Sys.Console
use Sys.Env
use Sys.Exit

///
/// Entry point: `sqlslop <command> ...`, see `SqlSlop.Cli`.
///
def main(): Unit \ {Env, Console, Exit, FileRead} =
    SqlSlop.Cli.main(Env.getArgs())
