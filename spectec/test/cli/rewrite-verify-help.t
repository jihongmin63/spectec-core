Rewrite and verify CLI: help text, locking the subcommand and flag surface.

The rewrite group translates specs to Maude and runs them:

  $ spectec rewrite --help
  translate specs to Maude and execute them
  
    spectec rewrite SUBCOMMAND
  
  === subcommands ===
  
    emit                       . translate a spec to an executable Maude module
    run                        . run a translated spec in Maude
    help                       . explain a given subcommand (perhaps recursively)
  

  $ spectec rewrite emit --help
  translate a spec to an executable Maude module
  
    spectec rewrite emit [SPEC FILES ...]
  
  === flags ===
  
    [--color WHEN]             . colorize diagnostics: auto|always|never (default:
                                 auto)
    [-help], -?                . print this help text and exit
  

  $ spectec rewrite run --help
  run a translated spec in Maude
  
    spectec rewrite run [SPEC FILES ...]
  
  === flags ===
  
    [--check-p4]               . compare each P4 result with the interpreter
                                 (MATCH/MISMATCH)
    [--color WHEN]             . colorize diagnostics: auto|always|never (default:
                                 auto)
    [--p4 FILE] ...            . parse and typecheck a P4 program (repeatable;
                                 batched)
    [--start TERM]             . native Maude META-TERM
    [--timeout S]              . Maude time limit in seconds (default 0: no time
                                 limit)
    [-i DIR] ...               . P4 include path (with --p4)
    [-help], -?                . print this help text and exit
  

The verify group holds the analysis commands:

  $ spectec verify --help
  verify termination and confluence of specs via rewriting
  
    spectec verify SUBCOMMAND
  
  === subcommands ===
  
    confluence                 . check per-symbol confluence (Church-Rosser) and
                                 coherence of the analysis CTRS via the MFE
    slice                      . print the analysis CTRS, or one symbol's slice,
                                 as a Maude module
    termination                . check per-symbol plain TRS termination with
                                 selected tools
    help                       . explain a given subcommand (perhaps recursively)
  

  $ spectec verify slice --help
  print the analysis CTRS, or one symbol's slice, as a Maude module
  
    spectec verify slice [SPEC FILES ...]
  
  === flags ===
  
    [--color WHEN]             . colorize diagnostics: auto|always|never (default:
                                 auto)
    [--list-symbols]           . list symbol and slice rule count, smallest slice
                                 first
    [--symbol NAME]            . print only this symbol's dependency slice
    [-help], -?                . print this help text and exit
  

  $ spectec verify confluence --help
  check per-symbol confluence (Church-Rosser) and coherence of the analysis CTRS via the MFE
  
    spectec verify confluence [SPEC FILES ...]
  
  === flags ===
  
    [--all]                    . check every spec-defined symbol's slice, smallest
                                 slice first
    [--color WHEN]             . colorize diagnostics: auto|always|never (default:
                                 auto)
    [--normalize]              . retry inconclusive slices through the CRC
                                 normalization ladder
    [--out TSV]                . append rows and skip recorded symbols; use a new
                                 file for new policies
    [--symbol NAME] ...        . check this symbol's dependency slice (repeatable)
    [--timeout S]              . kill Maude after S seconds per symbol (default
                                 300)
    [-help], -?                . print this help text and exit
  

  $ spectec verify termination --help
  check per-symbol plain TRS termination with selected tools
  
    spectec verify termination [SPEC FILES ...]
  
  === flags ===
  
    [--all]                    . check every spec-defined symbol's slice, smallest
                                 slice first
    [--color WHEN]             . colorize diagnostics: auto|always|never (default:
                                 auto)
    [--emit]                   . print the plain TRS (exactly one --symbol; no
                                 tool invocation)
    [--out TSV]                . resume symbol/tool rows only when specification,
                                 tools and settings match
    [--proof-dir DIR]          . save tool-specific stdout, stderr, and available
                                 proof text
    [--symbol NAME] ...        . check this symbol's dependency slice (repeatable)
    [--timeout S]              . wall-clock limit per symbol and tool (default
                                 300)
    [--tool NAME] ...          . termination prover: aprove, natt, muterm, nti,
                                 mint, nattpp (repeatable; default aprove)
    [-help], -?                . print this help text and exit
  
