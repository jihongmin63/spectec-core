let command =
  Core.Command.group ~summary:"translate specs to Maude and execute them"
    [ ("emit", Emit_command.command); ("run", Run_command.command) ]
