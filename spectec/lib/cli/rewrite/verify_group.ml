let command =
  Core.Command.group
    ~summary:"verify termination and confluence of specs via rewriting"
    [
      ("slice", Slice_command.command);
      ("confluence", Confluence_command.command);
      ("termination", Termination_command.command);
    ]
