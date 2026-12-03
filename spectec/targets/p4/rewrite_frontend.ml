let () =
  Rewrite_cli.P4_frontend.register
    {
      parse =
        (fun ~includes filename ->
          Targets_p4.P4.Frontend.parse_file includes filename);
      typecheck =
        (fun ~spec_al ~includes filename ->
          Spectec.eval_task
            (module Targets_p4.P4.Typecheck)
            ~mode:Spectec.Interp_mode.Il ~spec_al
            {
              Targets_p4.P4.Typecheck.includes;
              filename;
              expect = Spectec.Task.Positive;
            });
      typecheck_observed =
        (fun ?collector ~spec_al ~includes filename ->
          let collector =
            match collector with
            | Some collector -> collector
            | None -> Instrumentation.Success_derivation.create ~spec:spec_al
          in
          let result =
            Instrumentation.Success_derivation.with_result_session collector
              (fun () ->
                Spectec.eval_task
                  (module Targets_p4.P4.Typecheck)
                  ~mode:Spectec.Interp_mode.Il ~spec_al
                  {
                    Targets_p4.P4.Typecheck.includes;
                    filename;
                    expect = Spectec.Task.Positive;
                  })
          in
          (result, Instrumentation.Success_derivation.record collector));
    }
