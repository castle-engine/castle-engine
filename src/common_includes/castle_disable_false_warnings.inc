{ FPC 3.3.1 produces many false warnings.
  We disable them here.

  Additional issue in FPC 3.3.1 is that doing "$warnings on" + "$warnings off"
  resets the state for particular warnings, i.e. all "$warn XXXX off"
  are forgotten.
  So we need to redo the statements below,
  by including this file after "$warnings on" + "$warnings off",
  to avoid a flood of warnings from FPC 3.3.1.
}

{$ifdef FPC}
  {$ifndef VER3_0}
    {$ifndef VER3_2}
      { 2 warnings below are common because of case analysis.
        We tried to adjust to them
        ( https://castle-engine.io/coding_conventions#case_analysis )
        but in some cases there's no good adjustment of code.
        Let's disable them for now.

        TODO: Eventually the 6018 should be reported as a bug to FPC.
        It is a result of "case analysis" which we don't want,
        and current way of disabling it is potentially hiding real issues.
        It would be ideal to be able to disable
        "unreachable code because of case analysis" warnings
        separately from other "unreachable code" warnings. }
      {$warn 6060 off} // case statement does not handle all possible cases
      {$warn 6018 off} // unreachable code

      { This happens because unfortunately FPC 3.3.1 doesn't understand
        that writing e.g. "WriteBuffer(Tmp, SizeOf(Tmp));"
        means we use Tmp value.

        TODO: Report to FPC. }
      {$warn 5027 off} // Local variable is assigned but never used
    {$endif}
  {$endif}
{$endif}
