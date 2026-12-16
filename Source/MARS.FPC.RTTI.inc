// Free Pascal: extended RTTI as Delphi emits it (fields of any visibility, public and published
// methods and properties). FPC accepts the directive only after the uses clause of a unit.
{$ifdef FPC}
  {$RTTI EXPLICIT METHODS([vcPublic, vcPublished]) PROPERTIES([vcPublic, vcPublished]) FIELDS([vcPrivate, vcProtected, vcPublic, vcPublished])}
{$endif}
