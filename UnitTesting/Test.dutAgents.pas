unit Test.dutAgents;

{=============================================================================================================
   www.GabrielMoraru.com
--------------------------------------------------------------------------------------------------------------
   DUnitX tests for the LDU agents.
     TTestAgentTryExcept       - TAgent_TryExcept       (dutUpgradeCode.pas)
     TTestAgentPointerTypecast - TAgent_PointerTypecast (dutWin64Pointer.pas)

   Every test writes its sample .pas files into a folder of its own under the Windows temp folder.
   TearDown deletes only the files the test wrote, and only inside that folder.
-------------------------------------------------------------------------------------------------------------}

interface

uses
  System.SysUtils, System.Classes,
  DUnitX.TestFramework,
  dutBase, dutUpgradeCode, dutWin64Pointer;

type
  { Base of both fixtures: the folder of the run and the sample files }
  TAgentFixture = class
  private
    FFolder: string;
    FFiles : TStringList;
  protected
    function writeSample(const ShortName, Body: string): string;
  public
    [Setup]
    procedure Setup;
    [TearDown]
    procedure TearDown;
  end;

  [TestFixture]
  TTestAgentTryExcept = class(TAgentFixture)
  public
    [Test]
    procedure LogCounter_FirstFile_NumbersFromOne;
    [Test]
    procedure LogCounter_SecondFile_NumbersFromOneAgain;
    [Test]
    procedure SearchOnly_WritesNothing;
    [Test]
    procedure Replace_KeepsIndentOfExcept;
    [Test]
    procedure Replace_DeepIndent_LogLineTwoSpacesDeeper;
  end;

  [TestFixture]
  TTestAgentPointerTypecast = class(TAgentFixture)
  private
    function relaxedHits(const CodeLine: string): Integer;
  public
    [Test]
    procedure Relaxed_PointerUIntPtr_IsValid;
    [Test]
    procedure Relaxed_PointerIntPtr_IsValid;
    [Test]
    procedure Relaxed_PointerNativeUInt_IsValid;
    [Test]
    procedure Relaxed_PointerInteger_IsReported;
    [Test]
    procedure Relaxed_PlainPointerCast_IsReported;
    [Test]
    procedure CanRelax_IsTrue;
  end;

implementation

uses
  System.IOUtils, LightCore.TextFile;

const
  CRLF = #13#10;

  { Two try/except blocks that swallow the exception }
  SwallowTwice =
    'unit Sample;'           + CRLF +
    ''                       + CRLF +
    'interface'              + CRLF +
    ''                       + CRLF +
    'implementation'         + CRLF +
    ''                       + CRLF +
    'uses System.SysUtils;'  + CRLF +
    ''                       + CRLF +
    'procedure A;'           + CRLF +
    'begin'                  + CRLF +
    '  try'                  + CRLF +
    '    Beep;'              + CRLF +
    '  except'               + CRLF +
    '  end;'                 + CRLF +
    'end;'                   + CRLF +
    ''                       + CRLF +
    'procedure B;'           + CRLF +
    'begin'                  + CRLF +
    '  try'                  + CRLF +
    '    Beep;'              + CRLF +
    '  except'               + CRLF +
    '  end;'                 + CRLF +
    'end;'                   + CRLF +
    ''                       + CRLF +
    'end.'                   + CRLF;

  { One try/except block that swallows the exception, indented by 6 spaces }
  SwallowDeep =
    'unit Sample;'           + CRLF +
    ''                       + CRLF +
    'interface'              + CRLF +
    ''                       + CRLF +
    'implementation'         + CRLF +
    ''                       + CRLF +
    'uses System.SysUtils;'  + CRLF +
    ''                       + CRLF +
    'procedure A;'           + CRLF +
    'begin'                  + CRLF +
    '  if TRUE then'         + CRLF +
    '    begin'              + CRLF +
    '      try'              + CRLF +
    '        Beep;'          + CRLF +
    '      except'           + CRLF +
    '      end;'             + CRLF +
    '    end;'               + CRLF +
    'end;'                   + CRLF +
    ''                       + CRLF +
    'end.'                   + CRLF;

{ Fills the stack area that the next call will use with a non-zero pattern.
  A local variable that the callee forgets to initialize then starts from $5A5A5A5A, never from an accidental zero. }
procedure DirtyStack;
var
  Buffer: array[0..8191] of Byte;
begin
  FillChar(Buffer, SizeOf(Buffer), $5A);
  if Buffer[High(Buffer)] <> $5A
  then raise Exception.Create('DirtyStack: the buffer was not filled');
end;


function CountOf(const Needle, Haystack: string): Integer;
var
  Position: Integer;
begin
  Result:= 0;
  Position:= Pos(Needle, Haystack);
  while Position > 0 do
    begin
      Inc(Result);
      Position:= Pos(Needle, Haystack, Position + Length(Needle));
    end;
end;


{-------------------------------------------------------------------------------------------------------------
   TAgentFixture
-------------------------------------------------------------------------------------------------------------}

procedure TAgentFixture.Setup;
begin
  FFiles := TStringList.Create;
  FFolder:= IncludeTrailingPathDelimiter(TPath.GetTempPath) + 'LDU_Tests_' + TPath.GetGUIDFileName + PathDelim;
  if NOT ForceDirectories(FFolder)
  then raise Exception.Create('Cannot create the test folder: ' + FFolder);
end;


procedure TAgentFixture.TearDown;
var
  FileName: string;
begin
  for FileName in FFiles do
    if SameText(Copy(FileName, 1, Length(FFolder)), FFolder)
    then System.SysUtils.DeleteFile(FileName);
  RemoveDir(ExcludeTrailingPathDelimiter(FFolder));   // Removes the folder only when it is empty
  FreeAndNil(FFiles);
end;


function TAgentFixture.writeSample(const ShortName, Body: string): string;
begin
  Result:= FFolder + ShortName;
  StringToFile(Result, Body, woOverwrite, wpOff);
  FFiles.Add(Result);
end;


{-------------------------------------------------------------------------------------------------------------
   TAgent_TryExcept
-------------------------------------------------------------------------------------------------------------}

procedure TTestAgentTryExcept.LogCounter_FirstFile_NumbersFromOne;
var
  Agent: TAgent_TryExcept;
  FileName, NewBody: string;
begin
  FileName:= writeSample('Sample1.pas', SwallowTwice);

  Agent:= TAgent_TryExcept.Create(FALSE);
  try
    Agent.Replace:= TRUE;
    DirtyStack;
    Agent.Execute(FileName);
    Assert.AreEqual(2, Agent.FoundLines, 'Both empty except blocks must be found');
  finally
    FreeAndNil(Agent);
  end;

  NewBody:= StringFromFile(FileName);
  Assert.AreEqual(2, CountOf('DebugLog(''Exception'', ''#LogCounter ', NewBody), 'One log line per empty except block');
  Assert.AreEqual(1, CountOf('''#LogCounter 1'');', NewBody), 'The first log line must carry the number 1');
  Assert.AreEqual(1, CountOf('''#LogCounter 2'');', NewBody), 'The second log line must carry the number 2');
  Assert.IsTrue(Pos('''#LogCounter 1'');', NewBody) < Pos('''#LogCounter 2'');', NewBody), 'The numbers must go up in file order');
end;


procedure TTestAgentTryExcept.LogCounter_SecondFile_NumbersFromOneAgain;
var
  Agent: TAgent_TryExcept;
  File1, File2, Body2: string;
begin
  File1:= writeSample('Sample1.pas', SwallowTwice);
  File2:= writeSample('Sample2.pas', SwallowTwice);

  Agent:= TAgent_TryExcept.Create(FALSE);
  try
    Agent.Replace:= TRUE;
    DirtyStack;
    Agent.Execute(File1);
    DirtyStack;
    Agent.Execute(File2);
    Assert.AreEqual(2, Agent.FoundFiles, 'Both files must be reported');
  finally
    FreeAndNil(Agent);
  end;

  Body2:= StringFromFile(File2);
  Assert.AreEqual(1, CountOf('''#LogCounter 1'');', Body2), 'The numbering starts again at 1 in each file');
  Assert.AreEqual(1, CountOf('''#LogCounter 2'');', Body2), 'The second log line of the second file must carry the number 2');
end;


procedure TTestAgentTryExcept.SearchOnly_WritesNothing;
var
  Agent: TAgent_TryExcept;
  FileName: string;
begin
  FileName:= writeSample('Sample1.pas', SwallowTwice);

  Agent:= TAgent_TryExcept.Create(FALSE);
  try
    Agent.Replace:= FALSE;
    Agent.Execute(FileName);
    Assert.AreEqual(2, Agent.FoundLines, 'Both empty except blocks must be found');
  finally
    FreeAndNil(Agent);
  end;

  Assert.AreEqual(SwallowTwice, StringFromFile(FileName), 'A search without Replace must leave the file as it was');
end;


procedure TTestAgentTryExcept.Replace_KeepsIndentOfExcept;
var
  Agent: TAgent_TryExcept;
  FileName, NewBody: string;
begin
  FileName:= writeSample('Sample1.pas', SwallowTwice);

  Agent:= TAgent_TryExcept.Create(FALSE);
  try
    Agent.Replace:= TRUE;
    Agent.Execute(FileName);
  finally
    FreeAndNil(Agent);
  end;

  NewBody:= StringFromFile(FileName);
  Assert.AreEqual(2, CountOf(CRLF + '  except' + CRLF + '    DebugLog(''Exception'', ', NewBody),
    'The except line keeps its 2 spaces and the log line gets 4');
  Assert.AreEqual(0, CountOf(CRLF + 'except', NewBody), 'No except line may lose its indent');
end;


procedure TTestAgentTryExcept.Replace_DeepIndent_LogLineTwoSpacesDeeper;
var
  Agent: TAgent_TryExcept;
  FileName, NewBody: string;
begin
  FileName:= writeSample('Sample1.pas', SwallowDeep);

  Agent:= TAgent_TryExcept.Create(FALSE);
  try
    Agent.Replace:= TRUE;
    Agent.Execute(FileName);
  finally
    FreeAndNil(Agent);
  end;

  NewBody:= StringFromFile(FileName);
  Assert.AreEqual(1, CountOf(CRLF + '      except' + CRLF + '        DebugLog(''Exception'', ''#LogCounter 1'');' + CRLF + '      end;', NewBody),
    'The except line keeps its 6 spaces and the log line gets 8');
end;


{-------------------------------------------------------------------------------------------------------------
   TAgent_PointerTypecast
-------------------------------------------------------------------------------------------------------------}

{ Runs the relaxed scan over a unit that holds this one line of code. Returns the number of reported lines. }
function TTestAgentPointerTypecast.relaxedHits(const CodeLine: string): Integer;
var
  Agent: TAgent_PointerTypecast;
  FileName: string;
begin
  FileName:= writeSample('Cast.pas',
    'unit Cast;'      + CRLF +
    'interface'       + CRLF +
    'implementation'  + CRLF +
    'procedure A;'    + CRLF +
    'begin'           + CRLF +
    '  ' + CodeLine   + CRLF +
    'end;'            + CRLF +
    'end.'            + CRLF);

  Agent:= TAgent_PointerTypecast.Create(FALSE);
  try
    Agent.Relaxed:= TRUE;
    Agent.Execute(FileName);
    Result:= Agent.FoundLines;
  finally
    FreeAndNil(Agent);
  end;
end;


procedure TTestAgentPointerTypecast.Relaxed_PointerUIntPtr_IsValid;
begin
  Assert.AreEqual(0, relaxedHits('P:= Pointer(UIntPtr(Address) + 4);'), 'UIntPtr has the size of a pointer on Win64');
end;


procedure TTestAgentPointerTypecast.Relaxed_PointerIntPtr_IsValid;
begin
  Assert.AreEqual(0, relaxedHits('P:= Pointer(IntPtr(Address) + 4);'), 'IntPtr has the size of a pointer on Win64');
end;


procedure TTestAgentPointerTypecast.Relaxed_PointerNativeUInt_IsValid;
begin
  Assert.AreEqual(0, relaxedHits('P:= Pointer(NativeUInt(Address) + 4);'), 'NativeUInt has the size of a pointer on Win64');
end;


procedure TTestAgentPointerTypecast.Relaxed_PointerInteger_IsReported;
begin
  Assert.AreEqual(1, relaxedHits('P:= Pointer(Integer(Address) + 4);'), 'Integer is 32 bit on Win64');
end;


procedure TTestAgentPointerTypecast.Relaxed_PlainPointerCast_IsReported;
begin
  Assert.AreEqual(1, relaxedHits('P:= Pointer(Address);'), 'The relaxed scan reports every other Pointer( cast');
end;


procedure TTestAgentPointerTypecast.CanRelax_IsTrue;
begin
  Assert.IsTrue(TAgent_PointerTypecast.CanRelax, 'The agent has a relaxed scan, so the form must show the "Relaxed search" check box');
end;


initialization
  TDUnitX.RegisterTestFixture(TTestAgentTryExcept);
  TDUnitX.RegisterTestFixture(TTestAgentPointerTypecast);

end.
