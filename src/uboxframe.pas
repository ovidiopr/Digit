unit uBoxFrame;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, StdCtrls, ComCtrls, Dialogs,
  BCTrackbarUpdown, uCoordinates, uImageViewer;

type
  { TBoxFrame }
  // Box vertices and perspective correction, shared by plots and maps
  TBoxFrame = class(TFrame)
    sbPlotBox: TScrollBox;
    gbVertex1: TGroupBox;
    lblVX1: TLabel;
    EditVX1: TBCTrackbarUpdown;
    lblVY1: TLabel;
    EditVY1: TBCTrackbarUpdown;
    gbVertex2: TGroupBox;
    lblVX2: TLabel;
    EditVX2: TBCTrackbarUpdown;
    lblVY2: TLabel;
    EditVY2: TBCTrackbarUpdown;
    gbVertex3: TGroupBox;
    lblVX3: TLabel;
    EditVX3: TBCTrackbarUpdown;
    lblVY3: TLabel;
    EditVY3: TBCTrackbarUpdown;
    gbVertex4: TGroupBox;
    lblVX4: TLabel;
    EditVX4: TBCTrackbarUpdown;
    lblVY4: TLabel;
    EditVY4: TBCTrackbarUpdown;
    tbBox: TToolBar;
    tbCorrectDistortion: TToolButton;
    tbResetBox: TToolButton;
    procedure EditVX1Change(Sender: TObject; AByUser: Boolean);
    procedure EditVY1Change(Sender: TObject; AByUser: Boolean);
  private
    FViewer: TImageViewer;
  public
    procedure BindShell;
    procedure UpdateEditors;
    procedure UpdateLimits;
    procedure UpdateShellActions(Active: Boolean);
    procedure InvalidateEditors;
    procedure ResetBox;
    procedure CorrectDistortion;

    property Viewer: TImageViewer read FViewer write FViewer;
  end;

implementation

{$R *.lfm}

uses
  uMain;

procedure TBoxFrame.EditVX1Change(Sender: TObject; AByUser: Boolean);
begin
  if AByUser and Assigned(FViewer) then
    with TBCTrackbarUpdown(Sender) do
    begin
      FViewer.BoxVertex[Tag] := TCurvePoint.Create(Value, FViewer.Zoom*FViewer.BoxVertex[Tag].Y);
      FViewer.Invalidate;
    end;
end;

procedure TBoxFrame.EditVY1Change(Sender: TObject; AByUser: Boolean);
begin
  if AByUser and Assigned(FViewer) then
    with TBCTrackbarUpdown(Sender) do
    begin
      FViewer.BoxVertex[Tag] := TCurvePoint.Create(FViewer.Zoom*FViewer.BoxVertex[Tag].X, Value);
      FViewer.Invalidate;
    end;
end;

procedure TBoxFrame.BindShell;
begin
  // Shared actions and images live in the main form
  tbBox.Images := DigitMainForm.ImageList;
  tbBox.ImagesWidth := 32;
  tbCorrectDistortion.Action := DigitMainForm.ToolCorrectDistortion;
  tbResetBox.Action := DigitMainForm.ToolResetBox;
end;

procedure TBoxFrame.UpdateEditors;

  // Values come from the viewer, no change events
  procedure SetPair(Index: Integer; EditX, EditY: TBCTrackbarUpdown);
  var
    Ex, Ey: TTrackbarUpDownChangeEvent;
  begin
    Ex := EditX.OnChange;
    Ey := EditY.OnChange;
    EditX.OnChange := nil;
    EditY.OnChange := nil;

    EditX.Value := Round(FViewer.Zoom*FViewer.BoxVertex[Index].X);
    EditY.Value := Round(FViewer.Zoom*FViewer.BoxVertex[Index].Y);

    EditX.OnChange := Ex;
    EditY.OnChange := Ey;
  end;

begin
  if not Assigned(FViewer) then Exit;

  SetPair(1, EditVX1, EditVY1);
  SetPair(2, EditVX2, EditVY2);
  SetPair(3, EditVX3, EditVY3);
  SetPair(4, EditVX4, EditVY4);
end;

procedure TBoxFrame.UpdateLimits;
begin
  if not Assigned(FViewer) then Exit;

  EditVX1.MaxValue := FViewer.Width - 1;
  EditVY1.MaxValue := FViewer.Height - 1;
  EditVX2.MaxValue := FViewer.Width - 1;
  EditVY2.MaxValue := FViewer.Height - 1;
  EditVX3.MaxValue := FViewer.Width - 1;
  EditVY3.MaxValue := FViewer.Height - 1;
  EditVX4.MaxValue := FViewer.Width - 1;
  EditVY4.MaxValue := FViewer.Height - 1;
end;

procedure TBoxFrame.UpdateShellActions(Active: Boolean);
begin
  Active := Active and Assigned(FViewer) and FViewer.ImageIsLoaded;
  DigitMainForm.ToolCorrectDistortion.Enabled := Active and FViewer.Box.IsConvex;
  DigitMainForm.ToolResetBox.Enabled := Active;
end;

procedure TBoxFrame.InvalidateEditors;
begin
  {$ifdef linux}
  EditVX1.Invalidate;
  EditVY1.Invalidate;
  EditVX2.Invalidate;
  EditVY2.Invalidate;
  EditVX3.Invalidate;
  EditVY3.Invalidate;
  EditVX4.Invalidate;
  EditVY4.Invalidate;
  {$endif}
end;

procedure TBoxFrame.ResetBox;
begin
  if not Assigned(FViewer) then Exit;

  FViewer.ResetBox;
  UpdateEditors;
end;

procedure TBoxFrame.CorrectDistortion;
begin
  if not Assigned(FViewer) then Exit;

  if (MessageDlg('You are about to crop the current image.' +
    ' This action cannot be undone and will reset the document. Continue?',
    mtWarning, [mbYes, mbNo], 0) = mrYes) then
  begin
    FViewer.UndistortImage;
    UpdateLimits;
    UpdateEditors;
  end;
end;

end.
