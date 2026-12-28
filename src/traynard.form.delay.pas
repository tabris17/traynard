unit Traynard.Form.Delay;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, Spin;

type

  { TFormDelay }

  TFormDelay = class(TForm)
    ButtonCancel: TButton;
    ButtonOK: TButton;
    LabelDelay: TLabel;
    SpinEditDelay: TSpinEdit;
    procedure ButtonCancelClick(Sender: TObject);
    procedure ButtonOKClick(Sender: TObject);
  private
    function GetDelay: Integer;
    procedure SetDelay(AValue: Integer);
  public
    property Delay: Integer read GetDelay write SetDelay;
  end;

implementation

{$R *.lfm}

{ TFormDelay }

procedure TFormDelay.ButtonCancelClick(Sender: TObject);
begin
  Close;
end;

procedure TFormDelay.ButtonOKClick(Sender: TObject);
begin
  ModalResult := mrOK;
end;

function TFormDelay.GetDelay: Integer;
begin
  Result := SpinEditDelay.Value;
end;

procedure TFormDelay.SetDelay(AValue: Integer);
begin
  if AValue < SpinEditDelay.MinValue then AValue := SpinEditDelay.MinValue
  else if AValue > SpinEditDelay.MaxValue then AValue := SpinEditDelay.MaxValue;
  SpinEditDelay.Value := AValue;
end;

end.
