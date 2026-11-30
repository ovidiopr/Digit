unit DigitImageReg;

{$mode objfpc}{$H+}

interface

uses
  Classes, LResources, uPlotImage, uMapImage;

procedure Register;

implementation

procedure Register;
begin
  RegisterComponents('Digit', [TPlotImage, TMapImage]);
end;

initialization
  {$I digitimage.lrs}

end.
