unit main;

{$mode objfpc}{$H+}

interface

uses
  {$ifdef Windows}
  Windows,
  {$endif}
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, StdCtrls, ExtCtrls,
  Grids, Buttons, ComCtrls, ValEdit, Menus, TAGraph, TASeries, TASources,
  TATools, TATransformations, TAIntervalSources, Types, SynEdit,
  SynEditMiscClasses, libusb, libusboop, fptimernew, dsLeds, usbcpd, usb,
  pddevice, lazserial;

type
  TMyUSB = class(TUSB)
  public
    function CheckVendorProduct(const VID,PID:word):boolean;override;
  end;

  { TPowerbankMainForm }

  TPowerbankMainForm = class(TForm)
    btnBatteryCapabilities: TButton;
    btnBatteryStatus: TButton;
    btnCleanLogs: TButton;
    btnConnectKC003C: TButton;
    btnGetPPSStatus: TButton;
    btnGetStatus: TButton;
    btnKC003CRcvRemoteSink: TButton;
    btnKC003CRcvRemoteSource: TButton;
    btnKC003CReset: TButton;
    btnKC003CEnterCommandMode: TButton;
    btnRcvRemoteSinkExt: TButton;
    btnRcvRemoteSourceExt: TButton;
    btnVDMDiscoIndent: TButton;
    btnVDMDiscoSVID: TButton;
    btnGetSourceInfo: TButton;
    btnRcvRemoteEPRSource: TButton;
    btnPDMEPR: TButton;
    ChartToolset1DataPointCrosshairTool1: TDataPointCrosshairTool;
    ChartToolset1PanDragTool1: TPanDragTool;
    ChartToolset1ZoomDragTool1: TZoomDragTool;
    ChartToolset2: TChartToolset;
    chkChart: TCheckBox;
    chkLogCSV: TCheckBox;
    chkInvertCurrent: TCheckBox;
    SaveDialogCSV: TSaveDialog;
    DateTimeIntervalChartSource2: TDateTimeIntervalChartSource;
    MachineChart: TChart;
    miChartClean: TMenuItem;
    MT4AuroScale: TAutoScaleAxisTransform;
    MT3AutoScale: TAutoScaleAxisTransform;
    MT3: TChartAxisTransformations;
    MT4: TChartAxisTransformations;
    NewCurrentSeries: TLineSeries;
    NewVoltageSeries: TLineSeries;
    PopupChart: TPopupMenu;
    cmboSerialPorts: TComboBox;
    CommandOutputScreen: TSynEdit;
    dgFlags: TDrawGrid;
    GroupBattery: TGroupBox;
    grpEPRPDOs: TGroupBox;
    GroupExtendedSink: TGroupBox;
    GroupExtendedSource: TGroupBox;
    GroupPPS: TGroupBox;
    GroupStatus: TGroupBox;
    grpLineVoltages: TGroupBox;
    GroupLogs: TGroupBox;
    grpKC003CPDControl: TGroupBox;
    grpVAData: TGroupBox;
    editPowerStatusUSBCurrent: TEdit;
    editPowerStatusUSBContract: TEdit;
    grpPowerStatus: TGroupBox;
    grpPDOs: TGroupBox;
    ListBox1: TListBox;
    ListView1: TListView;
    HidePDGoodCRC: TMenuItem;
    ClearPDMessages: TMenuItem;
    HidePDCtrl: TMenuItem;
    PopupPDMessages: TPopupMenu;
    SourceEPRPDODrawGrid: TDrawGrid;
    SourcePDODrawGrid: TDrawGrid;
    SinkPDODrawGrid: TDrawGrid;
    SinkEPRPDODrawGrid: TDrawGrid;
    TabSheet3: TTabSheet;
    TabSheet4: TTabSheet;
    PageControl1: TPageControl;
    TabSheet1: TTabSheet;
    TabSheet2: TTabSheet;
    StoreTimer: TTimer;
    TestTimer: TTimer;
    UpdateTimer: TTimer;
    USBComLog: TMemo;
    USBDebugLog: TMemo;
    USBDetailsLog: TMemo;
    vleBatteryData: TValueListEditor;
    vlePPS: TValueListEditor;
    vleSinkExtended: TValueListEditor;
    vleSourceExtended: TValueListEditor;
    vleStatus: TValueListEditor;
    procedure btnBatteryCapabilitiesClick({%H-}Sender: TObject);
    procedure btnBatteryStatusClick({%H-}Sender: TObject);
    procedure btnCleanLogsClick({%H-}Sender: TObject);
    procedure btnConnectKC003CClick(Sender: TObject);
    procedure btnConnectSTM32Click(Sender: TObject);
    procedure btnGetStatusClick({%H-}Sender: TObject);
    procedure btnKC003CEnterCommandModeClick(Sender: TObject);
    procedure btnKC003CRcvRemoteSinkClick({%H-}Sender: TObject);
    procedure btnKC003CRcvRemoteSourceClick({%H-}Sender: TObject);
    procedure btnKC003CResetClick({%H-}Sender: TObject);
    procedure btnRcvRemoteEPRSourceClick(Sender: TObject);
    procedure btnRcvRemoteSourceExtClick({%H-}Sender: TObject);
    procedure btnRcvRemoteSinkExtClick({%H-}Sender: TObject);
    procedure btnGetSourceInfoClick({%H-}Sender: TObject);
    procedure btnGetPPSStatusClick({%H-}Sender: TObject);
    procedure btnPDMEPRClick(Sender: TObject);
    procedure chkLogCSVClick(Sender: TObject);
    procedure ClearPDMessagesClick(Sender: TObject);
    procedure DataEditKeyPress(Sender: TObject; var Key: char);
    procedure dgFlagsDrawCell(Sender: TObject; aCol, aRow: Integer;
      aRect: TRect; aState: TGridDrawState);
    procedure dgFlagsGetCheckboxState(Sender: TObject; ACol, ARow: Integer;
      var Value: TCheckboxState);
    procedure gridPDOResize(Sender: TObject);
    procedure grpVADataResize(Sender: TObject);
    procedure ListBox1DrawItem(Control: TWinControl; Index: Integer;
      ARect: TRect; State: TOwnerDrawState);
    procedure ListView1CustomDrawItem(Sender: TCustomListView; Item: TListItem;
      State: TCustomDrawState; var DefaultDraw: Boolean);
    procedure ListView1KeyDown(Sender: TObject; var Key: Word;
      Shift: TShiftState);
    procedure miChartCleanClick(Sender: TObject);
    procedure PDODrawGridButtonClick(Sender: TObject; aCol, aRow: Integer
      );
    procedure PDODrawGridDrawCell(Sender: TObject; aCol, aRow: Integer;
      aRect: TRect; aState: TGridDrawState);

    procedure FormCreate({%H-}Sender: TObject);
    procedure FormClose(Sender: TObject; var CloseAction: TCloseAction);
    procedure FormDestroy(Sender: TObject);

    procedure CommandOutputScreenMouseWheel(Sender: TObject; Shift: TShiftState;
      WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
    procedure CommandOutputScreenSpecialLineMarkup(Sender: TObject; Line: integer;
      var Special: boolean; Markup: TSynSelectedColor);
  private
    LocalFS             : TFormatSettings;

    CSVLogFile          : TextFile;
    CSVLogActive        : boolean;
    CSVFmt              : TFormatSettings;

    FMessageConfirmed   : boolean;

    RealVoltageDisplay  : TdsSevenSegmentMultiDisplay;
    RealCurrentDisplay  : TdsSevenSegmentMultiDisplay;

    Vcc1VoltageDisplay  : TdsSevenSegmentMultiDisplay;
    Vcc2VoltageDisplay  : TdsSevenSegmentMultiDisplay;
    VdpVoltageDisplay   : TdsSevenSegmentMultiDisplay;
    VdmVoltageDisplay   : TdsSevenSegmentMultiDisplay;

    TemperatureDisplay  : TdsSevenSegmentMultiDisplay;

    FVoltage            : double;
    FCurrent            : double;
    FTemperature        : double;

    DUT                 : TUSBPDDevice;

    KM003CSerial        : TLazSerial;
    KM003CComport       : string;

    PDTimer             : TFPTimer;
    DataTimer           : TFPTimer;

    KM003CUSB           : TLibUsbDevice;
    Context             : TLibUsbContext;
    DeviceInterface     : TLibUsbInterface;
    OutEndPoint         : TLibUsbBulkOutEndpoint;
    InEndPoint          : TLibUsbBulkInEndpoint;

    { private declarations }
    NewUSB:TMyUSB;
    NewKM003C:TUSBController;
    procedure UpdateUSBDevice(Sender: TObject;LocalDevice:TUSBController);

    procedure SetEnable(Sender: TObject; value:boolean);
    procedure AllStop(Sender: TObject);

    function  CorrectVoltage(value:double):double;
    function  CorrectCurrent(value:double):double;

    procedure SetVoltage(value:double);
    function  GetVoltage:double;
    procedure SetCurrent(value:double);
    function  GetCurrent:double;
    procedure SetTemperature(value:double);
    function  GetTemperature:double;

    function ProcessControlMessageGUI(aMSG:TUSBPD_CONTROLMSG; aSOP:TUSBPD_SOPTYPE; aHEADER : TPDHEADER; PDData:rawbytestring):boolean;
    function ProcessDataMessageGUI(aMSG:TUSBPD_DATAMSG):boolean;
    function ProcessExtendedMessageGUI(aMSG:TUSBPD_EXTENDEDMSG):boolean;

    function SendKM003CCommand(const KM003CCommand: word; Results: PByteArray; IncludeHeaderData:boolean=false):boolean;

    procedure Connect(Sender: TObject);
    procedure DisConnect({%H-}Sender: TObject);

    procedure DataTimerTimer({%H-}Sender: TObject);
    procedure CheckTimerTimer({%H-}Sender: TObject);

    procedure KM003CStartCommandMode(em:byte);

    procedure AddMessage(const aMessage:string);

    procedure ProcessPDMessage(
      const SOPTYPE               : TUSBPD_SOPTYPE;
      const HEADER                : TPDHEADER;
      const EXTHEADER             : TPDHEADEREXTENDED;
      const PDDATA                : PByteArray
    );

  public
    property Voltage             : double read GetVoltage write SetVoltage;
    property Current             : double read GetCurrent write SetCurrent;
    property Temperature         : double read GetTemperature write SetTemperature;
  end;

var
  PowerbankMainForm: TPowerbankMainForm;

implementation

{$R *.lfm}

uses
  TAChartAxisUtils,
  TypInfo,
  IniFiles,
  StrUtils,
  DateUtils,
  Clipbrd,
  LCLType,
  km003c,
  Bits,Tools;

Const
  DevVID                       = $5FC9;
  DevPID                       = $0063;
  //DevVID                       = $2E3C;
  //DevPID                       = $5558;
  EP_IN                        = 1 or LIBUSB_ENDPOINT_IN;
  EP_OUT                       = 1 or LIBUSB_ENDPOINT_OUT;
  ConfigUSBConfiguration       = 1;
  ConfigUSBInterface           = 0;
  ConfigUSBAltInterface        = 0;

function ChangeBrightness(lIn: tColor; factor:double): TColor;
var
  lR,lG,lB: byte;
begin
  lR := Red(lIn);
  lG := Green(lIn);
  lB := Blue(lIn);
  result := RGBToColor(Round(lR*factor),Round(lG*factor),Round(lB*factor));
end;

function TMyUSB.CheckVendorProduct(const VID,PID:word):boolean;
begin
  // Allow all devices for testing !!
  //result:=true;
  result:=((VID=DevVID) AND (PID=DevPID));
end;

{ TPowerbankMainForm }

procedure TPowerbankMainForm.FormCreate(Sender: TObject);
var
  Ini     : TIniFile;
  i       : integer;
  s       : string;
  CList,CListDetails:TStringList;
begin
  LocalFS:=DefaultFormatSettings;

  LocalFS.ShortDateFormat:='dd-mm-yyyy';
  LocalFS.LongTimeFormat:='hh:nn:ss';
  LocalFS.DecimalSeparator:=',';
  LocalFS.ListSeparator:=';';

  // Fixed locale-independent formatting for the CSV log (always '.' decimals)
  CSVFmt:=DefaultFormatSettings;
  CSVFmt.DecimalSeparator:='.';
  CSVLogActive:=false;

  DUT:=TUSBPDDevice.Create;
  DUT.Cleanup;

  {$ifdef DEBUG}
  USBComLog.Visible:=false;
  USBDetailsLog.Visible:=false;
  {$endif}

  RealVoltageDisplay:=TdsSevenSegmentMultiDisplay.Create(grpVAData);
  with RealVoltageDisplay do
  begin
    Parent:=grpVAData;
    OnColor:=clAqua;
    OffColor:=ChangeBrightness(OnColor,0.1);
    DisplayCount:=6;
  end;
  RealCurrentDisplay:=TdsSevenSegmentMultiDisplay.Create(grpVAData);
  with RealCurrentDisplay do
  begin
    Parent:=grpVAData;
    OnColor:=clRed;
    OffColor:=ChangeBrightness(OnColor,0.1);
    SignDigit:=True;
    DisplayCount:=6;
  end;

  Vcc1VoltageDisplay:=TdsSevenSegmentMultiDisplay.Create(grpLineVoltages);
  with Vcc1VoltageDisplay do
  begin
    Parent:=grpLineVoltages;
    OnColor:=clAqua;
    Height:=66;
    DisplayCount:=4;
    Align:=alTop;
    Hint:='VCC1';
    ShowHint:=True;
  end;
  Vcc2VoltageDisplay:=TdsSevenSegmentMultiDisplay.Create(grpLineVoltages);
  with Vcc2VoltageDisplay do
  begin
    Parent:=grpLineVoltages;
    OnColor:=clFuchsia;
    Height:=66;
    DisplayCount:=4;
    Align:=alTop;
    Hint:='VCC2';
    ShowHint:=True;
  end;

  VdpVoltageDisplay:=TdsSevenSegmentMultiDisplay.Create(grpLineVoltages);
  with VdpVoltageDisplay do
  begin
    Parent:=grpLineVoltages;
    OnColor:=clLime;
    Height:=66;
    DisplayCount:=4;
    Align:=alTop;
    Hint:='VD+';
    ShowHint:=True;
  end;

  VdmVoltageDisplay:=TdsSevenSegmentMultiDisplay.Create(grpLineVoltages);
  with VdmVoltageDisplay do
  begin
    Parent:=grpLineVoltages;
    OnColor:=clYellow;
    Height:=66;
    DisplayCount:=4;
    Align:=alTop;
    Hint:='VD-';
    ShowHint:=True;
  end;

  TemperatureDisplay := TdsSevenSegmentMultiDisplay.Create(grpKC003CPDControl);
  with TemperatureDisplay do
  begin
    Parent:=grpKC003CPDControl;
    OnColor:=clRed;
    OffColor:=ChangeBrightness(OnColor,0.1);
    //DisplayCount:=4;
    Height:=50;
    //Width:=btnConnectKC003C.Width;
    AnchorSideLeft.Control := btnConnectKC003C;
    AnchorSideTop.Control := btnConnectKC003C;
    AnchorSideTop.Side := asrBottom;
    AnchorSideRight.Control := btnConnectKC003C;
    AnchorSideRight.Side := asrBottom;
    Anchors := [akTop, akLeft, akRight];
  end;

  Ini := TIniFile.Create( ChangeFileExt( Application.ExeName, '.ini' ) );
  try
    Self.Top          := ini.ReadInteger(Self.Name,'Top',Self.Top);
    Self.Left         := ini.ReadInteger(Self.Name,'Left',Self.Left);
    Self.Width        := ini.ReadInteger(Self.Name,'Width',Self.Width);
    Self.Height       := ini.ReadInteger(Self.Name,'Height',Self.Height);
  finally
    Ini.Free;
  end;

  KM003CComport:='';

  //if ((Length(STMComport)=0) OR (Length(HPComport)=0)) then
  begin
    CLIst:=TStringList.Create;
    try
      EnumerateCOMPorts(CLIst);
      CListDetails:=TStringList.Create;
      try
        for i:=0 to Pred(CLIst.Count) do
        begin
          CListDetails.Delimiter:=DefaultFormatSettings.ListSeparator;
          CListDetails.StrictDelimiter:=True;
          CListDetails.DelimitedText:=CLIst[i];
          (*
          for s in CListDetails do
          begin
            STMComport:=s;
          end;
          *)
          if (CListDetails.Count>=4) then
          begin
            s:=CListDetails[3];
            {$ifdef MSWINDOWS}
            s:=StringReplace(s,'COM','',[rfReplaceAll]);
            {$else}
            s:=StringReplace(s,'ttyUSB','',[rfReplaceAll]);
            {$endif MSWINDOWS}
            cmboSerialPorts.Items.Append(s);
            if (CListDetails.Count>=5) then
            begin
              s:=CListDetails[4];
              if (Pos('POWER-Z',s)=1) then KM003CComport:=CListDetails[3];
              if (Pos('APP',s)=1) then KM003CComport:=CListDetails[3];
              if (Pos('FNB-58',s)=1) then KM003CComport:=CListDetails[3];
            end;
          end;
        end;
      finally
        CListDetails.Free
      end;
    finally
      CLIst.Free;
    end;
  end;

  Ini := TIniFile.Create( ChangeFileExt( Application.ExeName, '.ini' ) );
  try
    Self.Top          := ini.ReadInteger(Self.Name,'Top',Self.Top);
    Self.Left         := ini.ReadInteger(Self.Name,'Left',Self.Left);
    Self.Width        := ini.ReadInteger(Self.Name,'Width',Self.Width);
    Self.Height       := ini.ReadInteger(Self.Name,'Height',Self.Height);
  finally
    Ini.Free;
  end;

  KM003CSerial:=TLazSerial.Create(Self);
  KM003CSerial.Async:=false;

  PDTimer:=TFPTimer.Create(Self);
  PDTimer.Enabled:=false;
  PDTimer.UseTimerThread:=false;
  PDTimer.Interval:=40;
  PDTimer.OnTimer:=@CheckTimerTimer;

  DataTimer:=TFPTimer.Create(Self);
  DataTimer.Enabled:=false;
  DataTimer.UseTimerThread:=false;
  DataTimer.Interval:=200;
  DataTimer.OnTimer:=@DataTimerTimer;

  // Create HID manager
  NewUSB:=TMyUSB.Create;
  NewUSB.OnUSBDeviceChange:=@UpdateUSBDevice;
  NewUSB.Enabled:=True;
end;

procedure TPowerbankMainForm.grpVADataResize(Sender: TObject);
begin
  RealVoltageDisplay.Top:=0;
  RealVoltageDisplay.Left:=5;

  RealVoltageDisplay.Height:=(TControl(Sender).Height)-24;
  RealVoltageDisplay.Width:=(TControl(Sender).Width DIV 2)-6;

  RealCurrentDisplay.Width:=RealVoltageDisplay.Width;
  RealCurrentDisplay.Height:=RealVoltageDisplay.Height;
  RealCurrentDisplay.Top:=RealVoltageDisplay.Top;
  RealCurrentDisplay.Left:=RealVoltageDisplay.Left+RealVoltageDisplay.Width+2;
end;

procedure TPowerbankMainForm.ListBox1DrawItem(Control: TWinControl;
  Index: Integer; ARect: TRect; State: TOwnerDrawState);
var
  lb: TListBox absolute Control;
  ts: TTextStyle;
begin
  lb.Canvas.Brush.Color := PtrInt(lb.Items.Objects[Index]);
  lb.Canvas.FillRect(ARect);

  ts := lb.Canvas.TextStyle;
  ts.Alignment := taLeftJustify;
  ts.Layout := tlCenter;
  lb.Canvas.Pen.Color := clBlack;
  lb.Canvas.TextRect(ARect, ARect.Left+2, ARect.Top, lb.Items[Index], ts);
end;

procedure TPowerbankMainForm.ListView1CustomDrawItem(Sender: TCustomListView;
  Item: TListItem; State: TCustomDrawState; var DefaultDraw: Boolean);
begin
  TListView(Sender).Canvas.Brush.Color := {%H-}PtrUInt(Item.Data);
end;

procedure TPowerbankMainForm.ListView1KeyDown(Sender: TObject; var Key: Word;
  Shift: TShiftState);
var
  s: string;
  Item: TListItem;
begin
  if (Key = VK_C) and (ssCtrl in Shift) then
  begin
    s := '';
    Item := TListView(Sender).Selected;
    while Assigned(Item) do
    begin
      //if (Item.Selected AND (Item.SubItems.Count>2)) then
      //  s := s + Item.SubItems[2] + LineEnding;
      if Item.Selected then
      begin
        if (Item.SubItems.Count>3) then
          s := s + Item.SubItems[3] + LineEnding
        else
         if (Item.SubItems.Count>0) then
           s := s + Item.SubItems[0] + LineEnding
      end;
      Item := TListView(Sender).GetNextItem(Item, sdAll, [lisSelected]);
    end;

    if s <> '' then
      Clipboard.AsText := s;
  end;
end;

procedure TPowerbankMainForm.PDODrawGridButtonClick(Sender: TObject;
  aCol, aRow: Integer);
var
  PDOVoltage      : integer;
  PDOCurrent      : integer;
  PDONumber       : byte;
  aSourcePDO      : TSOURCEPDO;
  aSinkPDO        : TSINKPDO;
  aPDOType        : TSUPPLY_TYPES;
  aAPDOType       : TAPDO_TYPES;
begin
  PDOCurrent:=0;
  PDOVoltage:=0;

  aSourcePDO.Raw:=0;
  aSinkPDO.Raw:=0;

  PDONumber:=0;

  if Sender=SourcePDODrawGrid then aSourcePDO:=DUT.SourcePDOs[aRow];
  if Sender=SourceEPRPDODrawGrid then aSourcePDO:=DUT.SourceEPRPDOs[aRow];

  if Sender=SinkPDODrawGrid then aSinkPDO:=DUT.SinkPDOs[aRow];
  if Sender=SinkEPRPDODrawGrid then aSinkPDO:=DUT.SinkEPRPDOs[aRow];


  if ((aSourcePDO.Raw>0) OR (aSinkPDO.Raw>0)) then
  begin
    PDONumber:=aRow;
    // EPRs always start at 8 !!
    if ((Sender=SourceEPRPDODrawGrid) OR (Sender=SinkEPRPDODrawGrid)) then Inc(PDONumber,7);
  end;

  if aSourcePDO.Raw>0 then
  begin
    aPDOType:=TSUPPLY_TYPES(aSourcePDO.GenericPdo.SupplyType);

    if (aPDOType=TSUPPLY_TYPES.Fixed) then
    begin
      with aSourcePDO.FixedSupplyPdo do
      begin
        PDOCurrent:=(MaximumCurrentIn10mA*10);
        PDOVoltage:=(VoltageIn50mV*50);
      end;
    end
    else
    if (aPDOType=TSUPPLY_TYPES.Variable) then
    begin
      with aSourcePDO.VariableSupplyNonBatteryPdo do
      begin
        PDOCurrent:=(MaximumCurrentIn10mA*10);
        PDOVoltage:=(MaximumVoltageIn50mV*50);
      end;
    end
    else
    if (aPDOType=TSUPPLY_TYPES.APDO) then
    begin
      aAPDOType := TAPDO_TYPES(aSourcePDO.GenericAPdo.APOType);

      if aAPDOType=TAPDO_TYPES.SPRPPS then
      begin
        with aSourcePDO.SPRPPSPDO do
        begin
          PDOCurrent:=(MaximumCurrentIn50mA*50);
          PDOVoltage:=(MaximumVoltageIn100mV*100);
        end;
      end;

      if aAPDOType=TAPDO_TYPES.EPRAVS then
      begin
        with aSourcePDO.EPRAVSPDO do
        begin
          //PDOCurrent:=(MaximumCurrentIn50mA*50);
          PDOVoltage:=(MaximumVoltageIn100mV*100);
        end;
      end;

      if aAPDOType=TAPDO_TYPES.SPRAVS then
      begin
        with aSourcePDO.SPRAVSPDO do
        begin
          PDOCurrent:=(MaximumCurrentIn10mA15V20V*10);
          //PDOVoltage:=(MaximumVoltageIn100mV*100);
        end;
      end;


    end;

    if (PDONumber=0) then exit;

    USBDebugLog.Lines.Append('Requesting Source PDO #'+InttoStr(PDONumber)+' at '+InttoStr(PDOVoltage)+'mV and '+InttoStr(PDOCurrent)+'mA.');

    //KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDREQSIMPLE].Command,[PDONumber]));
    KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDREQEXT].Command,[PDONumber,PDOVoltage,PDOCurrent]));
  end;

  (*
  if aSinkPDO.Raw>0 then
  begin
    aPDOType:=TSUPPLY_TYPES(aSinkPDO.GenericPdo.SupplyType);

    if (aPDOType=TSUPPLY_TYPES.Fixed) then
    begin
      with aSinkPDO.FixedSupplyPdo do
      begin
        PDOCurrent:=(OperationalCurrentIn10mA*10);
        PDOVoltage:=(VoltageIn50mV*50);
      end;
    end
    else
    if (aPDOType=TSUPPLY_TYPES.Variable) then
    begin
      with aSinkPDO.VariableSupplyNonBatteryPdo do
      begin
        PDOCurrent:=(OperationalCurrentIn10mA*10);
        PDOVoltage:=(MaximumVoltageIn50mV*50);
      end;
    end
    else
    if (aPDOType=TSUPPLY_TYPES.APDO) then
    begin
      aAPDOType := TAPDO_TYPES(aSinkPDO.GenericAPdo.APOType);

      if aAPDOType=TAPDO_TYPES.SPRPPS then
      begin
        with aSinkPDO.SPRPPSPDO do
        begin
          PDOCurrent:=(MaximumCurrentIn50mA*50);
          PDOVoltage:=(MaximumVoltageIn100mV*100);
        end;
      end;

      if aAPDOType=TAPDO_TYPES.EPRAVS then
      begin
        with aSinkPDO.EPRAVSPDO do
        begin
          PDOVoltage:=(MaximumVoltageIn100mV*100);
        end;
      end;

    end;

    if (PDONumber=0) then exit;

    USBDebugLog.Lines.Append('Requesting Sink PDO #'+InttoStr(PDONumber)+' at '+InttoStr(PDOVoltage)+'mV and '+InttoStr(PDOCurrent)+'mA.');
  end;
  *)

end;

procedure TPowerbankMainForm.PDODrawGridDrawCell(Sender: TObject; aCol,
  aRow: Integer; aRect: TRect; aState: TGridDrawState);
var
  aDrawGrid      : TDrawGrid;
  s              : string;
  aSourcePDO     : TSOURCEPDO;
  aSinkPDO       : TSINKPDO;
  aPDOType       : TSUPPLY_TYPES;
  aAPDOType      : TAPDO_TYPES;

begin
  if ((aRow>0) AND (aCol>0)) then
  begin
    aDrawGrid:=TDrawGrid(Sender);
    s:='';
    if (aCol=1) then
    begin
      if ((Sender=SourceEPRPDODrawGrid) OR (Sender=SinkEPRPDODrawGrid)) then s:='EPDO #'+InttoStr(aRow);
      if ((Sender=SourcePDODrawGrid) OR (Sender=SinkPDODrawGrid)) then s:='PDO #'+InttoStr(aRow);
    end
    else
    begin
      s:='-';
      // aRow == PDO index !!
      // Easy ... ;-)

      if ((Sender=SourcePDODrawGrid) OR (Sender=SourceEPRPDODrawGrid)) then
      begin
        if (Sender=SourcePDODrawGrid) then aSourcePDO:=DUT.SourcePDOs[aRow];
        if (Sender=SourceEPRPDODrawGrid) then aSourcePDO:=DUT.SourceEPRPDOs[aRow];
        if (aSourcePDO.Raw>0) then
        begin
          aPDOType:=TSUPPLY_TYPES(aSourcePDO.GenericPdo.SupplyType);
          if aPDOType=TSUPPLY_TYPES.APDO then aAPDOType := TAPDO_TYPES(aSourcePDO.GenericAPdo.APOType);
          if (aCol=2) then
          begin
            s:=SUPPLY_TYPES[aPDOType];
            if aPDOType=TSUPPLY_TYPES.APDO then
            begin
              s:=APDO_TYPES[aAPDOType];
            end;
          end;
        end;
      end;

      if ((Sender=SinkPDODrawGrid) OR (Sender=SinkEPRPDODrawGrid)) then
      begin
        if (Sender=SinkPDODrawGrid) then aSinkPDO:=DUT.SinkPDOs[aRow];
        if (Sender=SinkEPRPDODrawGrid) then aSinkPDO:=DUT.SinkEPRPDOs[aRow];
        if (aSinkPDO.Raw>0) then
        begin
          aPDOType:=TSUPPLY_TYPES(aSinkPDO.GenericPdo.SupplyType);
          if (aCol=2) then s:=SUPPLY_TYPES[aPDOType];
        end;
      end;


      if Sender=SinkPDODrawGrid then
      begin
        if (aSinkPDO.Raw>0) then
        begin
          if (aPDOType=TSUPPLY_TYPES.Fixed) then
          begin
            with aSinkPDO.FixedSupplyPdo do
            begin
              if aCol=4 then s:=InttoStr(OperationalCurrentIn10mA*10)+ ' mA';
              if aCol=3 then s:=FloattoStrF(VoltageIn50mV*0.05,ffFixed,8,1)+' Volt';
            end;
          end
          else
          if (aPDOType=TSUPPLY_TYPES.Battery) then
          begin
            with aSinkPDO.BatterySupplyPdo do
            begin
              if aCol=5 then s:=UIntToStr(MaximumAllowablePowerIn250mW*250)+ 'mW';
              if aCol=3 then s:=
                FloattoStrF(MinimumVoltageIn50mV*0.05,ffFixed,8,2)+
                '-'+
                FloattoStrF(MaximumVoltageIn50mV*0.05,ffFixed,8,2)+
                ' Volt';
            end;
          end
          else
          if (aPDOType=TSUPPLY_TYPES.Variable) then
          begin
            with aSinkPDO.VariableSupplyNonBatteryPdo do
            begin
              if aCol=4 then s:=InttoStr(OperationalCurrentIn10mA*10)+ 'mA';
              if aCol=3 then s:=
                FloattoStrF(MinimumVoltageIn50mV*0.05,ffFixed,8,2)+
                '-'+
                FloattoStrF(MaximumVoltageIn50mV*0.05,ffFixed,8,2)+
                ' Volt';
            end;
          end;
        end;
      end;


      //if Sender=SourcePDODrawGrid then
      begin
        if (aSourcePDO.Raw>0) then
        begin
          if (aPDOType=TSUPPLY_TYPES.Fixed) then
          begin
            with aSourcePDO.FixedSupplyPdo do
            begin
              if aCol=4 then s:=InttoStr(MaximumCurrentIn10mA*10)+ ' mA';
              if aCol=3 then s:=InttoStr(VoltageIn50mV*50 DIV 1000)+' Volt';
            end;
          end
          else
          if (aPDOType=TSUPPLY_TYPES.Variable) then
          begin
            with aSourcePDO.VariableSupplyNonBatteryPdo do
            begin
              if aCol=4 then s:=InttoStr(MaximumCurrentIn10mA*10)+ ' mA';
              if aCol=3 then s:=InttoStr(MaximumVoltageIn50mV*50 DIV 1000)+' Volt';
            end;
          end
          else
          if (aPDOType=TSUPPLY_TYPES.APDO) then
          begin
            with aSourcePDO.SPRPPSPDO do
            begin
              if aCol=4 then s:=InttoStr(MaximumCurrentIn50mA*50)+ 'mA';
              if aCol=3 then s:=
                FloattoStrF(MinimumVoltageIn100mV*0.1,ffFixed,8,1)+
                '-'+
                FloattoStrF(MaximumVoltageIn100mV*0.1,ffFixed,8,1)+
                ' Volt';
            end;
          end;

        end;
      end;

      (*
      if Sender=SourceEPRPDODrawGrid then
      begin
        if (aSourcePDO.Raw>0) then
        begin
          if (aPDOType=TSUPPLY_TYPES.Fixed) then
          begin
            with aSourcePDO.FixedSupplyPdo do
            begin
              if aCol=4 then s:=InttoStr(MaximumCurrentIn10mA*10)+ ' mA';
              if aCol=3 then s:=InttoStr(VoltageIn50mV*50 DIV 1000)+' Volt';
            end;
          end

          if (aPDOType=TSUPPLY_TYPES.APDO) then
          begin
            if (TAPDO_TYPES(aSourcePDO.GenericAPdo.APOType)=TAPDO_TYPES.SPRPPS) then
            begin
              with aSourcePDO.SPRPPSPDO do
              begin
                if aCol=4 then s:=InttoStr(MaximumCurrentIn50mA*50)+ ' mA';
                if aCol=3 then s:=
                  FloattoStrF(MinimumVoltageIn100mV*0.1,ffFixed,8,1)+
                  '-'+
                  FloattoStrF(MaximumVoltageIn100mV*0.1,ffFixed,8,1)+
                  ' Volt';
              end;
            end;

            if (TAPDO_TYPES(aSourcePDO.GenericAPdo.APOType)=TAPDO_TYPES.EPRAVS) then
            begin
              with aSourcePDO.EPRAVSPDO do
              begin
                if aCol=4 then s:=
                   FloattoStrF(MinimumVoltageIn100mV*0.1,ffFixed,8,1)+
                   '-'+
                   FloattoStrF(MaximumVoltageIn100mV*0.1,ffFixed,8,1)+
                   ' Volt';
                if aCol=3 then s:=InttoStr(PDPInW)+' Watt';
              end;
            end;
          end;
        end;
      end;
      *)
    end;

    (*
    if DI then
    begin
      // We have invalid data
      // Show it by painting red !
      aDrawGrid.Canvas.Font.Color:=clWhite;
      aDrawGrid.Canvas.Font.Style:=[fsBold];
      aDrawGrid.Canvas.Brush.Color:=clRed;
      aDrawGrid.Canvas.FillRect(ARect);
    end;
    *)
    InflateRect(ARect, -constCellpadding, -constCellPadding);

    if (((Sender=SourcePDODrawGrid) AND (DUT.RDOPosition=aRow)) OR ((Sender=SourceEPRPDODrawGrid) AND (DUT.RDOPosition=aRow+7))) then
    begin
      aDrawGrid.Canvas.Font.Color:=clRed;
      aDrawGrid.Canvas.Font.Style:=[fsBold];
    end;

    aDrawGrid.Canvas.TextRect(ARect, ARect.Left, ARect.Top, s);
  end;
end;

procedure TPowerbankMainForm.btnCleanLogsClick(Sender: TObject);
begin
  USBComLog.Lines.Clear;
  USBDetailsLog.Lines.Clear;
  USBDebugLog.Lines.Clear;
end;

procedure TPowerbankMainForm.chkLogCSVClick(Sender: TObject);
begin
  if chkLogCSV.Checked then
  begin
    if CSVLogActive then exit; // already logging
    // Suggest a timestamped default name, but let the user pick the path
    SaveDialogCSV.FileName:='powerz_log_'+FormatDateTime('yyyymmdd_hhnnss',Now)+'.csv';
    if SaveDialogCSV.Execute then
    begin
      AssignFile(CSVLogFile,SaveDialogCSV.FileName);
      try
        Rewrite(CSVLogFile);
        WriteLn(CSVLogFile,'timestamp,voltage_V,current_A,power_W,temp_C');
        Flush(CSVLogFile);
        CSVLogActive:=true;
        USBDebugLog.Lines.Append('CSV logging started: '+SaveDialogCSV.FileName);
      except
        on E: Exception do
        begin
          CSVLogActive:=false;
          chkLogCSV.Checked:=false;
          MessageDlg('Could not open log file:'+chr(13)+E.Message,mtError,[mbOK],0);
        end;
      end;
    end
    else
      chkLogCSV.Checked:=false; // user cancelled the save dialog
  end
  else
  begin
    if CSVLogActive then
    begin
      CloseFile(CSVLogFile);
      CSVLogActive:=false;
      USBDebugLog.Lines.Append('CSV logging stopped.');
    end;
  end;
end;

procedure TPowerbankMainForm.btnConnectKC003CClick(Sender: TObject);
begin
  TButton(Sender).Enabled:=false;
  try
    Connect(Sender);
    PDTimer.Enabled:=True;
    DataTimer.Enabled:=True;
  finally
    TButton(Sender).Enabled:=true;
  end;
end;

procedure TPowerbankMainForm.btnConnectSTM32Click(Sender: TObject);
begin
  TButton(Sender).Enabled:=false;
  try
    Connect(Sender);
  finally
    TButton(Sender).Enabled:=true;
  end;
end;

procedure TPowerbankMainForm.btnGetStatusClick(Sender: TObject);
begin
  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDCMD].Command,[USBPD_CONTROLMSG_GET_STATUS]));
end;

procedure TPowerbankMainForm.btnKC003CEnterCommandModeClick(Sender: TObject);
begin
  KM003CStartCommandMode(2);
end;

procedure TPowerbankMainForm.btnKC003CRcvRemoteSinkClick(Sender: TObject);
var
  i:integer;
begin
  for i:=1 to MAXPDO do DUT.SinkPDOs[i].Raw:=0;
  for i:=1 to MAXEPRPDO do DUT.SinkEPRPDOs[i].Raw:=0;
  SinkPDODrawGrid.Invalidate;
  SinkEPRPDODrawGrid.Invalidate;

  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDCMD].Command,[USBPD_CONTROLMSG_GET_SNK_CAP]));
end;

procedure TPowerbankMainForm.btnKC003CRcvRemoteSourceClick(Sender: TObject);
var
  s,t:AnsiString;
  data:TStringList;
  i:integer;
begin
  for i:=1 to MAXPDO do DUT.SourcePDOs[i].Raw:=0;
  for i:=1 to MAXEPRPDO do DUT.SourceEPRPDOs[i].Raw:=0;

  grpPDOs.Invalidate;
  grpEPRPDOs.Invalidate;

  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDCMD].Command,[USBPD_CONTROLMSG_GET_SRC_CAP]));

  if ((NOT Assigned(KM003CUSB)) OR (NOT Assigned(KM003CUSB.Handle))) then
  begin
    s:=KM003CSerial.ReadString(250);
    data:=TStringList.Create;
    try
      data.Delimiter:=#$0A;
      data.StrictDelimiter:=True;
      data.DelimitedText:=s;
      i:=data.Count;
      for s in data do
      begin
        t:=s;
      end;
    finally
      data.Free;
    end;

    //'ok'#$0A'max power 0W'#$0A'Fixed:     5.00V 3.00A'#$0A'Fixed:     9.00V 3.00A'#$0A'Fixed:    12.00V 3.00A'#$0A'Fixed:    15.00V 3.00A'#$0A'Fixed:    20.00V 5.00A'#$0A'PPS: 3.30-21.00V 5.00A'#$0A'cc1 attach'#$0A'pdo:6'#$0B','#$91#$81#$08','#$D1#$02#$00','#$C1#$03#$00','#$B1#$04#$00',A'#$06#$00'<!'#$A4#$C1#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$00#$0A'ready:5200mV,0mA'#$0A

    (*
    NumberSRCPDO:=NumberOfDataObjects;
    for i:=1 to NumberSRCPDO do
    begin
      for j:=0 to 3 do DUT.SourcePDOs[i].Bytes[j]:=data^[j+(i-1)*4];
    end;
    *)
  end;
end;

procedure TPowerbankMainForm.btnKC003CResetClick(Sender: TObject);
begin
  DUT.Cleanup;
  grpPDOs.Invalidate;
  grpEPRPDOs.Invalidate;
  grpPowerStatus.Invalidate;
  TabSheet1.Invalidate;
  KM003CSerial.WriteString(KC003CCommand[TKC003CCOMMAND.RESET].Command);
end;

procedure TPowerbankMainForm.btnRcvRemoteEPRSourceClick(Sender: TObject);
var
  SOPHeader:TPDHEADER;
  SOPHeaderExtended:TPDHEADEREXTENDED;
  GBDB:TGBDB;
  EPRMDO:TEPRMDO;
  DWordData:TDWordData;
  ByteData:TByteData;
  Data:string;
  j:integer;
begin
  (*
  // Create Header to send the EPR_Mode_Enter Message
  SOPHeader.Raw:=0;
  SOPHeader.Data.Message_Type:=Ord(USBPD_DATAMSG_EPR_MODE);
  SOPHeader.Data.Specification_Revision:=2; // Revision 3.0/3.1+
  SOPHeader.Data.Port_Power_Role:=0; // We are the sink
  SOPHeader.Data.Number_of_Data_Objects:=1;
  SOPHeader.Data.Extended:=0;
  SOPHeader.Data.MessageID:=001;

  // Create DataObject
  EPRMDO.Raw:=0;
  EPRMDO.Data.Action:=USBPD_EPRMDO_ACTION_ENTERSINK; // Action: 01h - Enter


  // Add SOP
  Data:=InttoHex(Ord(SOP),2);
  // Add Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeader.Bytes[j],2);
  // Add DataObject
  for j:=0 to 3 do Data:=Data+InttoHex(EPRMDO.Bytes[j],2);

  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDDATA].Command,[Data]));
  *)

  // CSend the EPR_Get_Source_Cap Message
  // Create Header
  SOPHeader.Raw:=0;
  SOPHeader.Data.Message_Type:=Ord(USBPD_EXTMSG_EXTENDED_CONTROL);
  SOPHeader.Data.Specification_Revision:=2; // Revision 3.0/3.1+
  SOPHeader.Data.Port_Power_Role:=0; // We are the sink
  SOPHeader.Data.Number_of_Data_Objects:=1;
  SOPHeader.Data.Extended:=1;
  SOPHeader.Data.MessageID:=002;
  // Create Extended Header
  SOPHeaderExtended.Raw:=0;
  SOPHeaderExtended.Data.Data_Size:=1;

  // Create DataObject
  ByteData.Raw:=1;

  // Add SOP
  Data:=InttoHex(Ord(SOP),2);
  // Add Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeader.Bytes[j],2);
  // Add Extended Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeaderExtended.Bytes[j],2);
  // Add DataObject
  for j:=0 to 0 do Data:=Data+InttoHex(ByteData.Raw,2);

  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDDATA].Command,[Data]));


  (*

  // Create Header
  SOPHeader.Raw:=0;
  SOPHeader.Data.Message_Type:=Ord(USBPD_EXTMSG_EPR_SOURCE_CAPABILITIES);
  SOPHeader.Data.Specification_Revision:=2;
  SOPHeader.Data.Port_Power_Role:=0;
  SOPHeader.Data.Number_of_Data_Objects:=2;
  SOPHeader.Data.Extended:=1;

  // Create Extended Header
  SOPHeaderExtended.Raw:=0;
  SOPHeaderExtended.Data.Data_Size:=9;
  SOPHeaderExtended.Data.Chunked:=1;

  // Create DataObject
  DWordData.Raw:=0;
  GBDB.Raw:=0;
  DWordData.Bytes[0]:=GBDB.Raw;

  // Add SOP
  Data:=InttoHex(Ord(SOP),2);
  // Add Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeader.Bytes[j],2);
  // Add Extended Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeaderExtended.Bytes[j],2);
  // Add DataObject
  //Data:=Data+InttoHex(GBDB.Raw,2);
  //for j:=0 to 3 do Data:=Data+InttoHex(DWordData.Bytes[j],2);

  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDDATA].Command,[Data]));

  //KM003CSerial.WriteString('pd data=0B8000800000');

  //KM003CSerial.WriteString('pd data=21800100060001');
  //sleep(2000);
  //KM003CSerial.WriteString('pd data=0F800100FF000191');
  //sleep(2000);
  //KM003CSerial.WriteString('pd data=0B840000');
  *)

end;

procedure TPowerbankMainForm.btnBatteryStatusClick(Sender: TObject);
const
  BATTNUMBER = 0;
var
  SOPHeader:TPDHEADER;
  SOPHeaderExtended:TPDHEADEREXTENDED;
  GBDB:TGBDB;
  DWordData:TDWordData;
  Data:string;
  j:integer;
begin
  vleBatteryData.Values['SOC']:='';

  // Create Header
  SOPHeader.Raw:=$0000;
  SOPHeader.Data.Message_Type:=Ord(USBPD_EXTMSG_GET_BATTERY_STATUS);
  SOPHeader.Data.Specification_Revision:=2;
  SOPHeader.Data.Port_Power_Role:=0;
  SOPHeader.Data.Number_of_Data_Objects:=1;
  SOPHeader.Data.Extended:=1;
  // Create Extended Header
  SOPHeaderExtended.Raw:=$0000;
  SOPHeaderExtended.Data.Data_Size:=1;
  SOPHeaderExtended.Data.Chunked:=1;
  // Create DataObject
  DWordData.Raw:=0;
  GBDB.Raw:=0;
  GBDB.Data.FixedBatteries:=0;
  DWordData.Bytes[0]:=GBDB.Raw;
  // Add SOP
  Data:=InttoHex(Ord(SOP),2);
  // Add Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeader.Bytes[j],2);
  // Add Extended Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeaderExtended.Bytes[j],2);
  // Add DataObject
  for j:=0 to 3 do Data:=Data+InttoHex(DWordData.Bytes[j],2);
  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDDATA].Command,[Data]));
end;

procedure TPowerbankMainForm.btnBatteryCapabilitiesClick(Sender: TObject);
const
  BATTNUMBER = 0;
var
  SOPHeader:TPDHEADER;
  SOPHeaderExtended:TPDHEADEREXTENDED;
  GBDB:TGBDB;
  DWordData:TDWordData;
  Data:string;
  j:integer;
begin
  vleBatteryData.Values['VID']:='';
  vleBatteryData.Values['Type']:='';
  vleBatteryData.Values['Capacity']:='';

  // Create Header
  SOPHeader.Raw:=0;
  SOPHeader.Data.Message_Type:=Ord(USBPD_EXTMSG_GET_BATTERY_CAP);
  SOPHeader.Data.Specification_Revision:=2;
  SOPHeader.Data.Port_Power_Role:=0;
  SOPHeader.Data.Number_of_Data_Objects:=2;
  SOPHeader.Data.Extended:=1;

  // Create Extended Header
  SOPHeaderExtended.Raw:=0;
  SOPHeaderExtended.Data.Data_Size:=9;
  SOPHeaderExtended.Data.Chunked:=1;

  // Create DataObject
  DWordData.Raw:=0;
  GBDB.Raw:=0;
  DWordData.Bytes[0]:=GBDB.Raw;

  // Add SOP
  Data:=InttoHex(Ord(SOP),2);
  // Add Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeader.Bytes[j],2);
  // Add padding
  //for j:=0 to 1 do Data:=Data+InttoHex(0,2);
  // Add Extended Header
  for j:=0 to 1 do Data:=Data+InttoHex(SOPHeaderExtended.Bytes[j],2);
  // Add DataObject
  Data:=Data+InttoHex(GBDB.Raw,2);
  for j:=0 to 3 do Data:=Data+InttoHex(DWordData.Bytes[j],2);

  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDDATA].Command,[Data]));
end;

procedure TPowerbankMainForm.btnRcvRemoteSourceExtClick(Sender: TObject);
begin
  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDCMD].Command,[USBPD_CONTROLMSG_GET_SRC_CAPEXT]));
end;

procedure TPowerbankMainForm.btnRcvRemoteSinkExtClick(Sender: TObject);
begin
  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDCMD].Command,[USBPD_CONTROLMSG_GET_SNK_CAPEXT]));
end;

procedure TPowerbankMainForm.btnGetSourceInfoClick(Sender: TObject);
begin
  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDCMD].Command,[USBPD_CONTROLMSG_GET_SOURCE_INFO]));
end;

procedure TPowerbankMainForm.btnGetPPSStatusClick(Sender: TObject);
begin
  vlePPS.Values['Output Voltage']:='';
  vlePPS.Values['Output Current']:='';
  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDCMD].Command,[USBPD_CONTROLMSG_GET_PPS_STATUS]));
end;

procedure TPowerbankMainForm.btnPDMEPRClick(Sender: TObject);
begin
  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDMSETTYPE].Command,[{PD 3.1=}2,{50V5A-EPRAVS=}2]));
end;

procedure TPowerbankMainForm.ClearPDMessagesClick(Sender: TObject);
begin
  ListBox1.Clear;
  ListView1.Clear;
  CommandOutputScreen.ClearAll;
end;

procedure TPowerbankMainForm.DataEditKeyPress(Sender: TObject; var Key: char);
begin
  if (not CharInSet(Key,[#8, '0'..'9', '-', FormatSettings.DecimalSeparator])) then
  begin
    Key := #0;
  end
  else if (Key = FormatSettings.DecimalSeparator) and
          (Pos(Key, (Sender as TEdit).Text) > 0) then
  begin
    Key := #0;
  end;
  {
  else if (Key = '-') and
          ((Sender as TEdit).SelStart <> 0) then
  begin
    ShowMessage('Only allowed at beginning of number: ' + Key);
    Key := #0;
  end;
  }
end;

procedure TPowerbankMainForm.dgFlagsDrawCell(Sender: TObject; aCol,
  aRow: Integer; aRect: TRect; aState: TGridDrawState);
var
  s:string;
begin
  if aCol=1 then
  begin
    case aRow of
      0: s:='DRS';
      1: s:='UCC';
      2: s:='UP';
      3: s:='EPR';
      4: s:='DRP';
    end;
  end;
  if aCol=2 then
  begin
    case aRow of
      0: s:='Data Role Swap';
      1: s:='Usb Communication Capable';
      2: s:='Unconstrained Power';
      3: s:='EPRMode Capable';
      4: s:='Dual Role Power';
    end;
  end;

  if aCol in [1,2] then
  begin
    InflateRect(ARect, -constCellpadding, -constCellPadding);
    TDrawGrid(Sender).Canvas.TextRect(ARect, ARect.Left, ARect.Top, s);
  end;

end;

procedure TPowerbankMainForm.dgFlagsGetCheckboxState(Sender: TObject; ACol,
  ARow: Integer; var Value: TCheckboxState);
var
  aPDO:TSOURCEPDO;
  state:boolean;
begin
  if aCol=0 then
  begin
    state:=false;
    aPDO:=DUT.GetFixed5VSRCPDO;
    case aRow of
      0: state:=(aPDO.FixedSupplyPdo.DataRoleSwap=1);
      1: state:=(aPDO.FixedSupplyPdo.UsbCommunicationCapable=1);
      2: state:=(aPDO.FixedSupplyPdo.UnconstrainedPower=1);
      3: state:=(aPDO.FixedSupplyPdo.EPRModeCapable=1);
      4: state:=(aPDO.FixedSupplyPdo.DualRolePower=1);
    end;
    if state then Value:=TCheckboxState.cbChecked else Value:=TCheckboxState.cbUnchecked;
  end;

end;

procedure TPowerbankMainForm.FormClose(Sender: TObject; var CloseAction: TCloseAction);
var
  Ini : TIniFile;
begin
    if (false) then
    begin
      CloseAction :=CaNone;
    end
    else if MessageDlg ('Are you REALLY SURE you want to exit ?'+
                    chr(13)+'(This is your last change to stay with us!)',
                    mtConfirmation, [mbYes,mbNo],0)=idNo
       then CloseAction :=CaNone
       else
       begin
         SetEnable(Sender,false);

         AllStop(Sender);

         Ini := TIniFile.Create( ChangeFileExt( Application.ExeName, '.ini' ) );
         try
           ini.WriteInteger(Self.Name,'Top',Self.Top);
           ini.WriteInteger(Self.Name,'Left',Self.Left);
           ini.WriteInteger(Self.Name,'Width',Self.Width);
           ini.WriteInteger(Self.Name,'Height',Self.Height);
         finally
           Ini.Free;
         end;

         DisConnect(Sender);

         CloseAction:=caFree;
       end;
end;

procedure TPowerbankMainForm.FormDestroy(Sender: TObject);
begin
  if CSVLogActive then
  begin
    CloseFile(CSVLogFile);
    CSVLogActive:=false;
  end;
  NewUSB.Free;
  DUT.Free;
end;

procedure TPowerbankMainForm.SetEnable(Sender: TObject; value:boolean);
begin
  if Sender<>nil then
  begin
    if (Sender<>cmboSerialPorts) then cmboSerialPorts.Enabled:=value;
    Application.ProcessMessages;
  end;
end;


procedure TPowerbankMainForm.gridPDOResize(Sender: TObject);
var
  aGrid:TStringGrid;
begin
  aGrid:=TStringGrid(Sender);
  aGrid.Height:=aGrid.DefaultRowHeight*aGrid.RowCount+4;
end;

function TPowerbankMainForm.CorrectVoltage(value:double):double;
begin
  result:=value;
end;
function TPowerbankMainForm.CorrectCurrent(value:double):double;
begin
  result:=value;
end;

procedure TPowerbankMainForm.SetVoltage(value:double);
begin
  if (FVoltage<>value) then
  begin
    FVoltage:=value;
    RealVoltageDisplay.Value:=value;
  end;
end;

function  TPowerbankMainForm.GetVoltage:double;
begin
  result:=FVoltage;
end;

procedure TPowerbankMainForm.SetCurrent(value:double);
begin
  if (FCurrent<>value) then
  begin
    FCurrent:=value;
    RealCurrentDisplay.Value:=value;
  end;
end;

function  TPowerbankMainForm.GetCurrent:double;
begin
  result:=FCurrent;
end;

procedure TPowerbankMainForm.SetTemperature(value:double);
begin
  if (FTemperature<>value) then
  begin
    FTemperature:=value;
    TemperatureDisplay.Value:=value;
  end;
end;

function  TPowerbankMainForm.GetTemperature:double;
begin
  result:=FTemperature;
end;

function TPowerbankMainForm.ProcessControlMessageGUI(aMSG:TUSBPD_CONTROLMSG; aSOP:TUSBPD_SOPTYPE; aHEADER: TPDHEADER; PDData:rawbytestring):boolean;
var
  enumname:string;
  ListItem : TListItem;
begin
  result:=true;

  Str(aMSG,enumname);
  if (NOT (HidePDGoodCRC.Checked AND (aMSG=TUSBPD_CONTROLMSG.USBPD_CONTROLMSG_GOODCRC))) then
  begin
    USBDebugLog.Lines.Append('PD control: '+enumname+'.');
    //ColorListBox1.AddItem('Ctrl: '+TUSBPD_CONTROLMSG_DATAS[aMSG].Name,TObject(TUSBPD_CONTROLMSG_DATAS[aMSG].Color));
    ListBox1.Items.AddObject('Ctrl: '+TUSBPD_CONTROLMSG_DATAS[aMSG].Name, TObject(PtrInt(TUSBPD_CONTROLMSG_DATAS[aMSG].Color)));

    //ListView1.BeginUpdate;
    //ListView1.Items.BeginUpdate;
    ListItem := ListView1.Items.Add;
    ListItem.Data:={%H-}Pointer(TUSBPD_CONTROLMSG_DATAS[aMSG].Color);
    ListItem.Caption := InttoStr(ListItem.Index);
    ListItem.SubItems.Add('Ctrl : '+TUSBPD_CONTROLMSG_DATAS[aMSG].Name);
    Str(aSOP,enumname);
    ListItem.SubItems.Add(enumname);
    ListItem.SubItems.Add(DIRECTION[aHEADER.Data.Port_Power_Role=1]);
    ListItem.SubItems.Add(PDData);
    {$ifdef Windows}
    if ListView1.Items.Count > 0 then
      SendMessage(ListView1.Handle, LVM_ENSUREVISIBLE, ListView1.Items.Count - 1, 0);
    {$else}
    if ListView1.Items.Count > 0 then
      ListView1.Items[ListView1.Items.Count - 1].MakeVisible(False);
    {$endif}

    //ListView1.Items.EndUpdate;
    //ListView1.EndUpdate;
  end;
end;

function TPowerbankMainForm.ProcessDataMessageGUI(aMSG:TUSBPD_DATAMSG):boolean;
var
  s:string;
  enumname:string;
  ListItem : TListItem;
begin
  result:=true;
  ListBox1.AddItem('Data: '+TUSBPD_DATAMSG_DATAS[aMSG].Name,TObject(PtrInt(TUSBPD_DATAMSG_DATAS[aMSG].Color)));

  (*
  //ListView1.BeginUpdate;
  //ListView1.Items.BeginUpdate;
  ListItem := ListView1.Items.Add;

  ListItem.Data:={%H-}Pointer(TUSBPD_DATAMSG_DATAS[aMSG].Color);
  ListItem.Caption := InttoStr(ListItem.Index);
  ListItem.SubItems.Add('Data: '+TUSBPD_DATAMSG_DATAS[aMSG].Name);
  Str(aSOP,enumname);
  ListItem.SubItems.Add(enumname);
  ListItem.SubItems.Add(PDData);

  {$ifdef Windows}
  if ListView1.Items.Count > 0 then
    SendMessage(ListView1.Handle, LVM_ENSUREVISIBLE, ListView1.Items.Count - 1, 0);
  {$else}
  if ListView1.Items.Count > 0 then
    ListView1.Items[ListView1.Items.Count - 1].MakeVisible(False);
  {$endif}

  //ListView1.Items.EndUpdate;
  //ListView1.EndUpdate;
  *)

  case aMSG of
    USBPD_DATAMSG_SRC_CAPABILITIES:
      begin
        SourcePDODrawGrid.Invalidate;
      end;
    USBPD_DATAMSG_SNK_CAPABILITIES:
      begin
        SinkPDODrawGrid.Invalidate;
      end;
    USBPD_DATAMSG_REQUEST:
    begin
      s:='Official Received RDO.'+#13#10;
      s:=s+DUT.GetRDOInfo;
      USBDebugLog.Lines.Append(s);
    end;
    USBPD_DATAMSG_BATTERY_STATUS:
    begin
      if DUT.BatteryStatus.Data.BatterySOC100mWh=$FFFF then
        vleBatteryData.Values['SOC']:='SOC unknown'
      else
        vleBatteryData.Values['SOC']:=InttoStr(DUT.BatteryStatus.Data.BatterySOC100mWh);
    end;
    USBPD_DATAMSG_VENDOR_DEFINED:
    begin
      if DUT.VDM_Header.GenericVDM.VDMType=1 then
      begin
        if (DUT.VDM_Header.StructuredVDM.Command=Ord(TVDMCommands.DiscoverIdentity)) then s:=s+'Discover Identity. ';
        if (DUT.VDM_Header.StructuredVDM.Command=Ord(TVDMCommands.DiscoverSVIDs)) then s:=s+'Discover SVIDs. ';
        if (DUT.VDM_Header.StructuredVDM.Command=Ord(TVDMCommands.DiscoverModes)) then s:=s+'Discover Modes. ';

        if (DUT.VDO_ID.SOPProductTypeUFP=3) then
        begin
          s:=s+'Passive cable.'+#13#10;
        end;
        if (DUT.VDO_ID.SOPProductTypeUFP=4) then
        begin
          s:=s+'Active cable.'+#13#10;
        end;
        s:=s+DUT.GetCableInfo;
        USBDebugLog.Lines.Append(s);
      end;
    end;
    USBPD_DATAMSG_EPR_MODE:
    begin
      s:=s+'EPR mode message: '+DUT.EPRModeInfo;
      USBDebugLog.Lines.Append(s);
    end
    else
    begin
      result:=false;
    end;
  end;
end;

function TPowerbankMainForm.ProcessExtendedMessageGUI(aMSG:TUSBPD_EXTENDEDMSG):boolean;
var
  j:integer;
  aFlag:TByteData;
  enumname:string;
  ListItem : TListItem;
begin
  result:=true;

  if (NOT (HidePDCtrl.Checked AND (aMSG=TUSBPD_EXTENDEDMSG.USBPD_EXTMSG_EXTENDED_CONTROL))) then
  begin
    ListBox1.AddItem('Ext: '+TUSBPD_EXTENDEDMSG_DATAS[aMSG].Name,TObject(PtrInt(TUSBPD_EXTENDEDMSG_DATAS[aMSG].Color)));

    (*

    //ListView1.BeginUpdate;
    //ListView1.Items.BeginUpdate;
    ListItem := ListView1.Items.Add;

    ListItem.Data:={%H-}Pointer(TUSBPD_EXTENDEDMSG_DATAS[aMSG].Color);
    ListItem.Caption := InttoStr(ListItem.Index);
    ListItem.SubItems.Add('Ext: '+TUSBPD_EXTENDEDMSG_DATAS[aMSG].Name);
    Str(aSOP,enumname);
    ListItem.SubItems.Add(enumname);
    ListItem.SubItems.Add(PDData);

    {$ifdef Windows}
    if ListView1.Items.Count > 0 then
      SendMessage(ListView1.Handle, LVM_ENSUREVISIBLE, ListView1.Items.Count - 1, 0);
    {$else}
    if ListView1.Items.Count > 0 then
      ListView1.Items[ListView1.Items.Count - 1].MakeVisible(False);
    {$endif}


    //ListView1.Items.EndUpdate;
    //ListView1.EndUpdate;
    *)
  end;

  case aMSG of
    USBPD_EXTMSG_SOURCE_CAPABILITIES_EXTENDED:
    begin
      with DUT.SRCExtended.Data do
      begin
        j:=VID;
        vleSourceExtended.Values['VID']:=InttoStr(j)+' ('+DUT.GetVID(j)+')';
        vleSourceExtended.Values['PID']:=InttoStr(PID);
        vleSourceExtended.Values['XID']:=InttoStr(XID);
        vleSourceExtended.Values['FW_Version']:=InttoStr(FW_Version);
        vleSourceExtended.Values['HW_Version']:=InttoStr(HW_Version);
        vleSourceExtended.Values['Voltage_Regulation']:=InttoStr(Voltage_Regulation);
        vleSourceExtended.Values['Holdup_Time']:=InttoStr(Holdup_Time);
        vleSourceExtended.Values['Compliance']:=InttoStr(Compliance);
        vleSourceExtended.Values['Touch_Current']:=InttoStr(Touch_Current);
        vleSourceExtended.Values['Peak_Current1']:=InttoStr(Peak_Current1);
        vleSourceExtended.Values['Peak_Current2']:=InttoStr(Peak_Current2);
        vleSourceExtended.Values['Peak_Current3']:=InttoStr(Peak_Current3);
        vleSourceExtended.Values['Touch_Temp']:=InttoStr(Touch_Temp);
        vleSourceExtended.Values['Source_Inputs']:=InttoStr(Source_Inputs);
        vleSourceExtended.Values['Batteries']:=InttoStr(Batteries);
        vleSourceExtended.Values['Source_PDP']:=InttoStr(Source_PDP)+'W';
      end;
    end;
    USBPD_EXTMSG_SINK_CAPABILITIES_EXTENDED:
    begin
      with DUT.SNKExtended.Data do
      begin
        j:=VID;
        vleSinkExtended.Values['VID']:=InttoStr(j)+' ('+DUT.GetVID(j)+')';
        vleSinkExtended.Values['PID']:=InttoStr(PID);
        vleSinkExtended.Values['XID']:=InttoStr(XID);
        vleSinkExtended.Values['FW_Version']:=InttoStr(FW_Version);
        vleSinkExtended.Values['HW_Version']:=InttoStr(HW_Version);
        vleSinkExtended.Values['SKEDB_Version']:=InttoStr(SKEDB_Version);
        vleSinkExtended.Values['Load_Step']:=InttoStr(Load_Step);
        vleSinkExtended.Values['Sink_Load_Characteristics']:=InttoStr(Sink_Load_Characteristics);
        vleSinkExtended.Values['Compliance']:=InttoStr(Compliance);
        vleSinkExtended.Values['Touch_Temp']:=InttoStr(Touch_Temp);
        vleSinkExtended.Values['Battery_Info']:=InttoStr(Battery_Info);
        vleSinkExtended.Values['Sink_Modes']:=InttoStr(Sink_Modes);
        vleSinkExtended.Values['Sink_Minimum_PDP']:=InttoStr(Sink_Minimum_PDP);
        vleSinkExtended.Values['Sink_Operational_PDP']:=InttoStr(Sink_Operational_PDP);
        vleSinkExtended.Values['Sink_Maximum_PDP']:=InttoStr(Sink_Maximum_PDP);
        vleSinkExtended.Values['EPR_Sink_Minimum_PDP']:=InttoStr(EPR_Sink_Minimum_PDP);
        vleSinkExtended.Values['EPR_Sink_Operational_PDP']:=InttoStr(EPR_Sink_Operational_PDP);
        vleSinkExtended.Values['EPR_Sink_Maximum_PDP']:=InttoStr(EPR_Sink_Maximum_PDP);
      end;
    end;
    USBPD_EXTMSG_PPS_STATUS:
    begin
      if (DUT.PPSSDB.Data.OutputVoltage20mV=$FFFF) then
        vlePPS.Values['Output Voltage']:='Not supported'
      else
        vlePPS.Values['Output Voltage']:=InttoStr(DUT.PPSSDB.Data.OutputVoltage20mV*20)+'mV';

      if (DUT.PPSSDB.Data.OutputCurrent50mA=$FF) then
        vlePPS.Values['Output Current']:='Not supported'
      else
        vlePPS.Values['Output Current']:=InttoStr(DUT.PPSSDB.Data.OutputCurrent50mA*50)+'mA';

      aFlag.Raw:=DUT.PPSSDB.Data.RealTimeFlags;
    end;
    USBPD_EXTMSG_BATTERY_CAPABILITIES:
    begin
      j:=DUT.BatteryCaps.Data.VID;
      vleBatteryData.Values['VID']:=InttoStr(j)+' ('+DUT.GetVID(j)+')';
      vleBatteryData.Values['Type']:=InttoStr(DUT.BatteryCaps.Data.BatteryType);
      if DUT.BatteryCaps.Data.BatteryDesignCapacity=$FFFF then
        vleBatteryData.Values['Capacity']:='Unknown'
      else
        vleBatteryData.Values['Capacity']:=FloattoStrF((DUT.BatteryCaps.Data.BatteryDesignCapacity/10),ffFixed, 5, 1)+'Wh';
    end;
    USBPD_EXTMSG_STATUS:
    begin
      if DUT.SDB.Data.InternalTemp>1 then
        vleStatus.Values['InternalTemp']:=InttoStr(DUT.SDB.Data.InternalTemp)+'°C'
      else
        vleStatus.Values['InternalTemp']:='-';
      vleStatus.Values['PresentInput']:=DUT.GetStatusPresentInputInfo;
      vleStatus.Values['PresentBatteryInput']:=InttoStr(DUT.SDB.Data.PresentBatteryInput);
      vleStatus.Values['EventFlags']:=InttoStr(DUT.SDB.Data.EventFlags);
      vleStatus.Values['TemperatureStatus']:=DUT.GetStatusTemperatureStatusInfo;
      vleStatus.Values['PowerStatus']:=InttoStr(DUT.SDB.Data.PowerStatus);
      vleStatus.Values['PowerStateChange']:=DUT.GetStatusPowerStateChangeInfo;
    end;
    USBPD_EXTMSG_EPR_SINK_CAPABILITIES:
    begin
      SinkPDODrawGrid.Invalidate;
      SinkEPRPDODrawGrid.Invalidate;
    end;
    USBPD_EXTMSG_EPR_SOURCE_CAPABILITIES:
    begin
      SourcePDODrawGrid.Invalidate;
      SourceEPRPDODrawGrid.Invalidate;
    end;
    else
    begin
      result:=false;
    end;
  end;
end;

function TPowerbankMainForm.SendKM003CCommand(const KM003CCommand: word; Results: PByteArray; IncludeHeaderData:boolean=false):boolean;
var
  KM003C_header         : TKM003CMsgHeader;
  KM003C_header_ext     : TKM003CMsgHeader;
  result_code           : LongInt;
  j                     : integer;
  id                    : integer;
  newdata               : packed array[0..4095] of byte;
begin
  result:=false;

  if (Assigned(KM003CUSB) AND Assigned(KM003CUSB.Handle) AND KM003CUSB.IsPresent) then
  begin
    result:=true;

    KM003C_header.Raw:=0;

    id:=0;

    // Connect with KM003C

    if result then
    begin
      id:=KM003C_header.Ctrl.id;
      KM003C_header.Raw:=0;
      KM003C_header.Ctrl.typ:=Ord(TKM003CCtrlMessage.CMD_CONNECT);
      Inc(id);
      KM003C_header.Ctrl.id:=id;

      result_code := OutEndPoint.Send(KM003C_header.Bytes,4,1000);
      KM003C_header.Raw:=0;
      result:=(result_code>0);
      if result then
      begin
        // Receive connect accept data
        FillChar({%H-}newdata,4096,0);
        result_code := InEndPoint.Recv(newdata,4096,1000);
        result:=(result_code>0);
        if result then
        begin
          for j:=0 to 3 do KM003C_header.Bytes[j]:=newdata[j];
          result:=(KM003C_header.Ctrl.typ=Ord(TKM003CCtrlMessage.CMD_ACCEPT));
        end;
      end;
    end;

    // All ok ?
    // Perform the main command

    if result then
    begin
      // Send the command
      id:=KM003C_header.Ctrl.id;
      KM003C_header.Raw:=0;
      KM003C_header.Ctrl.typ:=Ord(TKM003CCtrlMessage.CMD_GET_DATA);
      KM003C_header.Ctrl.att:=KM003CCommand;
      Inc(id);
      KM003C_header.Ctrl.id:=id;

      result_code := OutEndPoint.Send(KM003C_header.Bytes,4,1000);
      KM003C_header.Raw:=0;
      result:=(result_code>0);

      if result then
      begin
        // Receive data
        FillChar({%H-}newdata,4096,0);
        result_code := InEndPoint.Recv(newdata,4096,1000);
        result:=(result_code>=8);
        if result then
        begin
          for j:=0 to 3 do KM003C_header.Bytes[j]:=newdata[j];
          for j:=0 to 3 do KM003C_header_ext.Bytes[j]:=newdata[j+4];
          result:=((KM003C_header.Data.typ=Ord(TKM003CDataMessage.DATA_PUTDATA)) AND (KM003C_header_ext.Header.att=KM003CCommand));
          if result then
          begin
            if IncludeHeaderData then
              move(newdata,Results^,result_code)
            else
            begin
              // Skip the 2*4 header bytes !!
              Dec(result_code,8);
              if (result_code>0) then move(newdata[8],Results^,result_code);
            end;
          end;
        end;
      end;
    end;

    // Disconnect from KM003C

    if result then
    begin
      id:=KM003C_header.Ctrl.id;
      KM003C_header.Raw:=0;
      KM003C_header.Ctrl.typ:=Ord(TKM003CCtrlMessage.CMD_DISCONNECT);
      Inc(id);
      KM003C_header.Ctrl.id:=id;

      result_code := OutEndPoint.Send(KM003C_header.Bytes,4,1000);
      KM003C_header.Raw:=0;
      result:=(result_code>0);
      if result then
      begin
        // Receive connect accept data
        FillChar({%H-}newdata,4096,0);
        result_code := InEndPoint.Recv(newdata,4096,1000);
        result:=(result_code>0);
        if result then
        begin
          for j:=0 to 3 do KM003C_header.Bytes[j]:=newdata[j];
          //result:=(KM003C_header.Ctrl.typ=Ord(TKM003CCtrlMessage.CMD_ACCEPT));
          result:=(KM003C_header.Ctrl.typ=Ord(TKM003CCtrlMessage.CMD_DISCONNECT));
        end;
      end;
    end;
  end;

end;

procedure TPowerbankMainForm.DataTimerTimer(Sender: TObject);
var
  sensordata            : TKM003CSensorData;
  KM003C_header         : TKM003CMsgHeader;
  newdata               : packed array[0..4095] of byte;
  avalue                : double;
  logV, logI            : double;
  ts                    : TDateTime;
  signed                : ^int32;
  normal                : int32;
  success               : boolean;
begin
  success:=false;
  sensordata:=Default(TKM003CSensorData);

  FillChar({%H-}newdata,4096,0);

  if (Assigned(NewKM003C) AND Assigned(NewKM003C.HidCtrl) AND NewKM003C.HidCtrl.IsPluggedIn) then
  begin
    // HID
    KM003C_header.Raw:=0;
    KM003C_header.Ctrl.typ:=Ord(TKM003CCtrlMessage.CMD_GET_DATA);
    KM003C_header.Ctrl.att:=TKM003C_ATT_ADC;

    NewKM003C.LocalData.ReportID:=0;
    NewKM003C.LocalData.Data[0]:=KM003C_header.Bytes[0];
    NewKM003C.LocalData.Data[1]:=KM003C_header.Bytes[1];
    NewKM003C.LocalData.Data[2]:=KM003C_header.Bytes[2];
    NewKM003C.LocalData.Data[3]:=KM003C_header.Bytes[3];
    // Send command and receive data to get ADC data
    success:=(NOT NewUSB.HidWriteReadSimple(NewKM003C));
    // Copy data exclusive of headers [=2*4 bytes]
    if success then Move(NewKM003C.LocalData.Data[8],newdata,SizeOf(NewKM003C.LocalData.Data)-8);
  end
  else
  begin
    // LibUSB
    success:=SendKM003CCommand(TKM003C_ATT_ADC, @newdata);
  end;

  if success then
  begin
    ts:=Now; // single timestamp for this sample (chart X and CSV)
    move(newdata,sensordata,SizeOf(TKM003CSensorData));
    {$push}
    {$R-}
    normal:=(sensordata.V_bus);
    {$pop}
    signed:=@normal;
    avalue:=signed^/1000000;
    logV:=avalue;
    RealVoltageDisplay.Value:=avalue;
    if chkChart.Checked then NewVoltageSeries.AddXY(ts,avalue);

    {$push}
    {$R-}
    normal:=(sensordata.I_bus);
    {$pop}
    signed:=@normal;
    avalue:=signed^/1000000;
    if chkInvertCurrent.Checked then avalue:=-avalue; // user-selected current direction (+/-)
    logI:=avalue;
    RealCurrentDisplay.Value:=avalue;
    if chkChart.Checked then NewCurrentSeries.AddXY(ts,abs(avalue));

    // INA228/9 datasheet LSB = 7.8125 m°C = 1000/128
    Temperature:=((sensordata.temp[1]*2000 + sensordata.temp[0]*1000/128)/1000);

    // Append one row to the CSV log (locale-independent '.' decimals)
    if CSVLogActive then
    begin
      try
        WriteLn(CSVLogFile,Format('%s,%.4f,%.4f,%.4f,%.2f',
          [FormatDateTime('yyyy-mm-dd hh:nn:ss.zzz',ts),logV,logI,logV*logI,Temperature],CSVFmt));
        Flush(CSVLogFile);
      except
        on E: Exception do
        begin
          CloseFile(CSVLogFile);
          CSVLogActive:=false;
          chkLogCSV.Checked:=false;
          USBDebugLog.Lines.Append('CSV logging stopped (write error): '+E.Message);
        end;
      end;
    end;

    avalue:=(sensordata.V_dp)/10000;
    VdpVoltageDisplay.Value:=(avalue);
    avalue:=(sensordata.V_cc1)/10000;
    Vcc1VoltageDisplay.Value:=(avalue);
    avalue:=(sensordata.V_dm)/10000;
    VdmVoltageDisplay.Value:=(avalue);
    avalue:=(sensordata.V_cc2)/10000;
    Vcc2VoltageDisplay.Value:=(avalue);
  end;

end;

procedure TPowerbankMainForm.CheckTimerTimer(Sender: TObject);
var
  KM003C_header         : TKM003CMsgHeader;
  KM003C_header_ext     : TKM003CMsgHeader;
  KM003C_packet_header  : TKM003CPacketHeader;
  KM003C_event_header   : TKM003CEventHeader;

  avalue                : double;
  signed                : ^int16;
  normal                : int16;

  newdata               : packed array[0..4095] of byte;
  j                     : integer;
  dataindexer           : integer;
  datasize              : integer;
  PDData                : boolean;
  DIRIn                 : boolean;
  ChunkPayloadLen       : byte;

  SOPTYPE               : TUSBPD_SOPTYPE;
  HEADER                : TPDHEADER;
  EXTHEADER             : TPDHEADEREXTENDED;

  enumname              : ansistring;
  ListItem              : TListItem;
begin
  FillChar({%H-}newdata,4096,0);
  if SendKM003CCommand(TKM003C_ATT_PD_PACKET, @newdata, True) then
  begin
    dataindexer:=0;

    for j:=0 to 3 do KM003C_header.Bytes[j]:=newdata[dataindexer+j];
    Inc(dataindexer,4);
    for j:=0 to 3 do KM003C_header_ext.Bytes[j]:=newdata[dataindexer+j];
    Inc(dataindexer,4);

    // Did we receive a packet from our command ?
    if ((KM003C_header.Data.typ=Ord(TKM003CDataMessage.DATA_PUTDATA)) AND (KM003C_header_ext.Header.att=TKM003C_ATT_PD_PACKET)) then
    begin
      datasize:=KM003C_header_ext.Header.size;

      // Get packet header
      for j:=0 to 11 do KM003C_packet_header.Bytes[j]:=newdata[dataindexer+j];
      Inc(dataindexer,12);
      Dec(datasize,12);

      avalue:=KM003C_packet_header.Status.vbus_mV/1000;
      RealVoltageDisplay.Value:=avalue;

      {$push}
      {$R-}
      normal:=(KM003C_packet_header.Status.ibus_mA);
      {$pop}
      signed:=@normal;
      avalue:=signed^/1000;
      if chkInvertCurrent.Checked then avalue:=-avalue; // match DataTimer current direction (+/-)
      RealCurrentDisplay.Value:=avalue;

      avalue:=(KM003C_packet_header.Status.cc1_mV)/1000;
      Vcc1VoltageDisplay.Value:=(avalue);
      avalue:=(KM003C_packet_header.Status.cc2_mV)/1000;
      Vcc2VoltageDisplay.Value:=(avalue);

      while (datasize>0) do
      begin
        // Now an event header of 6 bytes

        for j:=0 to 5 do KM003C_event_header.Bytes[j]:=newdata[dataindexer+j];
        Inc(dataindexer,6);
        Dec(datasize,6);

        //PDData:=(KM003C_event_header.EventData.Marker.Bits[7]=1);
        PDData:=(KM003C_event_header.EventType.EventType=1);

        //if (KM003C_event_header.EventData.Marker.Bits[7]<>KM003C_event_header.NewEventType.EventType) then
        begin
          j:=0;
        end;

        //DIRIn:=(KM003C_event_header.EventData.Marker.Bits[6]=0);
        DIRIn:=(KM003C_event_header.EventType.Direction=0);

        //if (KM003C_event_header.EventData.Marker.Bits[6]<>KM003C_event_header.NewEventType.Direction) then
        begin
          j:=0;
        end;

        // Debug checker
        (*
        enumname:=TKM003C_DIRECTION[DIRIn];
        if (NOT PDData) then
        begin
          //AddMessage('Event !!');
          AddMessage('Event: '+enumname);
          if datasize>0 then
          begin
            AddMessage('ATTENTION: Event with data !!!! Datasize remaining: '+InttoStr(datasize));
            SetLength(enumname, datasize*2);
            BinToHex(@newdata[dataindexer], PAnsiChar(enumname), datasize);
            AddMessage('ATTENTION: Data = 0x'+enumname);
          end;
        end
        else
        begin
          AddMessage('SOP: '+enumname);
          if datasize=0 then AddMessage('ATTENTION: SOP without data !!!!');
        end;
        *)

        // Handle events !!
        if (NOT PDData) then
        begin
          // Give some info about it.
          enumname:='';

          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_CRCERROR) then
          begin
            enumname:='Error Code: CRC Check';
          end
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_RETRIESERROR) then
          begin
            enumname:='Error Code: Retries';
          end
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_DATACOUNTERROR) then
          begin
            enumname:='Error Code: DataCount';
          end
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_SOPERROR) then
          begin
            enumname:='Error Code: SOP';
          end
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_EOPERROR) then
          begin
            enumname:='Error Code: EOP';
          end
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_HARDRESET) then
          begin
            enumname:='Hard Reset';
          end
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_DETACHCC1) then
            enumname:='Detach: CC1'
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_ATTACHCC1) then
            enumname:='Attach: CC1'
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_CONN_CONNECT) then
            enumname:='Connect'
          else
          if (KM003C_event_header.EventData.EventCode=TKM003C_EVENT_CONN_DISCONNECT) then
            enumname:='Disconnect';

          if (Length(enumname)>0) then
          begin
            AddMessage('Known event: '+enumname+'. Direction:'+TKM003C_DIRECTION[DIRIn]+'.');
            ListBox1.Items.AddObject('Event: '+enumname, TObject(PtrInt(clRed)));
            (*
            ListItem := ListView1.Items.Add;
            ListItem.Data:={%H-}Pointer(clRed);
            ListItem.Caption := InttoStr(ListItem.Index);
            ListItem.SubItems.Add('Event: '+enumname);
            {$ifdef Windows}
            if ListView1.Items.Count > 0 then
              SendMessage(ListView1.Handle, LVM_ENSUREVISIBLE, ListView1.Items.Count - 1, 0);
            {$else}
            if ListView1.Items.Count > 0 then
              ListView1.Items[ListView1.Items.Count - 1].MakeVisible(False);
            {$endif}
            *)
          end
          else
          begin
            //USBDebugLog.Lines.Append('Empty data. Time: '+FormatDateTime('hh:nn:ss.zzz', TimeStampToDateTime(MSecsToTimeStamp(Int64(KM003C_event_header.PDData.TimeStamp.Raw)))));
            enumname:='0x'+InttoHex(KM003C_event_header.EventData.EventCode,2);
            AddMessage('Unknown event: '+enumname+'. Direction:'+TKM003C_DIRECTION[DIRIn]+'.');
          end;

          if (datasize=0) then
            break
          else
            continue;
        end;

        if PDData then
        begin
          SOPTYPE:=TUSBPD_SOPTYPE(KM003C_event_header.PDData.SOPType);

          if (KM003C_event_header.PDData.Size=0) then
          begin
            USBDebugLog.Lines.Append('Very empty PD data !!');
            break;
          end;

          // We do not use this size, but anyhow, according to the known protocol this should do it
          KM003C_event_header.PDData.Size:=(KM003C_event_header.PDData.Size-TKM003C_SIZE_OFFSET);

          //USBDebugLog.Lines.Append('PD data size: '+InttoStr(KM003C_event_header.PDData.Size)+'. SOP: '+InttoStr(KM003C_event_header.PDData.SOPType)+'. Time: '+FormatDateTime('hh:nn:ss.zzz', TimeStampToDateTime(MSecsToTimeStamp(KM003C_event_header.PDData.TimeStamp))));

          // Now a 2 byte SOP header
          for j:=0 to 1 do HEADER.Bytes[j]:=newdata[dataindexer+j];
          Inc(dataindexer,2);
          Dec(datasize,2);
          //USBDebugLog.Lines.Append('SOP: '+GetSOPInfo(aSOPDHEADER));

          EXTHEADER.Raw:=0;
          if ((HEADER.Data.Number_of_Data_Objects>0) AND (HEADER.Data.Extended=1)) then
          begin
            for j:=0 to 1 do EXTHEADER.Bytes[j]:=newdata[dataindexer+j];
            Inc(dataindexer,2);
            Dec(datasize,2);
          end;

          // We now have a complet PD message
          // Process its contents
          ProcessPDMessage(SOPTYPE,HEADER,EXTHEADER,@newdata[dataindexer]);

          // Skip to  next data packet
          //USBDebugLog.Lines.Append('TotalSize: '+InttoStr(DUT.SopData.DATA.TotalSize));
          ChunkPayloadLen := HEADER.Data.Number_of_Data_Objects * 4;
          if (ChunkPayloadLen>0) then
          begin
            if HEADER.Data.Extended=1 then Dec(ChunkPayloadLen,2);
            Inc(dataindexer,ChunkPayloadLen);
            Dec(datasize,ChunkPayloadLen);
          end;
        end;
      end;
    end;
  end;

end;

procedure TPowerbankMainForm.DisConnect(Sender: TObject);
begin
  PDTimer.Enabled:=False;
  DataTimer.Enabled:=False;

  KM003CSerial.Active:=False;

  if Assigned(OutEndPoint) then OutEndPoint.Destroy;
  OutEndPoint:=nil;

  if Assigned(InEndPoint) then InEndPoint.Destroy;
  InEndPoint:=nil;

  if Assigned(DeviceInterface) then DeviceInterface.Destroy;
  DeviceInterface:=nil;

  if Assigned(KM003CUSB) then KM003CUSB.Destroy;
  KM003CUSB:=nil;

  if Assigned(Context) then Context.Destroy;
  Context:=nil;

  if Assigned(NewKM003C) then NewKM003C.Free;
  NewKM003C:=nil;
end;

procedure TPowerbankMainForm.Connect(Sender: TObject);
var
  settingsdata          : TKM003CSettingsData;
  newdata               : packed array[0..4095] of byte;
begin
  DisConnect(Sender);

  if (Sender=btnConnectKC003C) then
  begin
    if (Length(KM003CComport)>0) then
    begin
      KM003CSerial.Active:=False;
      KM003CSerial.Device:=KM003CComport;
      KM003CSerial.BaudRate:=br921600;
      KM003CSerial.FlowControl:=fcNone;
      KM003CSerial.Parity:=pNone;
      KM003CSerial.DataBits:=db8bits;
      KM003CSerial.StopBits:=sbOne;
      KM003CSerial.Active:=True;
    end;

    if (NOT Assigned(Context)) then Context := TLibUsbContext.Create;
    try
      if (NOT Assigned(KM003CUSB)) then
      begin
        KM003CUSB := TLibUsbDevice.Create(Context,DevVID,DevPID);
        if (Assigned(KM003CUSB) AND Assigned(KM003CUSB.Handle)) then
        begin
          KM003CUSB.SetConfiguration(ConfigUSBConfiguration);
          DeviceInterface := TLibUsbInterface.Create(KM003CUSB,KM003CUSB.FindInterface(ConfigUSBInterface,ConfigUSBAltInterface));

          //KM003CUSB.SetConfiguration(1);
          //DeviceInterface := TLibUsbInterface.Create(KM003CUSB,KM003CUSB.FindInterface(0,0));

          OutEndPoint := TLibUsbBulkOutEndpoint.Create(DeviceInterface , DeviceInterface.FindEndpoint(EP_OUT));
          InEndPoint := TLibUsbBulkInEndpoint.Create(DeviceInterface , DeviceInterface.FindEndpoint(EP_IN));
        end
        else
        begin
          KM003CUSB.Free;
          KM003CUSB:=nil;
        end;
      end;
    except
      USBDebugLog.Lines.Append('Could not reach device');
      KM003CUSB := nil;
    end;

    FillChar({%H-}newdata,4096,0);
    settingsdata:=Default(TKM003CSettingsData);
    if SendKM003CCommand(TKM003C_ATT_SETTINGS, @newdata) then
    begin
      move(newdata,settingsdata,SizeOf(TKM003CSettingsData));
      USBDebugLog.Lines.Append('Device_name from settings: '+settingsdata.device_name);
    end;

  end;
end;

procedure TPowerbankMainForm.AllStop(Sender: TObject);
begin
  StoreTimer.Enabled:=False;
  TestTimer.Enabled:=False;

  PDTimer.Enabled:=False;
  DataTimer.Enabled:=False;

  SetEnable(Sender,true);
end;

procedure TPowerbankMainForm.KM003CStartCommandMode(em:byte);
var
  s:ansistring;
begin
  (*
  KM003CSerial.WriteString(KC003CCommand[TKC003CCOMMAND.PDMCLOSE].Command);
  if ((NOT Assigned(KM003CUSB)) OR (NOT Assigned(KM003CUSB.Handle))) then
  begin
    s:=KM003CSerial.ReadString(250);
  end;
  *)

  KM003CSerial.WriteString(KC003CCommand[TKC003CCOMMAND.PDMOPEN].Command);
  if ((NOT Assigned(KM003CUSB)) OR (NOT Assigned(KM003CUSB.Handle))) then
  begin
    s:=KM003CSerial.ReadString(250);
  end;

  (*
  KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDMSETTYPE].Command,[2,em]));
  if ((NOT Assigned(KM003CUSB)) OR (NOT Assigned(KM003CUSB.Handle))) then
  begin
    s:=KM003CSerial.ReadString(250);
  end;
  *)

  //KM003CSerial.WriteString(Format(KC003CCommand[TKC003CCOMMAND.PDMSETTYPE].Command,[{automatic=}0,{em=}0]));
  KM003CSerial.WriteString(KC003CCommand[TKC003CCOMMAND.ENTRYPD].Command);

  if ((NOT Assigned(KM003CUSB)) OR (NOT Assigned(KM003CUSB.Handle))) then
  begin
    // This command causes a hard reset, so give device some time to restart
    Sleep(10000);
    s:=KM003CSerial.ReadString(250);
  end;
end;



procedure TPowerbankMainForm.ProcessPDMessage(
  const SOPTYPE               : TUSBPD_SOPTYPE;
  const HEADER                : TPDHEADER;
  const EXTHEADER             : TPDHEADEREXTENDED;
  const PDDATA                : PByteArray
);
var
  HexResult             : ansistring;

  PDControlMessage      : TUSBPD_CONTROLMSG;
  PDDataMessage         : TUSBPD_DATAMSG;
  PDExtendedMessage     : TUSBPD_EXTENDEDMSG;

  enumname              : ansistring;
  ListItem              : TListItem;
begin
  PDControlMessage:=USBPD_CONTROLMSG_RESERVED0;
  PDDataMessage:=USBPD_DATAMSG_RESERVED0;
  PDExtendedMessage:=USBPD_EXTMSG_RESERVED0;

  if ((HEADER.Data.Number_of_Data_Objects=0) AND (HEADER.Data.Extended=0)) then
  begin
    PDControlMessage:=TUSBPD_CONTROLMSG(HEADER.Data.Message_Type);
    if PDControlMessage=USBPD_CONTROLMSG_RESERVED0 then Raise Exception.Create('Wrong control message');
  end
  else
  begin
    if (HEADER.Data.Extended=0) then
    begin
      PDDataMessage:=TUSBPD_DATAMSG(HEADER.Data.Message_Type);
      if PDDataMessage=USBPD_DATAMSG_RESERVED0 then Raise Exception.Create('Wrong data message');
    end
    else
    begin
      PDExtendedMessage:=TUSBPD_EXTENDEDMSG(HEADER.Data.Message_Type);
      if PDExtendedMessage=USBPD_EXTMSG_RESERVED0 then Raise Exception.Create('Wrong extended message');
    end;
  end;

  if PDControlMessage<>USBPD_CONTROLMSG_RESERVED0 then
  begin
    SetLength({%H-}HexResult, 2*2);
    BinToHex(@HEADER.Bytes, PAnsiChar(HexResult), 2);
    enumname:='0x'+HexResult;

    if (PDControlMessage=USBPD_CONTROLMSG_PS_RDY) then
    //if (PDControlMessage=USBPD_CONTROLMSG_ACCEPT) then
    begin
      SourcePDODrawGrid.Invalidate;
      SourceEPRPDODrawGrid.Invalidate;
      //DUT.RDOPosition:=DUT.RDO.GENERIC.ObjectPosition;
    end;

    ProcessControlMessageGUI(PDControlMessage,SOPTYPE,HEADER,enumname);
  end;

  if ((PDExtendedMessage<>USBPD_EXTMSG_RESERVED0) OR (PDDataMessage<>USBPD_DATAMSG_RESERVED0)) then
  begin
    DUT.ProcessRawPDMessage(HEADER,EXTHEADER,PDDATA);

    if (NOT (HidePDCtrl.Checked AND (PDExtendedMessage=TUSBPD_EXTENDEDMSG.USBPD_EXTMSG_EXTENDED_CONTROL))) then
    begin
      ListItem := ListView1.Items.Add;
      ListItem.Caption := InttoStr(ListItem.Index);

      if PDDataMessage<>USBPD_DATAMSG_RESERVED0 then
      begin
        ListItem.Data:={%H-}Pointer(TUSBPD_DATAMSG_DATAS[PDDataMessage].Color);
        ListItem.SubItems.Add('Data : '+TUSBPD_DATAMSG_DATAS[PDDataMessage].Name);
      end;
      if (PDExtendedMessage<>USBPD_EXTMSG_RESERVED0) then
      begin
        ListItem.Data:={%H-}Pointer(TUSBPD_EXTENDEDMSG_DATAS[PDExtendedMessage].Color);
        ListItem.SubItems.Add('Ext  : '+TUSBPD_EXTENDEDMSG_DATAS[PDExtendedMessage].Name);
      end;

      Str(SOPTYPE,enumname);
      ListItem.SubItems.Add(enumname);
      ListItem.SubItems.Add(DIRECTION[HEADER.Data.Port_Power_Role=1]);

      SetLength({%H-}HexResult, 2*2);
      BinToHex(@HEADER.Bytes, PAnsiChar(HexResult), 2);
      enumname:='0x'+HexResult;
      if HEADER.Data.Extended=1 then
      begin
        SetLength({%H-}HexResult, 2*2);
        BinToHex(@EXTHEADER.Bytes, PAnsiChar(HexResult), 2);
        enumname:=enumname+' 0x'+HexResult;
      end;

      if DUT.PDDATA.ChunkPayloadLen>0 then
      begin
        SetLength({%H-}HexResult, DUT.PDDATA.ChunkPayloadLen*2);
        BinToHex(PChar(PDDATA), PAnsiChar(HexResult), DUT.PDDATA.ChunkPayloadLen);
        enumname:=Concat(enumname,' 0x',HexResult);
      end;
      ListItem.SubItems.Add(enumname);

      {$ifdef Windows}
      if ListView1.Items.Count > 0 then
        SendMessage(ListView1.Handle, LVM_ENSUREVISIBLE, ListView1.Items.Count - 1, 0);
      {$else}
      if ListView1.Items.Count > 0 then
        ListView1.Items[ListView1.Items.Count - 1].MakeVisible(False);
      {$endif}
    end;

    if DUT.PDDATA.IsComplete then
    begin
      DUT.PDDATA.IsComplete:=False;

      if PDDataMessage<>USBPD_DATAMSG_RESERVED0 then
      begin
        if DUT.ProcessDataMessage(PDDataMessage,(DUT.PDDATA.TotalSize DIV 4),@DUT.PDDATA.Data) then
        begin
          ProcessDataMessageGUI(PDDataMessage);
        end
        else
        begin
          Str(PDDataMessage,enumname);
          //MemoUnhandled.Lines.Append('UNHANDLED DATA MESSAGE: '+enumname);
        end;
      end;

      if (PDExtendedMessage<>USBPD_EXTMSG_RESERVED0) then
      begin
        if DUT.ProcessExtendedMessage(PDExtendedMessage,DUT.PDDATA.TotalSize,@DUT.PDDATA.Data) then
        begin
          ProcessExtendedMessageGUI(PDExtendedMessage);
        end
        else
        if PDExtendedMessage=USBPD_EXTMSG_EXTENDED_CONTROL then
        begin
          Str(TUSBPD_ECMTYPE(DUT.PDDATA.Data[0]),enumname);
          //USBDebugLog.Lines.Append('USBPD_EXTMSG_EXTENDED_CONTROL: '+enumname);
        end
        else
        begin
          Str(PDExtendedMessage,enumname);
          //MemoUnhandled.Lines.Append('UNHANDLED EXTENDED MESSAGE: '+enumname);
        end;
      end;
    end;
  end;

  if ((PDExtendedMessage=USBPD_EXTMSG_EPR_SOURCE_CAPABILITIES) OR (PDDataMessage=USBPD_DATAMSG_SRC_CAPABILITIES)) then
  begin
    dgFlags.Invalidate;
  end;
end;


procedure TPowerbankMainForm.UpdateUSBDevice(Sender: TObject;LocalDevice:TUSBController);
begin
  if Assigned(LocalDevice) then
  begin
    USBDebugLog.Lines.Append('***************');
    USBDebugLog.Lines.Append('CheckVendorProduct(const VID,PID:word) has returned true.');
    USBDebugLog.Lines.Append('Device change !');

    with LocalDevice.HidCtrl do
    begin
      if IsPluggedIn then
        USBDebugLog.Lines.Append('Arrival of correct HID device.')
      else
        USBDebugLog.Lines.Append('Removal of correct HID device.');
    end;

    with LocalDevice.HidCtrl do
    begin
      USBDebugLog.Lines.Append('Found correct HID device.');
      USBDebugLog.Lines.Append('VID: '+InttoHex(Attributes.VendorID,4)+'. PID: '+InttoHex(Attributes.ProductID,4)+'.');
      USBDebugLog.Lines.Append('Name: '+ProductName+'. Vendor: '+VendorName+'.');
      USBDebugLog.Lines.Append('Serial: '+SerialNumber+'.');
    end;

    if Assigned(NewKM003C) then
    begin
      DataTimer.Enabled:=False;
      NewKM003C.Free;
      NewKM003C:=nil;
    end;

    if LocalDevice.HidCtrl.IsPluggedIn then
    begin
      LocalDevice.Accepted:=True;
      NewKM003C:=LocalDevice;
      if (NOT DataTimer.Enabled) then DataTimer.Enabled:=True;
    end;

  end;

end;

procedure TPowerbankMainForm.CommandOutputScreenMouseWheel(Sender: TObject; Shift: TShiftState;
  WheelDelta: Integer; MousePos: TPoint; var Handled: Boolean);
begin
  {$if defined(Darwin) or defined(macOS) or defined(iphonesim) or defined(ios)}
  if ssMeta in Shift then
  {$else}
  if ssCtrl in Shift then
  {$endif}
  //if ssModifier in Shift then // as defined in controls.pp
  begin
    if (WheelDelta>0) AND (CommandOutputScreen.Font.Size<48) then CommandOutputScreen.Font.Size:=CommandOutputScreen.Font.Size+1;
    if (WheelDelta<0)  AND (CommandOutputScreen.Font.Size>2) then CommandOutputScreen.Font.Size:=CommandOutputScreen.Font.Size-1;
  end;
end;


function ExistWordInString(const aString:pchar; const aSearchString:string; const aSearchOptions: TStringSearchOptions = []): Boolean;
var
  Size : Integer;
  LocalSearchOptions: TStringSearchOptions;
begin
  Size:=StrLen(aString);
  LocalSearchOptions:=aSearchOptions;
  Include(LocalSearchOptions, soDown); // Needed, while we pass 0 as SelStart
  Result:=SearchBuf(aString, Size, 0, 0, aSearchString, LocalSearchOptions)<>nil;
end;

procedure TPowerbankMainForm.CommandOutputScreenSpecialLineMarkup(Sender: TObject; Line: integer;
  var Special: boolean; Markup: TSynSelectedColor);
var
  FG, BG: TColor;
  s:string;
begin
  s:=CommandOutputScreen.Lines[Line-1];
  s:=Trim(s);
  Special:=False;
  if Length(s)=0 then exit;

  FG := clLime;
  BG := clBlack;

  // special override for me: for easy debugging
  if ExistWordInString(PChar(s),'donalf:',[soWholeWord]) then
  begin
    begin
      FG      := clBlack;
      BG      := clYellow;
      Special := True;
    end;
  end;

  // attention highlight
  if (NOT Special) AND (ExistWordInString(PChar(s),'error code:',[soWholeWord])) then
  begin
    FG      := clRed;
    //BG      := clAqua;
    Special := True;
  end;

  (*
  if (NOT Special) AND (ExistWordInString(PChar(s),'known event:',[soWholeWord])) then
  begin
    FG      := clGreen;
    Special := True;
  end;
  *)

  if (NOT Special) AND (ExistWordInString(PChar(s),'unknown event:',[soWholeWord])) then
  begin
    FG      := clAqua;
    Special := True;
  end;

  // Override for real errors
  if (ExistWordInString(PChar(s),'error:',[soWholeWord])) OR (ExistWordInString(PChar(s),'fatal:',[soWholeWord]))  then
  begin
    begin
      FG      := TColor($0060FF);
      BG      := TColor($402000);
      Special := True;
    end;
  end;

  if Special then
  begin
    Markup.Background:=BG;
    Markup.Foreground:=FG;
  end;
end;

procedure TPowerbankMainForm.AddMessage(const aMessage:string);
var
  aMessageStrings:TStrings;
begin
  if Length(aMessage)=0 then
    CommandOutputScreen.Lines.Append('')
  else
  begin
    aMessageStrings:=TStringList.Create;
    try
      aMessageStrings.Text:=aMessage;
      CommandOutputScreen.Lines.AddStrings(aMessageStrings);
    finally
      aMessageStrings.Free;
    end;
  end;
  CommandOutputScreen.CaretX:=0;
  CommandOutputScreen.CaretY:=CommandOutputScreen.Lines.Count;
end;

procedure TPowerbankMainForm.miChartCleanClick(Sender: TObject);
begin
  NewVoltageSeries.Clear;
  NewCurrentSeries.Clear;
end;


end.

