unit Traynard.Form.Background;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, Graphics, Dialogs, ExtCtrls, ActnList, Menus, UniqueInstance,
  Traynard.Types,
  Traynard.Window,
  Traynard.Tray,
  Traynard.Hotkey,
  Traynard.Notification;

type

  { TFormBackground }

  TFormBackground = class(TForm)
    ActionEnableLauncher: TAction;
    ActionClose: TAction;
    ActionApplyRules: TAction;
    ActionAutoMinimize: TAction;
    ActionRestoreLast: TAction;
    ActionRestoreAll: TAction;
    ActionExit: TAction;
    ActionOpen: TAction;
    ActionList: TActionList;
    ApplicationProperties: TApplicationProperties;
    MenuItemEmpty: TMenuItem;
    MenuItemLaunch: TMenuItem;
    MenuItemEnableLauncher: TMenuItem;
    MenuItemUseRules: TMenuItem;
    MenuItemAutoMinimize: TMenuItem;
    MenuItemRestoreAll: TMenuItem;
    MenuItemRestoreLast: TMenuItem;
    MenuItemOpen: TMenuItem;
    MenuItemExit: TMenuItem;
    Separator1: TMenuItem;
    Separator2: TMenuItem;
    Separator3: TMenuItem;
    Separator4: TMenuItem;
    Separator5: TMenuItem;
    TrayClickTimer: TTimer;
    TrayMenu: TPopupMenu;
    TrayIcon: TTrayIcon;
    UniqueInstance: TUniqueInstance;
    procedure ActionAutoMinimizeExecute(Sender: TObject);
    procedure ActionCloseExecute(Sender: TObject);
    procedure ActionExitExecute(Sender: TObject);
    procedure ActionEnableLauncherExecute(Sender: TObject);
    procedure ActionOpenExecute(Sender: TObject);
    procedure ActionRestoreAllExecute(Sender: TObject);
    procedure ActionRestoreLastExecute(Sender: TObject);
    procedure ActionApplyRulesExecute(Sender: TObject);
    procedure ApplicationPropertiesException(Sender: TObject; E: Exception);
    procedure FormCloseQuery(Sender: TObject; var CanClose: Boolean);
    procedure FormCreate(Sender: TObject);
    procedure TrayClickTimerTimer(Sender: TObject);
    procedure TrayIconClick(Sender: TObject);
    procedure TrayIconDblClick(Sender: TObject);
    procedure TrayMenuPopup(Sender: TObject);
    procedure UniqueInstanceOtherInstance(Sender: TObject; ParamCount: Integer; const Parameters: array of String);
  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure HotkeyManagerInstalled(const HotkeyManager: THotkeyManager);
    procedure NotificationManagerInstalled(const NotificationManager: TNotificationManager); 
    procedure TrayManagerInstalled(const TrayManager: TTrayManager);
    procedure WindowManagerInstalled(const WindowManager: TWindowManager);
  private
    FLastTrayDblClickTick: QWord;
    procedure SetLaunchMenuItems;
    procedure LaunchMenuItemClick(Sender: TObject);
  public
    procedure Notify(const Title, Message: string; const Timeout: Integer = 0);
  end;

var
  FormBackground: TFormBackground;

implementation

uses
  Windows,
  Traynard.Form.Main,
  Traynard.Strings,
  Traynard.Settings,
  Traynard.Rule, 
  Traynard.Launcher,
  Traynard.I18n,
  Traynard.Session;

{$R *.lfm}

{ TFormBackground }

procedure TFormBackground.ApplicationPropertiesException(Sender: TObject; E: Exception);
var
  PopupType: TPopupType = ptNone;
begin
  if (E is ERuntimeException) then
  begin
    if E is ERuntimeWarning then
      PopupType := ptWarning
    else if E is ERuntimeError then
      PopupType := ptError
    else if E is ERuntimeInfo then
      PopupType := ptInformation;
    with E as ERuntimeException do
    begin
      if Assigned(FormMain) then
        FormMain.Popup(Title, Message, PopupType)
      else
        Notify(Title, Message);
    end;
  end
  else ShowMessage(E.ToString);
end;

procedure TFormBackground.ActionOpenExecute(Sender: TObject);
begin
  if not Assigned(FormMain) then
    Application.CreateForm(TFormMain, FormMain);
  if not FormMain.Visible then
    FormMain.Show;
  FormMain.BringToFront;
end;

procedure TFormBackground.ActionRestoreAllExecute(Sender: TObject);
begin
  WindowManager.TryRestoreAllWindows;
end;

procedure TFormBackground.ActionRestoreLastExecute(Sender: TObject);
begin
  if WindowManager.Tray.WindowCount > 0 then
    WindowManager.TryRestoreLastWindow;
end;

procedure TFormBackground.ActionApplyRulesExecute(Sender: TObject);
begin
  Settings.ApplyRules := not ActionApplyRules.Checked;
end;

procedure TFormBackground.ActionExitExecute(Sender: TObject);
begin
  Close;
end;

procedure TFormBackground.ActionEnableLauncherExecute(Sender: TObject);
begin
  Settings.EnableLauncher := not ActionEnableLauncher.Checked;
end;

procedure TFormBackground.ActionAutoMinimizeExecute(Sender: TObject);
begin
  Settings.AutoMinimize := not ActionAutoMinimize.Checked;
end;

procedure TFormBackground.ActionCloseExecute(Sender: TObject);
begin
  if Assigned(FormMain) then FormMain.Close;
end;

procedure TFormBackground.FormCloseQuery(Sender: TObject; var CanClose: Boolean);
begin
  if Assigned(FormMain) then
  begin
    FormMain.Close;
    CanClose := FormMain.Closed;
  end
  else
    CanClose := True;
end;

procedure TFormBackground.FormCreate(Sender: TObject);
begin
  if UniqueInstance.PriorInstanceRunning then
    Exit;

  TrayIcon.Hint := APP_NAME;
  TrayIcon.Icon := Application.Icon;
  PopupMenu := TrayMenu;
  if GetDoubleClickTime > 0 then TrayClickTimer.Interval := GetDoubleClickTime;
  try
    Settings.Load;
    Rules.Load;
    Launcher.Load;
    I18n.Translate;
    Session.Start;
  except
    on E: Exception do
    begin
      MessageDlg(APP_NAME, E.Message, mtError, [mbOK], 0);
      Application.Terminate;
    end;
  end;
end;

procedure TFormBackground.TrayClickTimerTimer(Sender: TObject);
begin
  TrayClickTimer.Enabled := False;
  ActionRestoreLastExecute(Sender);
end;

procedure TFormBackground.TrayIconClick(Sender: TObject);
begin
  { Ignore the button-up event that follows a double click }
  if (FLastTrayDblClickTick > 0) and
     (GetTickCount64 - FLastTrayDblClickTick < Cardinal(GetDoubleClickTime)) then
    Exit;

  { Wait for the double click interval to tell single clicks from double clicks }
  TrayClickTimer.Enabled := False;
  TrayClickTimer.Enabled := True;
end;

procedure TFormBackground.TrayIconDblClick(Sender: TObject);
begin
  TrayClickTimer.Enabled := False;
  FLastTrayDblClickTick := GetTickCount64;
  ActionOpen.Execute;
end;

procedure TFormBackground.TrayMenuPopup(Sender: TObject);
var
  HasTrayWindow: boolean = False;
begin
  HasTrayWindow := WindowManager.Tray.WindowCount > 0;
  Separator1.Visible := HasTrayWindow;
  ActionRestoreAll.Enabled := HasTrayWindow;
  ActionRestoreLast.Enabled := HasTrayWindow;
  ActionAutoMinimize.Checked := Settings.AutoMinimize; 
  ActionApplyRules.Checked := Settings.ApplyRules;
  ActionEnableLauncher.Checked := Settings.EnableLauncher;
  SetLaunchMenuItems;
end;

procedure TFormBackground.UniqueInstanceOtherInstance(Sender: TObject; ParamCount: Integer; const Parameters: array of String);
begin
  ActionOpen.Execute;
end;

procedure TFormBackground.Notification(AComponent: TComponent; Operation: TOperation);
var
  ComponentClassType: TClass;
begin
  inherited;

  if Operation = opInsert then
  begin
    ComponentClassType := AComponent.ClassType;

    if ComponentClassType = TNotificationManager then
      NotificationManagerInstalled(AComponent as TNotificationManager)
    else if ComponentClassType = TWindowManager then
      WindowManagerInstalled(AComponent as TWindowManager)
    else if ComponentClassType = TTrayManager then
      TrayManagerInstalled(AComponent as TTrayManager)
    else if ComponentClassType = THotkeyManager then
      HotkeyManagerInstalled(AComponent as THotkeyManager);
  end;
end;

procedure TFormBackground.HotkeyManagerInstalled(const HotkeyManager: THotkeyManager);
begin

end;

procedure TFormBackground.NotificationManagerInstalled(const NotificationManager: TNotificationManager);
begin

end;

procedure TFormBackground.TrayManagerInstalled(const TrayManager: TTrayManager);
begin

end;

procedure TFormBackground.WindowManagerInstalled(const WindowManager: TWindowManager);
begin
  Launcher.AutoLaunch;
end;

procedure TFormBackground.SetLaunchMenuItems;
var
  ItemIndex: integer;
  Entry: TLaunchEntry;
  MenuItem: TMenuItem;
begin
  if MenuItemLaunch.Count > 3 then
  begin
    for ItemIndex := MenuItemLaunch.Count - 1 downto 3 do
      MenuItemLaunch.Delete(ItemIndex);
  end;
  for ItemIndex := 0 to Launcher.Count - 1 do
  begin
    Entry := Launcher.Entries[ItemIndex];
    if not (lmManual in Entry.LaunchMethods) then Continue;
    MenuItem := TMenuItem.Create(Self);
    MenuItem.Caption := Entry.Name;
    MenuItem.Enabled := Settings.EnableLauncher;
    MenuItem.OnClick := @LaunchMenuItemClick;
    MenuItemLaunch.Add(MenuItem);
  end;
  MenuItemEmpty.Visible := MenuItemLaunch.Count <= 3;
end;

procedure TFormBackground.LaunchMenuItemClick(Sender: TObject);
begin
  if not Settings.EnableLauncher then Exit;
  try
    Launcher.Launch((Sender as TMenuItem).Caption);
  except
    on Exc: Exception do raise ERuntimeWarning.Create(Exc.Message);
  end;
end;

procedure TFormBackground.Notify(const Title, Message: string; const Timeout: Integer);
begin
  with TrayIcon do
  begin
    BalloonTitle := Title;
    BalloonHint := Message;
    if Timeout > 0 then BalloonTimeout := Timeout;
    ShowBalloonHint;
  end;
end;

end.

