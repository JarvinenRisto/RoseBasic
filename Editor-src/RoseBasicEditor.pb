XIncludeFile "PBEdit_1_14.pb"
XIncludeFile "TabBarGadget.pbi"

Enumeration
	#Window
	#Gadget_About
	#Gadget_TabBar
	#Gadget_Text
	#Gadget_MultiLine
	#Gadget_BottomLine
	#Gadget_ReverseOrdering
	#Gadget_TabTextAlignment
	#Gadget_MinTabLength
	#CompilerEvent
	#Gadget_Item
	#Gadget_ItemText
	#Gadget_ItemImage
	#Gadget_ItemDisabled
	#Gadget_ItemSelected
	#Gadget_ItemChecked
	#Gadget_ItemCloseButton
	#Gadget_ItemCheckBox
	#Gadget_Events
	#Gadget_Container
	#Gadget_Web
	#Gadget_OK
	#ToolBar
EndEnumeration

Global.i editor 
Global Dim Tab.s(0)
Global Dim TabFile.s(0)

UseModule PBEdit

Procedure BorderGadget(ID.i, X.i, Y.i, Width.i, Height.i, Text.s)
	Protected Result.i
	If ID = #PB_Any
		Result = ContainerGadget(ID, X, Y, Width, Height)
		SetGadgetData(Result, FrameGadget(#PB_Any, 0, 0, Width, Height, Text))
	Else
		Result = ContainerGadget(ID, X, Y, Width, Height)
		SetGadgetData(ID, FrameGadget(#PB_Any, 0, 0, Width, Height, Text))
	EndIf
	ProcedureReturn Result
EndProcedure

Procedure GetItemGadgetState()
	Select GetGadgetState(#Gadget_Item)
		Case -1
			ProcedureReturn #TabBarGadgetItem_None
		Case 0
			ProcedureReturn #TabBarGadgetItem_NewTab
		Default
			ProcedureReturn GetGadgetState(#Gadget_Item)-1
	EndSelect
EndProcedure

Procedure UpdateItemAttributes(Position)
	If GetGadgetText(#Gadget_ItemText) <> GetTabBarGadgetItemText(#Gadget_TabBar, Position)
		SetGadgetText(#Gadget_ItemText, GetTabBarGadgetItemText(#Gadget_TabBar, Position))
	EndIf
	SetGadgetState(#Gadget_ItemDisabled, (GetTabBarGadgetItemState(#Gadget_TabBar, Position)&#TabBarGadget_Disabled))
	SetGadgetState(#Gadget_ItemSelected, (GetTabBarGadgetItemState(#Gadget_TabBar, Position)&#TabBarGadget_Selected))
	SetGadgetState(#Gadget_ItemChecked, (GetTabBarGadgetItemState(#Gadget_TabBar, Position)&#TabBarGadget_Checked))
	SetGadgetState(#Gadget_ItemCloseButton, GetTabBarGadgetItemAttribute(#Gadget_TabBar, Position, #TabBarGadget_CloseButton))
	SetGadgetState(#Gadget_ItemCheckBox, GetTabBarGadgetItemAttribute(#Gadget_TabBar, Position, #TabBarGadget_CheckBox))
EndProcedure

Procedure UpdateItemGadget(Position)
	Protected Index
	ClearGadgetItems(#Gadget_Item)
	AddGadgetItem(#Gadget_Item, #PB_Default, "NewTab")
	For Index = 1 To CountTabBarGadgetItems(#Gadget_TabBar)
		AddGadgetItem(#Gadget_Item, #PB_Default, "Position "+Str(Index-1))
	Next
	SetTabBarGadgetState(#Gadget_TabBar, Position)
	SetGadgetState(#Gadget_Item, Position+1)
	UpdateItemAttributes(GetItemGadgetState())
EndProcedure

Procedure addEditor()
  Protected.i editor = PBEdit_Gadget(0, 3, 3, WindowWidth(0) - 8, WindowHeight(0) - (GadgetHeight(#Gadget_TabBar) + StatusBarHeight(0) + 5))
  
	If PBEdit_IsGadget(editor) = 0
		MessageRequester("", "Failed to create Editor", #PB_MessageRequester_Error)
		End
	EndIf
	
	PBEdit_LoadSettings(editor, "./Compiler/Styles/RoseBasic.settings")
	PBEdit_LoadStyle(editor, "./Compiler/Styles/RoseBasic.style")
	
	ProcedureReturn editor
EndProcedure

Procedure newTab(path.s, file.s, code.s)
  Define position = AddTabBarGadgetItem(#Gadget_TabBar, #PB_Default, file)
  SetTabBarGadgetItemAttribute(#Gadget_TabBar, position, #TabBarGadget_CloseButton, 1)
  
  If ArraySize(Tab()) < position
    ReDim Tab(position)
  EndIf
  
  SetTabBarGadgetItemState(#Gadget_TabBar, position ,#TabBarGadget_Selected)
  PBEdit_SetGadgetText(editor, code)
  Tab(position) = code
  
  If ArraySize(TabFile()) < position
    ReDim TabFile(position)
  EndIf 
  
  TabFile(position) = path + file
EndProcedure

Procedure saveFile(file.s)
  Define.i handle = CreateFile(#PB_Any, file, #PB_UTF8)
  
  If handle 
    Define.s code = Tab(GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected))
    WriteString(handle, code)
    CloseFile(handle)
    
    Define.i position = GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected)
    
    setTabBarGadgetItemText(#Gadget_TabBar, position, GetFilePart(file))
    
    If position < ArraySize(TabFile())
      ReDim TabFile(position)
    EndIf 
    
    TabFile(position) = file
  EndIf
EndProcedure

Procedure closeCurrent()
  Define.i position = GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected)
  
  If position <> 0
    RemoveTabBarGadgetItem(#Gadget_TabBar, position)
  EndIf
  
  Tab(position) = ""
  PBEdit_SetGadgetText(editor, "")
  PBEdit_Activate(editor)
  
  If position > 0 
    SetTabBarGadgetItemState(#Gadget_TabBar, position - 1, #TabBarGadget_Selected)
    PBEdit_SetGadgetText(editor, Tab(position - 1))
    PBEdit_Activate(editor)
    
    If position < ArraySize(Tab())
      Tab(position) = Tab(position + 1)
    EndIf
  EndIf
EndProcedure
				    
Procedure RunCompiler(*program)
  Define.s msg = ""
  
  While ProgramRunning(*program)
    If AvailableProgramOutput(*program)
      msg + ReadProgramString(*program) + #CRLF$
    EndIf
  Wend
  
  CloseProgram(*program)
EndProcedure

Procedure RunSyntaxCheck(*program)
  Define.s msg = ""
  
  While ProgramRunning(*program)
    If AvailableProgramOutput(*program)
      msg + ReadProgramString(*program) + #CRLF$
    EndIf
  Wend
  
  CloseProgram(*program)
  
  Define *mem = AllocateMemory(2 + Len(msg) * 2)
  PokeS(*mem, msg)
  PostEvent(#CompilerEvent, 0, -1, -1, *mem)
EndProcedure

Enumeration 0
  #OPEN
  #SAVE
  #SAVE_AS
  #CLOSE
  #RUN
  #CHECK
  #MANUAL
  #ABOUT
EndEnumeration

UsePNGImageDecoder()

OpenWindow(0, 0, 0, 1024, 768, "RoseBasic Editor", #PB_Window_ScreenCentered | #PB_Window_SystemMenu | #PB_Window_SizeGadget | #PB_Window_MinimizeGadget | #PB_Window_MaximizeGadget)

If CreateMenu(0, WindowID(0))  
  MenuTitle("File")
  MenuItem(1, "New"   +Chr(9)+"Ctrl+N")
  MenuItem(2, "Open"   +Chr(9)+"Ctrl+O")
  MenuItem(3, "Save"   +Chr(9)+"Ctrl+S")
  MenuItem(4, "Save As")
  MenuBar()
  MenuItem(5, "Quit")
  MenuTitle("Compiler")
  MenuItem(6, "Run"   +Chr(9)+"F5")
  MenuItem(7, "Syntax Check")
  MenuTitle("Help")
  MenuItem(8, "Manual"   +Chr(9)+"F1")
  MenuItem(9, "About")
  CompilerIf #PB_Compiler_OS = #PB_OS_Windows
    MenuBar()
    MenuItem(14, "TileMap")
  CompilerEndIf
EndIf


CreateStatusBar(0, WindowID(0))
AddStatusBarField(#PB_Ignore)
AddStatusBarField(#PB_Ignore)
AddStatusBarField(#PB_Ignore)
AddStatusBarField(#PB_Ignore)
WindowBounds(0, 100, 100, #PB_Ignore, #PB_Ignore)

If CreateToolBar(#ToolBar, WindowID(0), #PB_ToolBar_Text)
  ToolBarImageButton(1, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/page_new.png")), 0, "New")
  ToolBarImageButton(2, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/folder.png")), 0, "Open")
  ToolBarImageButton(3, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/save.png")), 0, "Save")
  ToolBarSeparator()
  ToolBarImageButton(10, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/close.png")), 0, "Close")
  ToolBarSeparator()
  ToolBarImageButton(_PBEdit_::#TE_Menu_Cut, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/cut.png")), 0, "Cut")
  ToolBarImageButton(_PBEdit_::#TE_Menu_Copy, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/copy.png")), 0, "Copy")
  ToolBarImageButton(_PBEdit_::#TE_Menu_Paste, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/paste.png")), 0, "Paste")
  ToolBarSeparator()
  ToolBarImageButton(11, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/undo.png")), 0, "Undo")
  ToolBarImageButton(12, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/redo.png")), 0, "Redo")
  ToolBarSeparator()
  ToolBarImageButton(6, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/run.png")), 0, "Run")
  ToolBarImageButton(7, ImageID(LoadImage(#PB_Any, "./Compiler/Styles/Icon/sc.png")), 0, "Syntax Check")
EndIf

TabBarGadget(#Gadget_TabBar, 0, ToolBarHeight(#ToolBar), 1024, #TabBarGadget_DefaultHeight, #TabBarGadget_None, #Window)
AddTabBarGadgetItem(#Gadget_TabBar, #PB_Default, "new")
SetTabBarGadgetItemAttribute(#Gadget_TabBar, 0, #TabBarGadget_CloseButton, 1)

If ContainerGadget(#Gadget_Container, 0, ToolBarHeight(#ToolBar) + GadgetHeight(#Gadget_TabBar), 1024, WindowHeight(#Window) - (ToolBarHeight(#ToolBar) + GadgetHeight(#Gadget_TabBar)), #PB_Container_Flat)
  editor = addEditor()
  
  TabFile(0) = "./Examples/temp.rbc"
  Tab(0) = "Class Hello"+#LF$+#TAB$+"Main()"+#LF$+#TAB$+#TAB$+"Screen.Print("+Chr(34)+"Hello world!"+Chr(34)+")"+#LF$+#TAB$+#TAB$+"Keyboard.Wait()"+#LF$+#TAB$+"EndMain"+#LF$+"EndClass"
  
  Define handle = ReadFile(#PB_Any, TabFile(0), #PB_UTF8)
  If handle
    Define.s code = ""
    
    While Eof(handle) = 0
      code = code + ReadString(handle) + #LF$
    Wend
    CloseFile(handle)
    Tab(0) = code
  Else
    Define handle = CreateFile(#PB_Any, TabFile(0))
    WriteString(handle, tab(0))
    CloseFile(handle)
  EndIf
    
  PBEdit_SetGadgetText(editor, Tab(0))

  CloseGadgetList()
  ;UpdateItemGadget(0)
EndIf

AddKeyboardShortcut(0, #PB_Shortcut_Control | #PB_Shortcut_N, 1)
AddKeyboardShortcut(0, #PB_Shortcut_Control | #PB_Shortcut_O, 2)
AddKeyboardShortcut(0, #PB_Shortcut_Control | #PB_Shortcut_S, 3)
AddKeyboardShortcut(0, #PB_Shortcut_F5, 6)
AddKeyboardShortcut(0, #PB_Shortcut_F1, 8)

Repeat
  Select WaitWindowEvent()
    Case #CompilerEvent
      Define *mem = EventData()
      MessageRequester("RoseBasic Compiler", PeekS(*mem))
      FreeMemory(*mem)
    Case #PB_Event_CloseWindow
       Define.i ID = EventWindow()
      
       Select ID
         Case 0 
           PBEdit_FreeGadget(editor) 
           End
         Default
           CloseWindow(ID)
      EndSelect
    Case #PB_Event_ActivateWindow
      If EventWindow() = PBEdit_GetWindow(editor)
        PBEdit_Activate(editor)
      EndIf
    Case #PB_Event_SizeWindow
        If EventWindow() = PBEdit_GetWindow(editor)
          ResizeGadget(#Gadget_Container, #PB_Ignore, #PB_Ignore, WindowWidth(#Window), WindowHeight(#Window)-GadgetHeight(#Gadget_TabBar))
          PBEdit_Resize(editor, 3, 3, WindowWidth(0) - 3, WindowHeight(0) - (ToolBarHeight(#ToolBar)+GadgetHeight(#Gadget_TabBar) + StatusBarHeight(0)))
        EndIf
    Case #PB_Event_Menu
      Select EventMenu()
        Case 14
          CompilerSelect #PB_Compiler_OS
          CompilerCase #PB_OS_Windows
            RunProgram("msedge.exe", GetCurrentDirectory() + "TileMap/tilemap.html", "")
          CompilerCase #PB_OS_Linux
            RunProgram("xdg-open",  GetCurrentDirectory() + "TileMap/tilemap.html", "")
          CompilerEndSelect
        Case 12
          PBEdit_Redo(editor)
        Case 11
          PBEdit_Undo(editor)
        Case 10
          closeCurrent()
        Case 9
          OpenWindow(2, 0,0, 400, 200, "RoseBasic About", #PB_Window_ScreenCentered, WindowID(0))
          EditorGadget(#Gadget_About, 0,0, 400, 150, #PB_Editor_ReadOnly | #PB_Editor_WordWrap)
          ButtonGadget(#Gadget_OK, 0, 150, 400, 50, "OK")
          
          CompilerSelect #PB_Compiler_OS
          CompilerCase #PB_OS_Windows
            SetGadgetText(#Gadget_About, "    RoseBasic V1 beta (Windows - x64)"+#LF$+#LF$+"    RoseBasic is copyright © (2025) Risto Järvinen"+#LF$+#LF$+"    https://rosebasic.fi"+#LF$+#LF$+"    Thanks to Mark James for the 'mini icon set'."+#LF$+"    https://github.com/legacy-icons/famfamfam-mini/tree/master")
          CompilerCase #PB_OS_Linux
            SetGadgetText(#Gadget_About, "    RoseBasic V1 beta (Linux - x64)"+#LF$+#LF$+"    RoseBasic is copyright © (2025) Risto Järvinen"+#LF$+#LF$+"    https://rosebasic.fi"+#LF$+#LF$+"    Thanks to Mark James for the 'mini icon set'."+#LF$+"    https://github.com/legacy-icons/famfamfam-mini/tree/master")
          CompilerEndSelect
        Case 8
          CompilerSelect #PB_Compiler_OS
          CompilerCase #PB_OS_Windows
            RunProgram("msedge.exe", GetCurrentDirectory() + "Manual/index.html", "")
          CompilerCase #PB_OS_Linux
            RunProgram("xdg-open", GetCurrentDirectory() + "Manual/index.html", "")
          CompilerEndSelect
        Case 6
          Define.i position = GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected)
          If position < 0
            position = 0
          EndIf
                     
          Define.s file = GetTabBarGadgetItemText(#Gadget_TabBar, GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected))
          
          If file = ""
            TabFile(position) = "./Examples/temp.rbc"
            Define handle = CreateFile(#PB_Any, TabFile(position))
            WriteString(handle, tab(position))
            CloseFile(handle)
          EndIf
          
          Define result = RunProgram("./Compiler/RoseBasic", TabFile(position), "./", #PB_Program_Open | #PB_Program_Read | #PB_Program_Hide)
          
          CreateThread(@RunCompiler(), result)
        Case 7
          Define.i position = GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected)
          If position < 0
            position = 0
          EndIf
          
          Define.s file = GetTabBarGadgetItemText(#Gadget_TabBar, GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected))
 
          If file = "" Or file = "new"
            TabFile(position) = "./Examples/temp.rbc"
            Define handle = CreateFile(#PB_Any, TabFile(position), #PB_UTF8)
            WriteString(handle, tab(position), #PB_Ascii)
            CloseFile(handle)
          EndIf
          
          Define result = RunProgram("./Compiler/RoseBasic", TabFile(position) + " /syntax", "./", #PB_Program_Open | #PB_Program_Read  | #PB_Program_Hide)
          
          CreateThread(@RunSyntaxCheck(), result)
        Case 5
          PBEdit_FreeGadget(editor)
          End
        Case 4
          Define.s file = SaveFileRequester("Save a rbc file", GetTabBarGadgetItemText(#Gadget_TabBar, GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected)), "*.rbc", 0, WindowID(0))
          saveFile(file)
        Case 3
          Define.s file = GetTabBarGadgetItemText(#Gadget_TabBar, GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected))
          
          If file = "new" Or file = "new"
            file = SaveFileRequester("Save a rbc file", "", "*.rbc", 0, WindowID(0))
            saveFile(file)  
          Else
            Define.i position = GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected)
            file = TabFile(position)
            
            Define.i handle = CreateFile(#PB_Any, file, #PB_UTF8)
            
            If handle 
              Define.s code = Tab(position)
              WriteString(handle, code)
              CloseFile(handle)
              setTabBarGadgetItemText(#Gadget_TabBar, position, GetFilePart(file))
              
              If position < ArraySize(TabFile())
                ReDim TabFile(position)
              EndIf 
            
              TabFile(position) = file
            EndIf
          EndIf
        Case 2
          Define.s file = OpenFileRequester("Open a rbc file", "", "*.rbc", 0, 0, WindowID(0))
       
          Define handle = ReadFile(#PB_Any, file, #PB_UTF8)
          If handle
            Define.s code = ""
            
            While Eof(handle) = 0
              code = code + ReadString(handle) + #LFCR$
            Wend
            CloseFile(handle)
            
            newTab(GetPathPart(file), GetFilePart(file), code)
          EndIf
        Case 1
          newTab("", "new", "")
      EndSelect
    Case #PB_Event_Gadget
      Select EventGadget()
        Case #Gadget_OK
          CloseWindow(2)
				Case #Gadget_TabBar
				  Select EventType()
				    Case #TabBarGadget_EventType_CloseItem
				      closeCurrent()
				    Case #TabBarGadget_EventType_Change
				      PBEdit_SetGadgetText(editor, Tab(GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Event)))
				      PBEdit_Activate(editor)
				  EndSelect
			 EndSelect
    Case _PBEdit_::#TE_Event_Cursor
      If EventType() = _PBEdit_::#TE_EventType_Change
        Define.i position = GetTabBarGadgetItemPosition(#Gadget_TabBar, #TabBarGadgetItem_Selected)
        If position < 0
          position = 0
        EndIf
          
        Tab(position) = PBEdit_GetGadgetText(editor)
        
        StatusBarText(0, 0, "Line: " + Str(PBEdit_GetCursorLineNr(editor)) + 
                            "  Column: " + Str(PBEdit_GetCursorColumnNr(editor)) + 
                            "  (Char: " + Str(PBEdit_GetCursorCharNr(editor)) + ")")
        
      ElseIf EventType() = _PBEdit_::#TE_EventType_Add Or EventType() = _PBEdit_::#TE_EventType_Remove
        StatusBarText(0, 2, "Cursors: " + Str(PBEdit_GetCursorCount(editor)))
      EndIf
    Case _PBEdit_::#TE_Event_Selection
      If EventType() = _PBEdit_::#TE_EventType_Change
        StatusBarText(0, 1, "Selection [" + 
                            Str(Abs(PBEdit_GetSelectionLineNr(editor) - PBEdit_GetCursorLineNr(editor)) + 1) + ", " +
                            Str(PBEdit_GetSelectionCharCount(editor)) + "]")
      ElseIf EventType() = _PBEdit_::#TE_EventType_Remove
        StatusBarText(0, 1, "")
      EndIf
  EndSelect
ForEver
; IDE Options = PureBasic 6.21 (Windows - x64)
; CursorPosition = 165
; FirstLine = 136
; Folding = --
; Optimizer
; EnableAsm
; EnableThread
; EnableXP
; DPIAware
; Executable = ..\..\game\RoseBasic-Editor.exe
; DisableDebugger