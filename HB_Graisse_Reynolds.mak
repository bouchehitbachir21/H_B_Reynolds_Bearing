# Microsoft Developer Studio Generated NMAKE File, Format Version 4.00
# ** DO NOT EDIT **

# TARGTYPE "Win32 (x86) Console Application" 0x0103

!IF "$(CFG)" == ""
CFG=HB_Graisse_Reynolds - Win32 Debug
!MESSAGE No configuration specified.  Defaulting to HB_Graisse_Reynolds - Win32\
 Debug.
!ENDIF 

!IF "$(CFG)" != "HB_Graisse_Reynolds - Win32 Release" && "$(CFG)" !=\
 "HB_Graisse_Reynolds - Win32 Debug"
!MESSAGE Invalid configuration "$(CFG)" specified.
!MESSAGE You can specify a configuration when running NMAKE on this makefile
!MESSAGE by defining the macro CFG on the command line.  For example:
!MESSAGE 
!MESSAGE NMAKE /f "HB_Graisse_Reynolds.mak"\
 CFG="HB_Graisse_Reynolds - Win32 Debug"
!MESSAGE 
!MESSAGE Possible choices for configuration are:
!MESSAGE 
!MESSAGE "HB_Graisse_Reynolds - Win32 Release" (based on\
 "Win32 (x86) Console Application")
!MESSAGE "HB_Graisse_Reynolds - Win32 Debug" (based on\
 "Win32 (x86) Console Application")
!MESSAGE 
!ERROR An invalid configuration is specified.
!ENDIF 

!IF "$(OS)" == "Windows_NT"
NULL=
!ELSE 
NULL=nul
!ENDIF 
################################################################################
# Begin Project
# PROP Target_Last_Scanned "HB_Graisse_Reynolds - Win32 Debug"
F90=fl32.exe
RSC=rc.exe

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

# PROP BASE Use_MFC 0
# PROP BASE Use_Debug_Libraries 0
# PROP BASE Output_Dir "Release"
# PROP BASE Intermediate_Dir "Release"
# PROP BASE Target_Dir ""
# PROP Use_MFC 0
# PROP Use_Debug_Libraries 0
# PROP Output_Dir "Release"
# PROP Intermediate_Dir "Release"
# PROP Target_Dir ""
OUTDIR=.\Release
INTDIR=.\Release

ALL : "$(OUTDIR)\HB_Graisse_Reynolds.exe"

CLEAN : 
	-@erase ".\Release\HB_Graisse_Reynolds.exe"
	-@erase ".\Release\Press_Reynolds.obj"
	-@erase ".\Release\variable.mod"
	-@erase ".\Release\Grad.obj"
	-@erase ".\Release\Load.obj"
	-@erase ".\Release\Integral_Dowson.obj"
	-@erase ".\Release\HB_Graisse.obj"
	-@erase ".\Release\Flow.obj"

"$(OUTDIR)" :
    if not exist "$(OUTDIR)/$(NULL)" mkdir "$(OUTDIR)"

# ADD BASE F90 /Ox /I "Release/" /c /nologo
# ADD F90 /Ox /I "Release/" /c /nologo
F90_PROJ=/Ox /I "Release/" /c /nologo /Fo"Release/" 
F90_OBJS=.\Release/
# ADD BASE RSC /l 0x40c /d "NDEBUG"
# ADD RSC /l 0x40c /d "NDEBUG"
BSC32=bscmake.exe
# ADD BASE BSC32 /nologo
# ADD BSC32 /nologo
BSC32_FLAGS=/nologo /o"$(OUTDIR)/HB_Graisse_Reynolds.bsc" 
BSC32_SBRS=
LINK32=link.exe
# ADD BASE LINK32 kernel32.lib /nologo /subsystem:console /machine:I386
# ADD LINK32 kernel32.lib /nologo /subsystem:console /machine:I386
LINK32_FLAGS=kernel32.lib /nologo /subsystem:console /incremental:no\
 /pdb:"$(OUTDIR)/HB_Graisse_Reynolds.pdb" /machine:I386\
 /out:"$(OUTDIR)/HB_Graisse_Reynolds.exe" 
LINK32_OBJS= \
	"$(INTDIR)/Press_Reynolds.obj" \
	"$(INTDIR)/Grad.obj" \
	"$(INTDIR)/Load.obj" \
	"$(INTDIR)/Integral_Dowson.obj" \
	"$(INTDIR)/HB_Graisse.obj" \
	"$(INTDIR)/Flow.obj"

"$(OUTDIR)\HB_Graisse_Reynolds.exe" : "$(OUTDIR)" $(DEF_FILE) $(LINK32_OBJS)
    $(LINK32) @<<
  $(LINK32_FLAGS) $(LINK32_OBJS)
<<

!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

# PROP BASE Use_MFC 0
# PROP BASE Use_Debug_Libraries 1
# PROP BASE Output_Dir "Debug"
# PROP BASE Intermediate_Dir "Debug"
# PROP BASE Target_Dir ""
# PROP Use_MFC 0
# PROP Use_Debug_Libraries 1
# PROP Output_Dir "Debug"
# PROP Intermediate_Dir "Debug"
# PROP Target_Dir ""
OUTDIR=.\Debug
INTDIR=.\Debug

ALL : "$(OUTDIR)\HB_Graisse_Reynolds.exe"

CLEAN : 
	-@erase ".\Debug\HB_Graisse_Reynolds.exe"
	-@erase ".\Debug\Grad.obj"
	-@erase ".\Debug/variable.mod"
	-@erase ".\Debug\Load.obj"
	-@erase ".\Debug\Integral_Dowson.obj"
	-@erase ".\Debug\HB_Graisse.obj"
	-@erase ".\Debug\Flow.obj"
	-@erase ".\Debug\Press_Reynolds.obj"
	-@erase ".\Debug\HB_Graisse_Reynolds.ilk"
	-@erase ".\Debug\HB_Graisse_Reynolds.pdb"

"$(OUTDIR)" :
    if not exist "$(OUTDIR)/$(NULL)" mkdir "$(OUTDIR)"

# ADD BASE F90 /Zi /I "Debug/" /c /nologo
# ADD F90 /Zi /I "Debug/" /c /nologo
F90_PROJ=/Zi /I "Debug/" /c /nologo /Fo"Debug/"\
 /Fd"Debug/HB_Graisse_Reynolds.pdb" 
F90_OBJS=.\Debug/
# ADD BASE RSC /l 0x40c /d "_DEBUG"
# ADD RSC /l 0x40c /d "_DEBUG"
BSC32=bscmake.exe
# ADD BASE BSC32 /nologo
# ADD BSC32 /nologo
BSC32_FLAGS=/nologo /o"$(OUTDIR)/HB_Graisse_Reynolds.bsc" 
BSC32_SBRS=
LINK32=link.exe
# ADD BASE LINK32 kernel32.lib /nologo /subsystem:console /debug /machine:I386
# ADD LINK32 kernel32.lib /nologo /subsystem:console /debug /machine:I386
LINK32_FLAGS=kernel32.lib /nologo /subsystem:console /incremental:yes\
 /pdb:"$(OUTDIR)/HB_Graisse_Reynolds.pdb" /debug /machine:I386\
 /out:"$(OUTDIR)/HB_Graisse_Reynolds.exe" 
LINK32_OBJS= \
	"$(INTDIR)/Grad.obj" \
	"$(INTDIR)/Load.obj" \
	"$(INTDIR)/Integral_Dowson.obj" \
	"$(INTDIR)/HB_Graisse.obj" \
	"$(INTDIR)/Flow.obj" \
	"$(INTDIR)/Press_Reynolds.obj"

"$(OUTDIR)\HB_Graisse_Reynolds.exe" : "$(OUTDIR)" $(DEF_FILE) $(LINK32_OBJS)
    $(LINK32) @<<
  $(LINK32_FLAGS) $(LINK32_OBJS)
<<

!ENDIF 

.for{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

.f{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

.f90{$(F90_OBJS)}.obj:
   $(F90) $(F90_PROJ) $<  

################################################################################
# Begin Target

# Name "HB_Graisse_Reynolds - Win32 Release"
# Name "HB_Graisse_Reynolds - Win32 Debug"

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

!ENDIF 

################################################################################
# Begin Source File

SOURCE=.\Press_Reynolds.f90

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

NODEP_F90_PRESS=\
	".\Release\variable.mod"\
	

"$(INTDIR)\Press_Reynolds.obj" : $(SOURCE) "$(INTDIR)" "$(INTDIR)\variable.mod"


!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

DEP_F90_PRESS=\
	".\Debug/variable.mod"\
	

"$(INTDIR)\Press_Reynolds.obj" : $(SOURCE) $(DEP_F90_PRESS) "$(INTDIR)"\
 "$(INTDIR)\variable.mod"


!ENDIF 

# End Source File
################################################################################
# Begin Source File

SOURCE=.\HB_Graisse.f90

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

F90_MODOUT=\
	"variable"


BuildCmds= \
	$(F90) $(F90_PROJ) $(SOURCE) \
	

"$(INTDIR)\HB_Graisse.obj" : $(SOURCE) "$(INTDIR)"
   $(BuildCmds)

"$(INTDIR)\variable.mod" : $(SOURCE) "$(INTDIR)"
   $(BuildCmds)

!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

F90_MODOUT=\
	"variable"


BuildCmds= \
	$(F90) $(F90_PROJ) $(SOURCE) \
	

"$(INTDIR)\HB_Graisse.obj" : $(SOURCE) "$(INTDIR)"
   $(BuildCmds)

"$(INTDIR)\variable.mod" : $(SOURCE) "$(INTDIR)"
   $(BuildCmds)

!ENDIF 

# End Source File
################################################################################
# Begin Source File

SOURCE=.\Integral_Dowson.f90

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

NODEP_F90_INTEG=\
	".\Release\variable.mod"\
	

"$(INTDIR)\Integral_Dowson.obj" : $(SOURCE) "$(INTDIR)"\
 "$(INTDIR)\variable.mod"


!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

DEP_F90_INTEG=\
	".\Debug/variable.mod"\
	

"$(INTDIR)\Integral_Dowson.obj" : $(SOURCE) $(DEP_F90_INTEG) "$(INTDIR)"\
 "$(INTDIR)\variable.mod"


!ENDIF 

# End Source File
################################################################################
# Begin Source File

SOURCE=.\Load.f90

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

NODEP_F90_LOAD_=\
	".\Release\variable.mod"\
	

"$(INTDIR)\Load.obj" : $(SOURCE) "$(INTDIR)" "$(INTDIR)\variable.mod"


!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

DEP_F90_LOAD_=\
	".\Debug/variable.mod"\
	

"$(INTDIR)\Load.obj" : $(SOURCE) $(DEP_F90_LOAD_) "$(INTDIR)"\
 "$(INTDIR)\variable.mod"


!ENDIF 

# End Source File
################################################################################
# Begin Source File

SOURCE=.\Flow.f90

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

NODEP_F90_FLOW_=\
	".\Release\variable.mod"\
	

"$(INTDIR)\Flow.obj" : $(SOURCE) "$(INTDIR)" "$(INTDIR)\variable.mod"


!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

DEP_F90_FLOW_=\
	".\Debug/variable.mod"\
	

"$(INTDIR)\Flow.obj" : $(SOURCE) $(DEP_F90_FLOW_) "$(INTDIR)"\
 "$(INTDIR)\variable.mod"


!ENDIF 

# End Source File
################################################################################
# Begin Source File

SOURCE=.\Grad.f90

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

NODEP_F90_GRAD_=\
	".\Release\variable.mod"\
	

"$(INTDIR)\Grad.obj" : $(SOURCE) "$(INTDIR)" "$(INTDIR)\variable.mod"


!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

DEP_F90_GRAD_=\
	".\Debug/variable.mod"\
	

"$(INTDIR)\Grad.obj" : $(SOURCE) $(DEP_F90_GRAD_) "$(INTDIR)"\
 "$(INTDIR)\variable.mod"


!ENDIF 

# End Source File
################################################################################
# Begin Source File

SOURCE=.\don_non_osc.txt

!IF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Release"

!ELSEIF  "$(CFG)" == "HB_Graisse_Reynolds - Win32 Debug"

!ENDIF 

# End Source File
# End Target
# End Project
################################################################################
