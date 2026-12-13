@set BASE=..\prj\

@set FinderX=%BASE%\FinderX\Win64\Release\FinderX.exe
@set MFTReaderDLL=MFTReaderDLL64.dll
@set TODO=..\TODO.txt
@set RME=..\README.md
@set RMERU=..\README_ru.md
@set CLOG=..\changelog.txt

"c:\Program Files\WinRAR\winrar.exe" a -afzip -ep FinderX.1.3.1.zip %FinderX% %TODO% %RME% %RMERU% %CLOG% FinderX.ru MFTReaderDLL64.dll 

rem "c:\Program Files\WinRAR\rar.exe" a -ep FinderX.1.3.0.zip ..\prj\FinderX\Win64\Release\FinderX.exe MFTReaderDLL_64.dll ..\TODO.txt ..\README.md ..\changelog.txt
