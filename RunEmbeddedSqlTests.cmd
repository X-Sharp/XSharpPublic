@echo off
powershell.exe -NoProfile -ExecutionPolicy RemoteSigned -File "%~dp0src\Tests\FoxEmbeddedSql.Tests\RunEmbeddedSqlTests.ps1" %*
exit /b %errorlevel%
