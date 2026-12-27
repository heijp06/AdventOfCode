Get-ChildItem *.slnx -Recurse -Exclude lib.slnx,dayNN.slnx | ForEach-Object { echo $_.FullName; dotnet build $_.FullName }
