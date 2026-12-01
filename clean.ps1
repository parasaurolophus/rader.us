if (Test-Path .\dist) {
    Remove-Item .\dist -Recurse
}

if (Test-Path .\dist.zip) {
    Remove-Item .\dist.zip
}