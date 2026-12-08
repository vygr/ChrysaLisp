@rem stop every node on this machine, whoever started it, as stop.sh does.
@rem Only that: a link and the shared pixels are mappings of no file here,
@rem let go of with the last process that held them, and the notes of a
@rem session killed are swept by the next launch, so there is nothing else
@rem to clear, and a console has no terminal mode to put back
@taskkill /IM chrysalisp.exe /F >nul 2>&1
