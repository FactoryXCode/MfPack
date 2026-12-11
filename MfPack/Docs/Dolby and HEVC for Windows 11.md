# Core Dolby AC-3 and HEVC MFT Files
  
Windows versions that contained the Dolby AC-3 codec are versions 23H2 and earlier, if those versions where updated to the latest version, these codecs are still there.  
  
Dolby MFT files are located in C:\Windows\System32 (64 bit applications) and C:\Windows\SysWOW64 (32-bit applications).  
  
Copy these specific DLL files to both C:\Windows\System32 (64-bit) and C:\Windows\SysWOW64 (32-bit):  
• msac3enc.dll: The Dolby Digital Audio Encoder MFT (supports mono and stereo AC-3 encoding).
• DolbyDecMFT.dll: The Dolby Audio Decoder MFT (decodes AC-3, E-AC-3, and Atmos streams).
  
  
**How to restore them on a Clean Install**  
  
If you wipe your PC or perform a clean installation of Windows 11 24H2 or newer, simply copying the DLLs back is not enough because Media Foundation relies on COM registry entries.
  
To restore them:  
1. Copy the Files: Place the backed-up 64-bit DLLs into C:\Windows\System32 and the 32-bit DLLs into C:\Windows\SysWOW64.  
2. Register the COM Objects: Open Command Prompt or PowerShell as Administrator and run regsvr32 on each file:cmd  
regsvr32 C:\Windows\System32\msac3enc.dll  
regsvr32 C:\Windows\System32\DolbyDecMFT.dll  
  
regsvr32 C:\Windows\SysWOW64\msac3enc.dll  
regsvr32 C:\Windows\SysWOW64\DolbyDecMFT.dll  
  
3. Verify Registration: Open the DirectX Diagnostic Tool (dxdiag.exe), click "'Save All" Information, and open the generated text file. Search the Media Foundation Transforms section to confirm Microsoft Dolby Digital Encoder MFT and Microsoft Dolby Digital Plus Decoder MFT appear as registered.
  
**Important Caveats**  
  
• Windows Feature Updates: Normal cumulative updates and feature upgrades via Windows Update will not delete these files once they are present on your system. You only need your backup if you do a clean install from an ISO.  
• UWP / Modern Windows Apps: Modern store apps (such as the newer Windows Media Player) also require the Microsoft.DolbyAudioExtensions AppX package to use the decoder, which is separate from the Win32 Media Foundation DLLs.  
  
**Downloads**  
The Microsoft.DolbyAudioExtensions and HEVC AppX packages can be downloaded from [here](https://github.com/FactoryXCode/MfPack/tree/Master/MfPack/Redist)  
