form Specify the locations of textgrids and the output dataframe
  word dirWav C:\Users\j797h417\Dropbox\Students\An_Adam
endform

# Define the output data file where you will record the acoustic measurements
resultFile$ = dirWav$ + "/" + "vowelData.txt"
appendFileLine: resultFile$,"file",tab$,"vOn",tab$,"vOff",tab$,"vOnf0",tab$,"vOfff0",tab$,"vdur",tab$,"h1db",tab$,"h2db",tab$,"h1h2"

# Get a list of the sound files in the directory
Create Strings as file list: "fileList", dirWav$ + "/*.wav"

# Find out how many sound files there are
selectObject: "Strings fileList"
nStr = Get number of strings

# Loop over the list of sound files
for i from 1 to nStr
  selectObject: "Strings fileList"
  wavName$ = Get string: i
  Read from file: dirWav$ + "/" + wavName$
  fileName$ = wavName$ - ".wav"
  selectObject: "Sound " + fileName$
  Convert to mono
  selectObject: "Sound " + fileName$ + "_mono"
  Rename: fileName$
  selectObject: "Sound " + fileName$
  To TextGrid: "vowel", ""

  # Once you've read in the sound file and created the textgrid, open them in the editor
  selectObject: "Sound " + fileName$
  plusObject: "TextGrid " + fileName$
  View & Edit

  # Look at the sound file and mark the vowel on/offset, and get pitch
  editor: "TextGrid " + fileName$
    Zoom in
	Zoom in
    pause Move the cursor to the vowel onset
    vOn = Get cursor
    vOnf0 = Get pitch
    pause Move the cursor to the vowel offset
    vOff = Get cursor
    vOfff0 = Get pitch
    Move cursor to: vOn + (vOff-vOn)/2
    midf0 = Get pitch
  endeditor

  # Add intervals to the textgrid
  selectObject: "TextGrid " + fileName$
  Insert boundary: 1, vOn
  Insert boundary: 1, vOff
  Set interval text: 1, 2, "v"
  vdur = vOff - vOn
  vMid = vOn + (vdur/2)

  # Get H1-H2
  h1range = midf0 + 80
  editor: "TextGrid " + fileName$
    Select... vMid-0.015 vMid+0.015
    Extract windowed selection...  slice Hamming 1 yes
  endeditor
    
  To Spectrum
  To Ltas (1-to-1)

  select Ltas slice
  h1Hz = Get frequency of maximum... 0 h1range None
  h2Hz = Get frequency of maximum... h1Hz+50 h1Hz*2+50 None

  select Spectrum slice
  Edit
    
  editor Spectrum slice
    Zoom... 0 2000
    Select... h1Hz h2Hz
    pause Make sure that you are picking the correct H1 and H2
    h1Hz = Get start of selection
    h2Hz = Get end of selection
  endeditor
        
  select Ltas slice
  h1db = Get value at frequency... h1Hz Nearest
  h2db = Get value at frequency... h2Hz Nearest
  h1h2 = 'h1db' - 'h2db'

  # Remove the spectrum objects from the objects list
  select Sound slice
  plus Spectrum slice
  plus Ltas slice
  Remove

  # Save the textgrid
  selectObject: "TextGrid " + fileName$
  Save as text file: dirWav$ + "/" + fileName$ + ".TextGrid"

  # Remove the sound file and textgrid from the objects list
  selectObject: "Sound " + fileName$
  plusObject: "TextGrid " + fileName$
  Remove

  # Write the acoustic measurements to the data file
  appendFileLine: resultFile$,fileName$,tab$,vOn,tab$,vOff,tab$,vOnf0,tab$,vOfff0,tab$,vdur,tab$,h1db,tab$,h2db,tab$,h1h2

endfor