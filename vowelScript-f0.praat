form Specify the locations of textgrids and the output dataframe
  word dirWav C:\Users\j797h417\Dropbox\Students\An_Adam
endform

# Define the output data file where you will record the acoustic measurements
resultFile$ = dirWav$ + "/" + "vowelData.txt"
appendFileLine: resultFile$,"file",tab$,"vdur"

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
    Zoom in
    Zoom in
    pause Move the cursor to the vowel onset
    vOn = Get cursor
    pause Move the cursor to the vowel offset
    vOff = Get cursor
  endeditor

  # Add intervals to the textgrid
  selectObject: "TextGrid " + fileName$
  Insert boundary: 1, vOn
  Insert boundary: 1, vOff
  Set interval text: 1, 2, "onset"
  vdur = vOff - vOn

  # Save the textgrid
  selectObject: "TextGrid " + fileName$
  Save as text file: dirWav$ + "/" + fileName$ + ".TextGrid"

  # Remove the sound file and textgrid from the objects list
  selectObject: "Sound " + fileName$
  plusObject: "TextGrid " + fileName$
  Remove

  # Write the acoustic measurements to the data file
  appendFileLine: resultFile$,fileName$,tab$,vdur

endfor