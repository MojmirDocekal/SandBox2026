This repository serves as a replacement for carrying a USB stick. Slides and other items are automatically deleted at regular intervals.

The daily cleanup deletes files after 30 days, except files in
`teaching/semester-persistent/` (including subfolders), which are kept for
180 days. Age is measured from the last Git commit that changed each file.
