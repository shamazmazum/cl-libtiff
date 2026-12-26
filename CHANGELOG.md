# Changelog

## Version 0.1.1

* Bug fix: Proper signature for `TIFFGetField`, fixes a crash on MacOS.

## Version 0.1

* Basic libtiff API support: Opening a file for reading/writing, simple image
  reading via `TIFFReadRGBAImage`, reading/writing image tags (some of them),
  per-scanline IO, directory manipulation.
