package table

import (
	"encoding/binary"
	"unicode/utf16"
)

// Flags of a text in an old Excel file.
const (
	stringIsWide    = 0x01 // two bytes for each letter
	stringHasExtra  = 0x04 // data of Asian languages after the letters
	stringHasFormat = 0x08 // changes of font after the letters

	formatRunSize = 4
)

// readStrings returns every text of a workbook: a cell only keeps the number of
// its text.
//
// Parameters:
//   - segments: body of the record and of the ones that continue it
func readStrings(segments [][]byte) []string {
	reader := segmentReader{segments: segments}
	reader.skip(uint32Size) // how many cells have a text
	count := int(reader.uint32())

	size := 0
	for _, segment := range segments {
		size += len(segment)
	}
	// The file says the count, so it is only believed up to what fits: no text
	// takes less than its length and flags.
	texts := make([]string, 0, min(count, size/(uint16Size+1)))
	for len(texts) < count && !reader.isDone() {
		texts = append(texts, reader.string())
	}
	return texts
}

// readString returns the text of a record that has only one.
func readString(body []byte) string {
	reader := segmentReader{segments: [][]byte{body}}
	return reader.string()
}

// segmentReader reads across the records that share one content. After the end
// it returns zeros.
type segmentReader struct {
	segments [][]byte
}

func (s *segmentReader) isDone() bool {
	for len(s.segments) > 0 && len(s.segments[0]) == 0 {
		s.segments = s.segments[1:]
	}
	return len(s.segments) == 0
}

func (s *segmentReader) byte() byte {
	if s.isDone() {
		return 0
	}
	value := s.segments[0][0]
	s.segments[0] = s.segments[0][1:]
	return value
}

func (s *segmentReader) uint16() uint16 {
	return binary.LittleEndian.Uint16([]byte{s.byte(), s.byte()})
}

func (s *segmentReader) uint32() uint32 {
	return binary.LittleEndian.Uint32([]byte{s.byte(), s.byte(), s.byte(), s.byte()})
}

func (s *segmentReader) skip(count int) {
	for count > 0 && !s.isDone() {
		taken := min(count, len(s.segments[0]))
		s.segments[0] = s.segments[0][taken:]
		count -= taken
	}
}

func (s *segmentReader) string() string {
	length := int(s.uint16())
	flags := s.byte()
	runs, extra := 0, 0
	if flags&stringHasFormat != 0 {
		runs = int(s.uint16())
	}
	if flags&stringHasExtra != 0 {
		extra = int(s.uint32())
	}
	text := s.letters(length, flags&stringIsWide != 0)
	s.skip(runs*formatRunSize + extra)
	return text
}

// letters reads the letters of a text. When they go on in the next record, it
// starts by telling again how wide they are.
func (s *segmentReader) letters(count int, isWide bool) string {
	units := make([]uint16, 0, count)
	for len(units) < count && len(s.segments) > 0 {
		segment, width := s.segments[0], 1
		if isWide {
			width = uint16Size
		}
		taken := min(count-len(units), len(segment)/width)
		for index := range taken {
			if isWide {
				units = append(units, binary.LittleEndian.Uint16(segment[index*width:]))
			} else {
				units = append(units, uint16(segment[index]))
			}
		}
		s.segments[0] = segment[taken*width:]
		if len(units) < count {
			s.segments = s.segments[1:]
			isWide = s.byte()&stringIsWide != 0
		}
	}
	return string(utf16.Decode(units))
}
