package table

import (
	"bytes"
	"encoding/binary"
	"errors"
	"fmt"
	"io"
	"maps"
	"math"
	"slices"
	"strconv"

	"github.com/richardlehane/mscfb"
)

// Streams of the container of an old Excel file.
const (
	workbookStream  = "Workbook"
	encryptedStream = "EncryptedPackage" // a new file, protected by a password
)

// Records of the format BIFF8, of Excel 97 to 2003. The names are the ones of
// [MS-XLS], the public specification of Microsoft.
const (
	recordFormula    = 0x0006
	recordEOF        = 0x000A
	recordDate1904   = 0x0022
	recordFilePass   = 0x002F
	recordContinue   = 0x003C
	recordBoundSheet = 0x0085
	recordMulRk      = 0x00BD
	recordSST        = 0x00FC
	recordLabelSst   = 0x00FD
	recordNumber     = 0x0203
	recordLabel      = 0x0204
	recordString     = 0x0207
	recordArray      = 0x0221
	recordTable      = 0x0236
	recordRk         = 0x027E
	recordShared     = 0x04BC
	recordBOF        = 0x0809
)

const (
	versionBIFF8     = 0x0600
	recordHeaderSize = 4
	cellHeaderSize   = 6 // line, column and format
	rkSize           = 6 // format and number, in a record with many
	sheetHeaderSize  = 6 // position, visibility and kind, before the name
	doubleSize       = 8
	uint32Size       = 4
	uint16Size       = 2
	sstHeaderSize    = 8

	// A compressed number keeps 30 bits and two flags.
	rkIsHundredths = 1
	rkIsInteger    = 2
	rkFlagBits     = 2
	rkDoubleShift  = 32
	hundredth      = 100

	// How the result of a formula says that it is not a number.
	formulaIsOther  = 0xFFFF
	formulaIsString = 0
)

// oldWorkbook reads the cells of an .xls file.
type oldWorkbook struct {
	stream   []byte
	strings  []string
	sheets   []oldSheet
	from1904 bool
}

// oldSheet tells where a visible sheet starts.
type oldSheet struct {
	name     string
	position int
}

func readOldWorkbook(content []byte) ([]Sheet, error) {
	stream, err := openStream(content)
	if err != nil {
		return nil, err
	}
	workbook := oldWorkbook{stream: stream}
	if err := workbook.readGlobals(); err != nil {
		return nil, err
	}
	var built builder
	for _, sheet := range workbook.sheets {
		built.open(sheet.name, workbook.from1904)
		if err := workbook.readSheet(sheet.position, &built); err != nil {
			return nil, err
		}
	}
	return built.sheets, nil
}

func openStream(content []byte) ([]byte, error) {
	container, err := mscfb.New(bytes.NewReader(content))
	if err != nil {
		return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	for {
		entry, err := container.Next()
		if errors.Is(err, io.EOF) {
			return nil, fmt.Errorf("%w: no workbook inside", ErrUnreadable)
		}
		if err != nil {
			return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
		}
		switch entry.Name {
		case encryptedStream:
			return nil, ErrProtected
		case workbookStream:
			// A stream is never longer than the file that holds it.
			stream, err := io.ReadAll(io.LimitReader(entry, int64(len(content))))
			if err != nil {
				return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
			}
			return stream, nil
		}
	}
}

// readGlobals reads what the sheets share.
func (w *oldWorkbook) readGlobals() error {
	records := recordReader{stream: w.stream}
	first, exists := records.next()
	if !exists || first.kind != recordBOF || first.uint16(0) != versionBIFF8 {
		return fmt.Errorf("%w: older than Excel 97", ErrUnreadable)
	}
	for {
		current, exists := records.next()
		if !exists || current.kind == recordEOF {
			return nil
		}
		switch current.kind {
		case recordFilePass:
			return ErrProtected
		case recordDate1904:
			w.from1904 = current.uint16(0) == 1
		case recordBoundSheet:
			w.addSheet(&current)
		case recordSST:
			w.strings = readStrings(records.withContinuations(current.body))
		}
	}
}

// addSheet keeps the visible sheets of cells: there are also charts and macros.
func (w *oldWorkbook) addSheet(current *record) {
	if len(current.body) < sheetHeaderSize || current.body[4] != 0 || current.body[5] != 0 {
		return
	}
	name := segmentReader{segments: [][]byte{current.body[sheetHeaderSize:]}}
	length := int(name.byte())
	w.sheets = append(w.sheets, oldSheet{
		name:     name.letters(length, name.byte()&stringIsWide != 0),
		position: int(current.uint32(0)),
	})
}

// readSheet reads the cells of a sheet, up to its end.
func (w *oldWorkbook) readSheet(position int, built *builder) error {
	if position > len(w.stream) {
		return fmt.Errorf("%w: sheet out of the file", ErrUnreadable)
	}
	records := recordReader{stream: w.stream, position: position}
	cells := make(grid, defaultRowCapacity)
	depth := 0 // a chart inside the sheet has a start and an end of its own
	for {
		current, exists := records.next()
		if !exists {
			return cells.build(built)
		}
		switch current.kind {
		case recordBOF:
			depth++
		case recordEOF:
			depth--
			if depth <= 0 {
				return cells.build(built)
			}
		default:
			if depth == 1 {
				w.readCells(&current, &records, cells.put)
			}
		}
	}
}

// grid holds the cells by line. They come line by line in most files, but
// nothing requires it.
type grid map[int][]Cell

func (g grid) put(line, column int, cell Cell) {
	if column >= maxColumns {
		return
	}
	cells := g[line]
	for len(cells) <= column {
		cells = append(cells, Cell{})
	}
	cells[column] = cell
	g[line] = cells
}

func (g grid) build(built *builder) error {
	for _, line := range slices.Sorted(maps.Keys(g)) {
		if err := built.add(line+1, g[line]); err != nil {
			return err
		}
	}
	return nil
}

// readCells puts in place the cells of a record. The others are formats, errors
// and everything else that a sheet has.
func (w *oldWorkbook) readCells(
	current *record,
	records *recordReader,
	put func(line, column int, cell Cell),
) {
	if len(current.body) < cellHeaderSize {
		return
	}
	line, column := int(current.uint16(0)), int(current.uint16(uint16Size))
	switch current.kind {
	case recordLabelSst:
		if index := int(current.uint32(cellHeaderSize)); index < len(w.strings) {
			put(line, column, textCell(w.strings[index]))
		}
	case recordLabel:
		put(line, column, textCell(readString(current.body[cellHeaderSize:])))
	case recordNumber:
		put(line, column, numberCell(current.double(cellHeaderSize)))
	case recordRk:
		put(line, column, numberCell(expand(current.uint32(cellHeaderSize))))
	case recordMulRk:
		for start := uint32Size; start+rkSize <= len(current.body)-uint16Size; start += rkSize {
			put(line, column, numberCell(expand(current.uint32(start+uint16Size))))
			column++
		}
	case recordFormula:
		if current.uint16(cellHeaderSize+doubleSize-uint16Size) != formulaIsOther {
			put(line, column, numberCell(current.double(cellHeaderSize)))
			return
		}
		// The text of a result comes in the next record that is not of a formula.
		if len(current.body) > cellHeaderSize && current.body[cellHeaderSize] == formulaIsString {
			records.skipFormulas()
			if text, exists := records.nextOf(recordString); exists {
				put(line, column, textCell(readString(text.body)))
			}
		}
	}
}

func numberCell(number float64) Cell {
	if math.IsNaN(number) || math.IsInf(number, 0) {
		return Cell{}
	}
	return Cell{Text: strconv.FormatFloat(number, 'f', -1, 64), IsNumber: true}
}

// expand returns the number that a cell keeps in 32 bits.
func expand(compressed uint32) float64 {
	number := math.Float64frombits(uint64(compressed&^(rkIsHundredths|rkIsInteger)) << rkDoubleShift)
	if compressed&rkIsInteger != 0 {
		number = float64(int32(compressed) >> rkFlagBits) //nolint:gosec // the sign is part of the 32 bits
	}
	if compressed&rkIsHundredths != 0 {
		number /= hundredth
	}
	return number
}

// record is a piece of an old Excel file.
type record struct {
	kind uint16
	body []byte
}

// uint16 returns zero after the end of the record, as the other readers do: a
// broken file gives strange cells, which its rules refuse, and never a crash.
func (r *record) uint16(offset int) uint16 {
	if offset+uint16Size > len(r.body) {
		return 0
	}
	return binary.LittleEndian.Uint16(r.body[offset:])
}

func (r *record) uint32(offset int) uint32 {
	if offset+uint32Size > len(r.body) {
		return 0
	}
	return binary.LittleEndian.Uint32(r.body[offset:])
}

func (r *record) double(offset int) float64 {
	if offset+doubleSize > len(r.body) {
		return 0
	}
	return math.Float64frombits(binary.LittleEndian.Uint64(r.body[offset:]))
}

// recordReader walks the records of a stream.
type recordReader struct {
	stream   []byte
	position int
}

func (r *recordReader) next() (record, bool) {
	if r.position+recordHeaderSize > len(r.stream) {
		return record{}, false
	}
	header := r.stream[r.position:]
	start := r.position + recordHeaderSize
	end := start + int(binary.LittleEndian.Uint16(header[uint16Size:]))
	if end > len(r.stream) {
		return record{}, false
	}
	r.position = end
	return record{kind: binary.LittleEndian.Uint16(header), body: r.stream[start:end]}, true
}

// skipFormulas passes the text that alike formulas share, which comes after the first
// cell that uses it.
func (r *recordReader) skipFormulas() {
	for _, kind := range [...]uint16{recordShared, recordArray, recordTable} {
		if _, exists := r.nextOf(kind); exists {
			return // a cell has at most one
		}
	}
}

// nextOf returns the next record only if it is of a kind, and else stays before
// it.
func (r *recordReader) nextOf(kind uint16) (record, bool) {
	before := r.position
	current, exists := r.next()
	if !exists || current.kind != kind {
		r.position = before
		return record{}, false
	}
	return current, true
}

// withContinuations returns a body and the ones that continue it: a record has
// at most 8 KB.
func (r *recordReader) withContinuations(body []byte) [][]byte {
	segments := [][]byte{body}
	for {
		current, exists := r.nextOf(recordContinue)
		if !exists {
			return segments
		}
		segments = append(segments, current.body)
	}
}
