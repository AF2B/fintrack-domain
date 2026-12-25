// Package table reads the spreadsheets that people have: files of Excel, new and
// old, and of LibreOffice, texts with separators and the OFX statements of banks.
// It returns cells and what they mean as money
// and dates; what each column is for belongs to who calls it.
//
// It imports money and calendar, and does no I/O: the whole file comes in memory.
package table

import (
	"bytes"
	"errors"
	"fmt"
	"strings"
)

// Limits of a file. They leave room for decades of entries and stop a small
// file that expands without end.
const (
	MaxRows = 100_000

	maxColumns = 256
	maxCells   = 2_000_000
	// defaultRowCapacity fits a month of entries.
	defaultRowCapacity = 128
	// defaultCellCapacity fits the columns of most files.
	defaultCellCapacity = 8
)

// Errors reported by this package.
var (
	ErrUnreadable = errors.New("not a spreadsheet")
	ErrProtected  = errors.New("spreadsheet protected by a password")
	ErrTooLong    = errors.New("spreadsheet too long")
)

// How each kind of file starts.
var (
	zipSignature      = []byte("PK\x03\x04")
	compoundSignature = []byte{0xD0, 0xCF, 0x11, 0xE0, 0xA1, 0xB1, 0x1A, 0xE1}
)

// Sheet is one visible sheet of a file.
type Sheet struct {
	Name string // empty in a text, which has only one
	Rows []Row

	// from1904 tells that the days are counted from 1904, as old versions of
	// Excel for Mac did, and not from 1900.
	from1904 bool
}

// Row is a line that has some content.
type Row struct {
	Number int // as the program that opens the file shows it, from 1
	Cells  []Cell
}

// Cell is the content of a cell, without the spaces around it.
type Cell struct {
	Text string
	// IsNumber tells that the file holds a number, written here with "." and no
	// thousands. In any other cell, the separators depend on who typed them.
	IsNumber bool
}

// Cell returns the cell of a column, counted from 0. A column that the line does
// not have is empty.
func (r *Row) Cell(column int) Cell {
	if column < 0 || column >= len(r.Cells) {
		return Cell{}
	}
	return r.Cells[column]
}

// Read returns the visible sheets of a file. The content tells its kind, not the
// name: many banks give the name ".xls" to something else.
//
// The error is [ErrUnreadable], [ErrProtected] or [ErrTooLong].
func Read(content []byte) ([]Sheet, error) {
	switch {
	case bytes.HasPrefix(content, zipSignature):
		if archive, isDocument := findDocument(content); isDocument {
			return readDocument(archive)
		}
		return readWorkbook(content)
	case bytes.HasPrefix(content, compoundSignature):
		return readOldWorkbook(content)
	default:
		return readText(content)
	}
}

// builder gathers the lines of a sheet and enforces the limits of a file.
type builder struct {
	sheets []Sheet
	cells  int
}

func (b *builder) open(name string, from1904 bool) {
	b.sheets = append(b.sheets, Sheet{
		Name: name, Rows: make([]Row, 0, defaultRowCapacity), from1904: from1904,
	})
}

// add keeps a line of the last sheet, unless it is blank.
func (b *builder) add(number int, cells []Cell) error {
	cells = cells[:min(len(cells), maxColumns)]
	for len(cells) > 0 && cells[len(cells)-1].Text == "" {
		cells = cells[:len(cells)-1]
	}
	if len(cells) == 0 {
		return nil
	}
	sheet := &b.sheets[len(b.sheets)-1]
	b.cells += len(cells)
	if len(sheet.Rows) == MaxRows || b.cells > maxCells {
		return fmt.Errorf("%w: line %d", ErrTooLong, number)
	}
	sheet.Rows = append(sheet.Rows, Row{Number: number, Cells: cells})
	return nil
}

// textCell trims the text, also of the space that never breaks and that comes
// with a table copied from a page.
func textCell(text string) Cell {
	return Cell{Text: strings.TrimSpace(text)}
}
