package table

import (
	"bytes"
	"errors"
	"fmt"
	"strconv"

	"github.com/xuri/excelize/v2"
)

const maxUnzippedBytes = 64 << 20

// workbookReader reads the cells of an .xlsx or .xlsm file.
type workbookReader struct {
	file *excelize.File
}

func readWorkbook(content []byte) (sheets []Sheet, err error) {
	file, err := excelize.OpenReader(bytes.NewReader(content), excelize.Options{
		RawCellValue:   true,
		UnzipSizeLimit: maxUnzippedBytes,
		// Nothing goes to the disk, which a container may not let write.
		UnzipXMLSizeLimit: maxUnzippedBytes,
	})
	if err != nil {
		return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	defer func() { err = errors.Join(err, file.Close()) }()

	properties, err := file.GetWorkbookProps()
	if err != nil {
		return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	from1904 := properties.Date1904 != nil && *properties.Date1904

	reader := workbookReader{file: file}
	var built builder
	for _, name := range file.GetSheetList() {
		if visible, err := file.GetSheetVisible(name); err != nil || !visible {
			continue
		}
		built.open(name, from1904)
		if err := reader.readSheet(name, &built); err != nil {
			return nil, err
		}
	}
	return built.sheets, nil
}

func (w *workbookReader) readSheet(name string, built *builder) (err error) {
	rows, err := w.file.Rows(name)
	if err != nil {
		return fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	defer func() { err = errors.Join(err, rows.Close()) }()

	for number := 1; rows.Next(); number++ {
		values, err := rows.Columns()
		if err != nil {
			return fmt.Errorf("%w: %w", ErrUnreadable, err)
		}
		values = values[:min(len(values), maxColumns)]
		cells := make([]Cell, len(values))
		for column, value := range values {
			cells[column] = textCell(value)
			cells[column].IsNumber = w.isNumber(name, column, number, cells[column].Text)
		}
		if err := built.add(number, cells); err != nil {
			return err
		}
	}
	if err := rows.Error(); err != nil {
		return fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	return nil
}

// isNumber tells a number from a text that looks like one. Both reach here as
// the same text, and only "1.234" changes its meaning: a thousand if typed as a
// text, a little more than one if it is a number.
func (w *workbookReader) isNumber(
	sheet string,
	column int,
	line int,
	text string,
) bool {
	if _, err := strconv.ParseFloat(text, 64); err != nil {
		return false
	}
	if !looksGrouped(text) {
		return true
	}
	name, err := excelize.CoordinatesToCellName(column+1, line)
	if err != nil {
		return true
	}
	kind, err := w.file.GetCellType(sheet, name)
	return err != nil || !isTextType(kind)
}

// isTextType tells the types that hold a text. The library calls formula what is
// the text that a formula returned: one that returned a number has no type.
func isTextType(kind excelize.CellType) bool {
	return kind == excelize.CellTypeSharedString || kind == excelize.CellTypeInlineString ||
		kind == excelize.CellTypeFormula
}
