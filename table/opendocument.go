package table

import (
	"archive/zip"
	"bytes"
	"encoding/xml"
	"errors"
	"fmt"
	"io"
	"slices"
	"strconv"
	"strings"
)

// Parts of an .ods file, the format of LibreOffice.
const (
	documentPart = "content.xml"
	manifestPart = "META-INF/manifest.xml"
	// encryptionMark is in the manifest of a file with a password.
	encryptionMark = "encryption-data"
	// dayLetters is the day of "2026-04-10T12:00:00".
	dayLetters = len("2026-04-10")
)

// findDocument returns the content of an .ods file. False means that the zip is
// something else, such as an .xlsx.
func findDocument(content []byte) (*zip.Reader, bool) {
	archive, err := zip.NewReader(bytes.NewReader(content), int64(len(content)))
	if err != nil {
		return nil, false
	}
	return archive, slices.ContainsFunc(archive.File, func(file *zip.File) bool { return file.Name == documentPart })
}

func readDocument(archive *zip.Reader) (sheets []Sheet, err error) {
	manifest, err := readPart(archive, manifestPart)
	if err == nil && bytes.Contains(manifest, []byte(encryptionMark)) {
		return nil, ErrProtected
	}
	content, err := readPart(archive, documentPart)
	if err != nil {
		return nil, err
	}
	reader := documentReader{tokens: xml.NewDecoder(bytes.NewReader(content)), hidden: make(map[string]bool)}
	for {
		token, err := reader.tokens.Token()
		if errors.Is(err, io.EOF) {
			return reader.built.sheets, nil
		}
		if err != nil {
			return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
		}
		if element, isStart := token.(xml.StartElement); isStart {
			if err := reader.start(&element); err != nil {
				return nil, err
			}
		}
	}
}

// readPart reads one part of the file, which may not expand without end.
func readPart(archive *zip.Reader, name string) (content []byte, err error) {
	part, err := archive.Open(name)
	if err != nil {
		return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	defer func() { err = errors.Join(err, part.Close()) }()
	content, err = io.ReadAll(io.LimitReader(part, maxUnzippedBytes+1))
	if err != nil {
		return nil, fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	if len(content) > maxUnzippedBytes {
		return nil, fmt.Errorf("%w: %s", ErrTooLong, name)
	}
	return content, nil
}

// documentReader reads the tables of an .ods file, in the order they come.
type documentReader struct {
	tokens *xml.Decoder
	built  builder
	style  string          // the last one that started
	hidden map[string]bool // styles of the hidden sheets
	line   int
}

func (d *documentReader) start(element *xml.StartElement) error {
	switch element.Name.Local {
	case "style":
		d.style = attribute(element, "name")
	case "table-properties":
		d.hidden[d.style] = attribute(element, "display") == "false"
	case "table":
		if d.hidden[attribute(element, "style-name")] {
			return d.skip()
		}
		d.built.open(attribute(element, "name"), false)
		d.line = 0
	case "table-row":
		if len(d.built.sheets) == 0 {
			return d.skip()
		}
		return d.readRow(repetitions(element, "number-rows-repeated"))
	}
	return nil
}

// readRow adds a line as many times as the file repeats it. The blank lines up to
// the end of the sheet come as one that repeats a million times.
func (d *documentReader) readRow(times int) error {
	cells := make([]Cell, 0, defaultCellCapacity)
	for {
		token, err := d.tokens.Token()
		if err != nil {
			return fmt.Errorf("%w: %w", ErrUnreadable, err)
		}
		switch part := token.(type) {
		case xml.StartElement:
			cell, err := d.readCell(&part)
			if err != nil {
				return err
			}
			for range min(repetitions(&part, "number-columns-repeated"), maxColumns-len(cells)) {
				cells = append(cells, cell)
			}
		case xml.EndElement:
			return d.addRow(cells, times)
		}
	}
}

func (d *documentReader) addRow(cells []Cell, times int) error {
	if !slices.ContainsFunc(cells, func(cell Cell) bool { return cell.Text != "" }) {
		d.line += times
		return nil
	}
	for range times {
		d.line++
		if err := d.built.add(d.line, slices.Clone(cells)); err != nil {
			return err
		}
	}
	return nil
}

// readCell prefers the value to the text, which is how the person sees it.
func (d *documentReader) readCell(element *xml.StartElement) (Cell, error) {
	text, err := d.readText()
	if err != nil {
		return Cell{}, err
	}
	switch attribute(element, "value-type") {
	case "float", "currency", "percentage":
		value := attribute(element, "value")
		if _, err := strconv.ParseFloat(value, 64); err == nil {
			return Cell{Text: value, IsNumber: true}, nil
		}
	case "date":
		if day := attribute(element, "date-value"); day != "" {
			return textCell(day[:min(len(day), dayLetters)]), nil
		}
	}
	return textCell(text), nil
}

// readText gathers the text of a cell until it ends, without the comments that a
// person leaves on it.
func (d *documentReader) readText() (string, error) {
	var text strings.Builder
	for depth := 1; depth > 0; {
		token, err := d.tokens.Token()
		if err != nil {
			return "", fmt.Errorf("%w: %w", ErrUnreadable, err)
		}
		switch part := token.(type) {
		case xml.StartElement:
			if part.Name.Local == "annotation" {
				err = d.skip()
				depth-- // its end was skipped with it
			}
			depth++
			text.WriteString(spaceBefore(part.Name.Local))
		case xml.EndElement:
			depth--
		case xml.CharData:
			text.Write(part)
		}
		if err != nil {
			return "", err
		}
	}
	return strings.Join(strings.Fields(text.String()), " "), nil
}

// spaceBefore separates a new paragraph, a tab or a space from what comes before.
// Only a change of style or a link goes on with the same word.
func spaceBefore(element string) string {
	if element == "span" || element == "a" {
		return ""
	}
	return " "
}

func (d *documentReader) skip() error {
	if err := d.tokens.Skip(); err != nil {
		return fmt.Errorf("%w: %w", ErrUnreadable, err)
	}
	return nil
}

func attribute(element *xml.StartElement, name string) string {
	for _, candidate := range element.Attr {
		if candidate.Name.Local == name {
			return candidate.Value
		}
	}
	return ""
}

// repetitions reads how many times a line or a cell repeats: once, unless the
// file says otherwise.
func repetitions(element *xml.StartElement, name string) int {
	times, err := strconv.Atoi(attribute(element, name))
	if err != nil || times < 1 {
		return 1
	}
	return times
}
