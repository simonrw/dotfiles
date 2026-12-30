package main

import (
	"fmt"
	"os"
	"path/filepath"
	"strings"
)

func main() {
	if len(os.Args) > 2 || (len(os.Args) == 2 && strings.HasPrefix(os.Args[1], "-")) {
		fmt.Fprintln(os.Stderr, "Usage: mux-session-name [path]")
		os.Exit(2)
	}

	path := "."
	if len(os.Args) == 2 {
		path = os.Args[1]
	}
	path, err := filepath.Abs(path)
	if err != nil {
		fmt.Fprintln(os.Stderr, err)
		os.Exit(1)
	}

	name := filepath.Base(path)
	parent := filepath.Base(filepath.Dir(path))
	if parent != string(filepath.Separator) {
		name = parent + "/" + name
	}

	name = strings.NewReplacer(".", "-", ":", "-", " ", "").Replace(name)
	fmt.Println(name)
}
