package main

import (
	"os"
	"os/exec"
	"path/filepath"
	"testing"
)

func TestSessionNameCLI(t *testing.T) {
	binary := filepath.Join(t.TempDir(), "mux-session-name")
	if output, err := exec.Command("go", "build", "-o", binary, ".").CombinedOutput(); err != nil {
		t.Fatalf("build: %v\n%s", err, output)
	}

	cwd := filepath.Join(t.TempDir(), "simon", "dotfiles")
	if err := os.MkdirAll(cwd, 0o755); err != nil {
		t.Fatal(err)
	}

	for _, tt := range []struct {
		name string
		args []string
		want string
	}{
		{name: "default cwd", want: "simon/dotfiles"},
		{name: "absolute path", args: []string{cwd}, want: "simon/dotfiles"},
		{name: "relative path", args: []string{"../dotfiles/"}, want: "simon/dotfiles"},
		{name: "removed worktree", args: []string{"../dotfiles-feature"}, want: "simon/dotfiles-feature"},
		{name: "punctuation", args: []string{"../my.repo: name"}, want: "simon/my-repo-name"},
		{name: "shallow path", args: []string{"/dotfiles"}, want: "dotfiles"},
		{name: "root", args: []string{"/"}, want: "/"},
	} {
		t.Run(tt.name, func(t *testing.T) {
			cmd := exec.Command(binary, tt.args...)
			cmd.Dir = cwd
			output, err := cmd.CombinedOutput()
			if err != nil {
				t.Fatalf("run: %v\n%s", err, output)
			}
			if string(output) != tt.want+"\n" {
				t.Errorf("got %q, want %q", output, tt.want+"\n")
			}
		})
	}

	for _, args := range [][]string{{"--unknown"}, {"one", "two"}} {
		t.Run("invalid arguments "+args[0], func(t *testing.T) {
			cmd := exec.Command(binary, args...)
			if output, err := cmd.CombinedOutput(); err == nil {
				t.Fatalf("expected failure, got %q", output)
			}
		})
	}
}
