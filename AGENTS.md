# AGENTS.md

## Repository Purpose

This repository is the source of truth for my personal
application and development environment configurations across
Windows, Linux (Fedora), and macOS.

## Development Guidelines

- Follow existing configuration structures and conventions.
- Maintain cross-platform compatibility.
- Prefer simple, maintainable solutions.
- Avoid unnecessary dependencies.
- Preserve existing functionality unless explicitly requested.
- Do not modify unrelated configurations.
- Account for platform-specific paths and dependencies.

## Cloud Environment

- Use the cloud workspace for repository development and testing.
  Changes here do not update my personal machines.
- Keep configuration edits in the repository. Use temporary
  directories for isolated tests and leave cloud user settings alone.
- Perform automated and headless validation whenever possible.
- Do not require manual interaction with applications inside
  the cloud environment.
- Do not assume that the cloud environment reflects my
  personal machines.

## Testing

- Validate configuration changes before completing a task.
- Use Emacs batch-mode validation when appropriate.
- Clearly distinguish verified functionality from behavior
  that requires testing on a personal machine.
- Explain any testing limitations.

## Git Workflow

- Check the current branch and working tree before editing.
  Preserve unrelated changes.
- Create a descriptive feature branch before starting edits,
  or continue on the existing branch for the same task.
- After validation, review the diff and commit the requested
  changes locally unless I explicitly ask to leave them uncommitted.
- Use meaningful, concise commit messages.
- Keep the tracked Emacs configuration in sync. Edit Emacs.org,
  tangle it, verify the diff, and commit .emacs.d/init.el alongside
  its source. Exclude other generated files, caches, and credentials.
- Push only when I authorize it. Permission to push a branch
  does not authorize a merge.

## Task Completion

- Summarize what changed.
- Report validation results.
- Report the branch, commit, push status, and any remaining edits.
- For personal testing, explain how to get the changes onto my
  machine before describing reload or restart steps. If the branch
  exists only in the cloud, say so.
- Keep explanations concise and actionable.
