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

- Treat the cloud environment as a development and testing
  environment, not my personal workstation.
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

- Keep changes focused on the requested task.
- Use meaningful, concise commit messages.
- Do not commit generated files, caches, or credentials.
- Do not push or merge changes without authorization.

## Task Completion

- Summarize what changed.
- Report validation results.
- Provide any necessary local activation or testing steps.
- Keep explanations concise and actionable.
