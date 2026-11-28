# Format

Each file documents a single found error, identified by a unique ID. There are generated and minified examples which reproduce the error.

Keys:

- `title`: A short, descriptive title for the error.
- `target`: The name of the tool where the error was encountered.
- `profile`: HDL language (sv, vhdl)
- `list`: Which list the issue belongs to: `issues` (main) or `controversial` or `warnings`. Required.
- `issue_type`: The type of the issue (crash, bad_message, infinite_loop, feature, downstream, warning)
- `short_desc`: A concise summary of the error
- `issue_novelty`: The novelty of the issue (new, already_known, unsupported, late)
- `issue_links`:
  - `url`: A URL to the related issue, if available
  - `local_id`: ID of an existing issue in this repository
  - `link_name`: Text to show
  - `link_icon`: Icon to show
- `maintainers_response`: The reaction of tool maintainers (bug, enhancement, low, wontfix)
- `stage`: The stage or context in which the error was found (parsing, synthesis, simulation)
- `matching_mode`: Defines pattern should be matched to the `whole` command output
- `examples`: A list of examples that reproduce the error, each with:
  - `first_found`: The date the error was first observed
  - `minified_example`: A minimal code snippet that triggers the error
  - `minified_error`: The error message produced by the minimal example
  - `full_error`: The complete error message from the tool
  - `full_example`: The full code example that triggers the error
  - `commit_hash`: The commit hash of the tool version used
  - `version`: The version of the tool in which the error was found or tested.
