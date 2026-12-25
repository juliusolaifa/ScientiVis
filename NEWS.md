# scientivis 0.1.0

- Initial release with a source-backed getting-started guide and local MathML rendering.

# scientivis 0.1.0.9028

- Development version with neutral theme identifiers and revised branding. The scientific methods and graphics recipes are unchanged.

- Standalone composition auditing and grob construction use an owned fileless
  PDF device when there is no active device. Caller-owned devices are preserved.
- Added an executable scientific workflows vignette and a version-specific
  software citation. Updated the package description and composition help.

# scientivis 0.1.0.9027

- Sparse grouped intervals retain all registered category labels while preserving
  the supplied estimates, endpoints, and dodge positions.
- Composition PDF export runs its specification audit on the owned export
  device, preventing unintended default PDF creation and preserving caller devices.
