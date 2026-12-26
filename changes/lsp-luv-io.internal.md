- Replace the language server's Eio I/O backend with the existing Luv/libuv
  dependency, removing Eio and its transitive runtime dependencies.
- Remove the redundant filesystem base path from language-server state; resolve
  project files from workspace roots, package configuration, and document URIs.
