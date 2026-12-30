# Deployment

Use this guide to install a Boilerplate binary, its sandbox wrapper, and user
documentation into one prefix. It assumes a Linux host and a binary built from
this repository. See [Build and test](../README.md#build-and-test) for
prerequisites.

## Install the bundle

1. Choose a prefix such as `/opt/boilerplate`.
2. From the repository root, install the executable, wrapper, and documentation.
   Run the commands with permission to write the chosen prefix.

   ```sh
   install -d /opt/boilerplate/bin /opt/boilerplate/share/boilerplate/docs
   install -m 0755 _build/default/bin/main.exe /opt/boilerplate/bin/boilerplate
   install -m 0755 sandbox.sh /opt/boilerplate/bin/sandbox.sh
   cp -a docs/. /opt/boilerplate/share/boilerplate/docs/
   ```

3. Save the wrapper and documentation settings in
   `/opt/boilerplate/config.toml`.

   ```toml
   [agent]
   docs_dir = "/opt/boilerplate/share/boilerplate/docs"

   [sandbox]
   wrapper = "/opt/boilerplate/bin/sandbox.sh"
   ```

   Use an absolute `docs_dir` path for a deployed installation. Relative paths
   are resolved from the process working directory, not from the configuration
   file. Without `docs_dir`, Boilerplate looks for `docs/` next to the
   executable; the explicit setting avoids depending on that layout.

4. Add the model registry and other settings described in
   [Configuration](configuration.md).

## Verify the documentation mount

The host directory must be readable and contain a readable regular `index.md`.
The sandbox exposes it read-only at `/opt/boilerplate-docs`; that is the sandbox
destination, not the host path.

Create a temporary session and check the mounted file:

```sh
/opt/boilerplate/bin/boilerplate --config /opt/boilerplate/config.toml \
  --session-dir ./sessions new deploy-check
/opt/boilerplate/bin/boilerplate --config /opt/boilerplate/config.toml \
  --session-dir ./sessions shell deploy-check \
  'test -f /opt/boilerplate-docs/index.md && test -r /opt/boilerplate-docs/index.md'
```

Both commands must succeed. The second command produces no output when the
documentation is readable and `index.md` is a regular file.

## Keep documentation editable

The built-in documentation mount is read-only. If agents must edit the
documentation, attach the project read-write and set `docs_dir` to the editable
copy's host path. The sandbox sees that project as `/workspace`, but `docs_dir`
is resolved on the host; do not confuse the two paths. Alternatively, provide a
writable configured mount at the documentation host path. See
[Sandbox mounts](configuration.md#sandbox-mounts) for mount precedence and path
restrictions.
