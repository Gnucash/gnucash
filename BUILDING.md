# Building this branch on Windows

Notes for building and running the `winkeyring-future` branch (GnuCash `future`,
6.0) on Windows with the MSYS2 UCRT64 environment. It was written while testing
the Windows Credential Manager password store, so it ends with how to test that.

The `stable` branch (5.x) cannot be built with this environment because it needs
WebKitGtk, which MSYS2 no longer provides.

## 1. Set up the MSYS2 environment

Use the `future` branch of <https://github.com/Gnucash/gnucash-on-windows>; its
`master` branch is the older jhbuild system.

In PowerShell:

```
git clone https://github.com/Gnucash/gnucash-on-windows C:\gcdev64\src\gnucash-on-windows
cd C:\gcdev64\src\gnucash-on-windows
git checkout future
.\setup-mingw64.ps1 -target_dir C:\gcdev64
```

Avoid paths with spaces. If PowerShell refuses to run the script, run
`set-executionpolicy RemoteSigned -scope LocalMachine` in an administrator
PowerShell first. The script must be run from inside the repository, because it
looks for `setup-mingw64.sh` in the current directory.

The script prints "ready" even if package installs failed, so check that the
compiler exists:

```
ls /c/gcdev64/msys2/ucrt64/bin/gcc.exe
```

### If packages fail with "exists in filesystem"

A previous run of the script can leave a stray `htmlhelp.h` that conflicts with
`mingw-w64-headers`, which blocks `headers`, `crt` and `gcc`. Remove the leftovers
and install the missing packages (UCRT64 shell):

```
rm -f /ucrt64/include/htmlhelp.h /ucrt64/lib/htmlhelp.def /ucrt64/lib/libhtmlhelp.a
pacman -S --needed mingw-w64-ucrt-x86_64-headers mingw-w64-ucrt-x86_64-crt \
    mingw-w64-ucrt-x86_64-winpthreads mingw-w64-ucrt-x86_64-gcc
```

Packages the script installs that are not part of MSYS2 (aqbanking, guile3,
libdbi-drivers, libofx, swig) come from the `[gnc-ucrt64]` repository. If pacman
cannot find them, add this to `msys2\etc\pacman.conf`:

```
[gnc-ucrt64]
SigLevel = Optional TrustAll
Server = https://github.com/Gnucash/gnucash-windows-deps-repo/releases/download/gnc-ucrt64-repo/
```

## 2. Environment for the build

The build needs two Guile variables set (it stops with a CMake error otherwise).
Save this as `.build-env.sh` next to the sources, and keep it out of commits:

```
export MSYSTEM=UCRT64
source /etc/profile >/dev/null 2>&1
export PATH=/ucrt64/bin:/usr/bin:/c/Windows/System32:/c/Windows
export TZ=America/Los_Angeles
export GUILE_AUTO_COMPILE=0
export GUILE_LOAD_PATH="$MSYSTEM_PREFIX/share/guile/3.0/"
export GUILE_LOAD_COMPILED_PATH="$MSYSTEM_PREFIX/lib/guile/3.0/ccache"
```

These are the values used by `.github/workflows/windows-tests.yml`, which is the
reference recipe for this environment.

## 3. Configure and build

Open the **MSYS2 UCRT64** shell (`C:\gcdev64\msys2\ucrt64.exe`, not the plain
MSYS2 one):

```
source /path/to/this/checkout/.build-env.sh
cd /path/to/this/checkout
mkdir -p .build && cd .build
cmake -G Ninja ..
ninja
```

The first build is about 1100 steps. Running `ninja` again only rebuilds what
changed, so an interrupted build can simply be resumed. `ninja check` runs the
tests.

To keep a log and see every error instead of stopping at the first:

```
ninja -k 0 > ninja.log 2>&1
```

A failure shows as `FAILED:` followed by the compiler command and its output.

## 4. Run

In the same shell, with the environment loaded:

```
.build/bin/gnucash
```

## 5. Testing the Credential Manager store

You need a SQL book. The environment includes the libdbi drivers for Postgres,
MySQL and SQLite.

1. Open or save a book to a database URI, for example
   `postgres://user@localhost/dbname`, and enter the password.
2. `cmdkey /list | findstr GnuCash` should show a `GnuCash:postgres://...` entry.
3. Close GnuCash, start it again and open the same book. There should be no
   password prompt.
4. Change the password on the server and open the book. A "Could not log in"
   dialog should offer *Enter Password*. After entering the new password the book
   opens and the stored entry is replaced.
5. Stop the database server and open the book. The same dialog appears. Choose
   *Cancel* and check the entry is still in `cmdkey /list`.

To remove a test entry: `cmdkey /delete:<target name as listed>`.

## Notes

- `libsecret` is skipped on Windows (see `CMakeLists.txt`), so the Credential
  Manager is the only password store in this build.
- `config.h` in the build directory shows which backends were enabled:
  `grep -n "HAVE_WIN_CREDMAN\|HAVE_LIBSECRET" .build/common/config.h`.
