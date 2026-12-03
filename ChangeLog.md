## 0.1.2 (2026-12-03)
- `run` is now the default command
- fix rootful sandbox startup and report base sandbox setup failures directly
- if session dir is unsafe, run without session tracking

## 0.1.1 (2026-11-05)
- preserve user and group name for SSSD or Directory account

## 0.1.0 (2026-10-30)
- initial bwrap isolator
- private networking through pasta by default, with offline and host modes
- introduce run, enter, and list subcommands
