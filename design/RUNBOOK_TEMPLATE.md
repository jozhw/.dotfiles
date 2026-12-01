---
title: <Service Name>
description: <One line — what this service is and why I run it.>
---

<!--
Copy this file into docs/src/content/docs/garage/<service>.md and fill it in.
Keep the section order consistent across services so runbooks are scannable
under pressure. Delete sections that genuinely don't apply, but prefer "N/A"
over silent omission so it's clear the question was considered.
-->

<Short intro: what the service does, and a link to its upstream docs/wiki.>

## Setup

Where the compose file lives and how to bring it up for the first time.

```shell
cd src/garage/<Service>/docker
docker compose up -d
```

- **Config / `.env`:** which env vars must exist, and where to get their values.
- **Volumes / data path:** where persistent data lives on the host.
- **First-run steps:** initial admin account, migrations, etc.

## Access

How to reach it (URL, port, reverse proxy / Tailscale entry) and where creds live.

## Backup & Restore

What to back up and the exact commands to restore it. This is the section that
matters most — write it as if you're recovering on a fresh box.

```shell
# backup
# restore
```

## Common breakage

Symptoms I've actually hit and the fix:

- **<symptom>** → <fix>
- **Permission errors on the data volume** → see [Permissions](/reference/permissions/).

## Notes

Anything else worth remembering: upgrade gotchas, related services, links.
