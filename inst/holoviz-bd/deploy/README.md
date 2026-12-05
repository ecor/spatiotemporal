# Public deployment of the PostgreSQL explorer (nginx + HTTPS)

Publishes the HoloViz explorer of `inst/holoviz-bd` at

    https://rendena103.cloud/spatiotemporal/

without RStudio login, with a **read-only** database user.

```
browser ──https:443──> nginx ──http──> Panel 127.0.0.1:5010 ──> PostgreSQL 127.0.0.1:55432 (user www, read only)
```

Panel listens only on `127.0.0.1`: from outside the server only nginx (ports
80/443) is reachable.

## Files

| File | Purpose |
|---|---|
| `env.www.example` | template of `inst/docker/.env.www`, the credentials of the read-only user |
| `create_www_user.R` | creates/updates the read-only PostgreSQL role (`www`) from `.env.www` |
| `run_public.sh` | starts Panel in public mode (`--public`, `--prefix`, `--address 127.0.0.1`) |
| `spatiotemporal-public.service` | systemd unit: starts `run_public.sh` at boot and restarts it on failure |
| `nginx-spatiotemporal.conf` | nginx site: reverse proxy (with websockets) of `/spatiotemporal/` |
| `apache-spatiotemporal.conf` | the same for **Apache**, when Apache already uses ports 80/443 (step 4b) |

Public mode (`app.py --public`):

- no **Reload from database** button (the user `www` cannot refresh the summary views);
- connection details (user, host, port) are not shown;
- stations and availability are read again every hour (`STDB_CACHE_TTL`, seconds),
  so new data appear without restarting the service.

## 1. Credentials file (as ecor)

```bash
cd ~/local/rpackages/jrc/spatiotemporal
git pull
cp inst/holoviz-bd/deploy/env.www.example inst/docker/.env.www
nano inst/docker/.env.www          # POSTGRES_PASSWORD = password of www
chmod 600 inst/docker/.env.www     # (inst/docker/.env.www is ignored by git)
```

## 2. Read-only database user (as ecor)

```bash
Rscript inst/holoviz-bd/deploy/create_www_user.R
```

Creates (or updates) the role `www` with the password of `.env.www`: login,
`SELECT` on all tables and views (also future ones), read-only transactions,
`statement_timeout` 120 s, at most 30 connections. At the end it checks that
`www` can read and cannot write (`write refused, OK`).

## 3. Test (as ecor)

```bash
inst/holoviz-bd/deploy/run_public.sh &
curl -s -o /dev/null -w "%{http_code}\n" http://127.0.0.1:5010/spatiotemporal/    # 200
kill %1
```

The log must show `[stdb_pg] loaded in ...s from postgresql://www@...`.

## 4. nginx and HTTPS (as root: `su -`)

```bash
apt install nginx certbot python3-certbot-nginx

cp /home/ecor/local/rpackages/jrc/spatiotemporal/inst/holoviz-bd/deploy/nginx-spatiotemporal.conf \
   /etc/nginx/sites-available/spatiotemporal
ln -s /etc/nginx/sites-available/spatiotemporal /etc/nginx/sites-enabled/
nginx -t && systemctl reload nginx

certbot --nginx -d rendena103.cloud        # certificate + HTTPS + redirect from HTTP
```

If nginx already serves other sites for `rendena103.cloud`, copy only the two
`location` blocks into the existing `server` block.

Ports **80 and 443** must be open: in the firewall of the Aruba control
panel and, if active, in `ufw` (`ufw allow 'Nginx Full'`). Port 5010 must
stay closed. The certificate is renewed automatically by certbot.

## 4b. Apache instead of nginx (as root)

If ports 80/443 are already used by Apache (`ss -ltnp | grep ':80'` shows
`apache2`), publish the app through Apache instead of nginx: Apache keeps
serving its other sites. Do not start nginx (`systemctl disable --now nginx`
or `apt remove nginx`).

```bash
apt install python3-certbot-apache
a2enmod proxy proxy_http proxy_wstunnel headers
cp /home/ecor/local/rpackages/jrc/spatiotemporal/inst/holoviz-bd/deploy/apache-spatiotemporal.conf \
   /etc/apache2/conf-available/spatiotemporal.conf
a2enconf spatiotemporal
apache2ctl configtest && systemctl reload apache2

certbot --apache -d rendena103.cloud       # certificate + HTTPS + redirect from HTTP
```

The configuration is global (`conf-available`), so it is valid for all the
virtual hosts, also for the HTTPS one created by certbot. The websocket
(`/spatiotemporal/ws`) goes through `mod_proxy_wstunnel`, so it works with
every Apache 2.4.

## 5. Service (as root)

```bash
cp /home/ecor/local/rpackages/jrc/spatiotemporal/inst/holoviz-bd/deploy/spatiotemporal-public.service \
   /etc/systemd/system/
systemctl daemon-reload
systemctl enable --now spatiotemporal-public
systemctl status spatiotemporal-public
journalctl -u spatiotemporal-public -f      # log
```

Open <https://rendena103.cloud/spatiotemporal/> from any browser.

## Maintenance

| What | How |
|---|---|
| new data loaded into the database | refresh the summary views as owner (`stdb_refresh_summaries(con)` in R); the public app reads them within one hour (or `systemctl restart spatiotemporal-public`) |
| new version of the app (`git pull`) | `systemctl restart spatiotemporal-public` (as root) |
| stop the public app | `systemctl stop spatiotemporal-public` (and `systemctl disable` to keep it off after reboot) |
| password for the whole app | uncomment `auth_basic` in the nginx site and create the file with `htpasswd -c /etc/nginx/.htpasswd-stdb <user>` (package `apache2-utils`) |
| change port, path or host | `Environment=` lines of the systemd unit **and** `proxy_pass`/`location` of the nginx site |

## Troubleshooting

| Symptom | Cause / fix |
|---|---|
| App takes minutes to open | summary views missing (`WARNING: summary views not found` in `journalctl -u spatiotemporal-public`): run `stdb_refresh_summaries(con)` as owner, then restart the service |
| `502 Bad Gateway` | Panel is not running: `systemctl status spatiotemporal-public`, `journalctl -u spatiotemporal-public` |
| Page loads but stays empty (only the blue header) | websocket not passing through the proxy: with Apache, use the current `apache-spatiotemporal.conf` (explicit `ws://` rule for `/spatiotemporal/ws`); otherwise websocket refused: `STDB_PUBLIC_HOST` must be the host name in the browser address (`rendena103.cloud`); check the `Upgrade`/`Connection` headers in nginx |
| `password authentication failed for user "www"` | wrong password in `.env.www`, or `create_www_user.R` not run |
| `permission denied for table ...` | tables created by another user: run `create_www_user.R` again |
| certbot fails | ports 80/443 closed in the Aruba firewall, or DNS of `rendena103.cloud` not pointing to the server |
