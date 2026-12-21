# NETLIB.BBC v1.00 — Libreria HTTP, FTP (PASV) y SMTP para BBC BASIC MSX2

Libreria `INSTALL` paginada (cabe en un unico segmento de 16 KB en Pagina 2) sobre el soporte nativo `net.asm` (TCP/IP UNAPI 1.0: InterNestor Lite 2.0, GR8NET, MSXPi).

## Instalacion en MSX-DOS 2

```basic
NEW
*EXEC NETLIB.TXT
SAVE "NETLIB.BBC"
NEW
*EXEC NETDEMO.TXT
SAVE "NETDEMO.BBC"
RUN
```

## Variables globales de estado (inicializadas por `PROC_net_init`)

* `NET_CODE%`: ultimo codigo HTTP (`200`, `404`...), FTP (`230`, `226`...) o SMTP (`250`, `235`, `354`...). Negativos: `-1` error TCP/EOF, `-2` redireccion a HTTPS/TLS no soportado, `-3` error de archivo MSX-DOS 2.
* `NET_MSG$`: ultima linea de estado o respuesta completa del servidor.
* `NET_BYTES%`: bytes transferidos en la ultima operacion.
* `NET_CLEN%`, `NET_CTYPE$`, `NET_LOC$`, `NET_CHUNK%`: metadatos HTTP de la ultima peticion.
* `NET_VERB%`: poner a `1` para imprimir en pantalla toda la conversacion de protocolo (`>>` / `<<`).

## API rapida

### HTTP/1.1 (texto plano, redirecciones `http://`, `Transfer-Encoding: chunked`, Basic Auth)
* `PROC_http_auth(user$, pass$)` — activa `Authorization: Basic` en Base64 (o limpia con `""`).
* `FN_http_head%(url$)` — peticion `HEAD` (rellena `NET_CODE%`, `NET_CLEN%`, `NET_CTYPE$`, `NET_LOC$`).
* `FN_http_get_str$(url$)` — `GET` con hasta 3 redirecciones `http://`; devuelve hasta 255 bytes de cuerpo.
* `FN_http_get_file%(url$, localfile$)` — descarga por streaming directo a disco MSX-DOS 2 (sin limite de RAM).
* `FN_http_post$(url$, ctype$, body$)` / `FN_http_post_file%(url$, ctype$, body$, localfile$)`.

### FTP RFC 959 (modo pasivo `PASV`, binario `TYPE I`, compatible con `NET_MAX_SOCK = 2`)
* `FN_ftp_open%(host$, port%, user$, pass$)` — conecta, autentica y fija `TYPE I`. Devuelve `230` si OK.
* `FN_ftp_cmd%(cmd$)` — envia cualquier comando (`PWD`, `CWD`, `MKD`, `DELE`, `SIZE`, `SYST`...).
* `FN_ftp_list%(path$, localfile$)` — listado por pantalla (`localfile$=""`) o guardado en disco.
* `FN_ftp_get%(remotefile$, localfile$)` — descarga binaria exacta (`EXT#` + `BGET#` sin bytes fantasma).
* `FN_ftp_put%(localfile$, remotefile$)` — subida binaria desde disco MSX-DOS 2.
* `PROC_ftp_close` — envia `QUIT` y cierra el canal de control.

### SMTP RFC 5321 (puerto 25 / 2525 / relay local + `AUTH LOGIN` Base64 opcional)
* `FN_smtp_open%(host$, port%, helo$, user$, pass$)` — conecta, envia `EHLO`/`HELO` y autentica si `user$ <> ""`.
* `FN_smtp_send%(from$, to$, subj$, body$)` — envia correo con *dot-stuffing* automatico (saltos de linea `CHR$(10)`).
* `FN_smtp_send_file%(from$, to$, subj$, localfile$)` — envia el contenido completo de un archivo de texto de disco.
* `PROC_smtp_close` — envia `QUIT` y cierra la conexion.

## Servidores locales de prueba en Python 3 (PC anfitrion)

* **HTTP (puerto 8080):** `python3 -m http.server 8080 --bind 0.0.0.0`
* **SMTP debug (puerto 2525, imprime los correos recibidos):** `python3 -m aiosmtpd -n -l 0.0.0.0:2525` *(o `pip install aiosmtpd`)*
* **FTP pasivo (puerto 2121):** `python3 -m pyftpdlib -i 0.0.0.0 -p 2121 -w` *(con `pip install pyftpdlib`)*
