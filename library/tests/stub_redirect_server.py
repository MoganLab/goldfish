"""Two loopback origins: one redirects, one counts forwarded requests."""
from http.server import BaseHTTPRequestHandler, HTTPServer
from threading import Thread


class Handler(BaseHTTPRequestHandler):
    def do_GET(self):
        if self.server is origin and self.path == '/count':
            self.send_response(200)
            self.end_headers()
            self.wfile.write(str(target.hits).encode())
        elif self.server is target:
            target.hits += 1
            self.send_response(200)
            self.end_headers()
        else:
            self.send_error(404)

    def do_POST(self):
        self.rfile.read(int(self.headers.get('Content-Length', 0)))
        if self.server is target:
            self.do_GET()
        elif self.path in ('/307', '/308'):
            self.send_response(int(self.path[1:]))
            self.send_header('Location', f'http://127.0.0.1:{target.server_port}/sink')
            self.end_headers()
        else:
            self.send_error(404)

    def log_message(self, *_):
        pass


with HTTPServer(('127.0.0.1', 0), Handler) as origin, HTTPServer(('127.0.0.1', 0), Handler) as target:
    target.hits = 0
    Thread(target=target.serve_forever, daemon=True).start()
    print(origin.server_port, flush=True)
    origin.serve_forever()
