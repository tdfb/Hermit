# A stand-in model server for the Windows test: answers on 127.0.0.1:11434 and
# writes what it was sent to the file named on the command line.
import json, sys
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


class Model(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def reply(self, kind, body):
        self.send_response(200 if body else 404)
        self.send_header('Content-Type', kind)
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        with open(sys.argv[1], 'a', encoding='utf-8') as log:
            log.write('GET ' + self.path + '\n')
        models = {'data': [{'id': 'test-model:latest'}]}
        self.reply('application/json', json.dumps(models).encode() if self.path == '/v1/models' else b'')

    def do_POST(self):
        sent = self.rfile.read(int(self.headers['Content-Length'])).decode()
        with open(sys.argv[1], 'a', encoding='utf-8') as log:
            log.write(sent + '\n')
        chunk = {'choices': [{'index': 0, 'delta': {'content': '**Hello** from the stand-in: `ok` — ✓'}}]}
        self.reply('text/event-stream', ('data: ' + json.dumps(chunk) + '\n\ndata: [DONE]\n\n').encode())


ThreadingHTTPServer(('127.0.0.1', 11434), Model).serve_forever()
