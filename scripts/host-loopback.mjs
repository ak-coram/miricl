// Local terminal transport. Only the external Node launcher imports node:net.
import net from 'node:net';
import {Loopback} from './loopback.mjs';

export function checkPorts(editorPorts, active = [], automatic = 0) {
  if (!Number.isInteger(automatic) || automatic < 0 || automatic > 8)
    throw new RangeError('The automatic listener count must be an integer from 0 to 8.');
  if (!Array.isArray(editorPorts) || editorPorts.length + automatic > 8)
    throw new RangeError('At most eight editor listeners are allowed.');
  const ports = [...active, ...editorPorts];
  for (const port of ports)
    if (!Number.isInteger(port) || port < 1 || port > 65535)
      throw new RangeError('Ports must be integers from 1 to 65535.');
  if (new Set(ports).size !== ports.length) throw new Error('Enabled listeners need distinct ports.');
}

export class HostLoopback {
  constructor(interpreter, ports, automatic = 0) {
    checkPorts(ports, [], automatic);
    this.ports = new Set(ports);
    this.automatic = automatic;
    this.resources = new Map();
    this.service = new Loopback(interpreter, this);
    if (!this.service.entry) throw new Error('Editor ports require asynchronous loopback support.');
  }
  listen(handle, port) {
    if (port === 0) {
      // Pending binds reserve slots too. Closing a listener releases its
      // slot even when accepted connections are still alive.
      let available = this.automatic;
      for (const resource of this.resources.values()) if (resource.automatic) available--;
      if (!available) return -6;
    } else if (!this.ports.has(port)) return -4;
    const server = net.createServer({allowHalfOpen: true, highWaterMark: 16384},
      socket => this.accept(handle, socket));
    server.on('error', error => this.service.error(handle,
      error.code === 'EACCES' || error.code === 'EPERM' ? -4 : -5));
    server.listen(port, '127.0.0.1', () => {
      // Guest cancellation may precede the asynchronous bind completion.
      if (this.resources.has(handle)) this.service.bound(handle, server.address().port);
      else server.close();
    });
    this.resources.set(handle, {server, automatic: port === 0});
  }
  accept(listener, socket) {
    const handle = this.service.accept(listener);
    if (handle < 0) {socket.destroy(); return;}
    const resource = {socket, room: 16384};
    this.resources.set(handle, resource);
    socket.on('error', () => this.service.error(handle));
    socket.on('end', () => this.service.eof(handle));
    socket.on('readable', () => this.credit(handle, 0));
    socket.on('close', () => {
      if (!socket.readableEnded) this.service.error(handle);
    });
  }
  credit(handle, count) {
    const resource = this.resources.get(handle);
    if (!resource) return;
    const {socket} = resource;
    resource.room += count;
    if (!resource.room) return;
    // read(0) requests 'end' after the last buffered octet.
    const bytes = socket.read(Math.min(resource.room, socket.readableLength));
    if (bytes) {
      resource.room -= bytes.length;
      if (!this.service.data(handle, bytes)) socket.destroy();
    }
  }
  write(handle, bytes) {
    const {socket} = this.resources.get(handle);
    if (socket.destroyed) return -5;
    socket.write(bytes, error => {
      if (error) this.service.error(handle);
      else this.service.drain(handle);
    });
  }
  close(handle) {
    if (handle === undefined) {this.service.close(); return;}
    const {socket, server} = this.resources.get(handle);
    this.resources.delete(handle);
    if (server) server.close();
    // Normal guest close has already waited for the pending write. Abort
    // and timeout paths release it immediately, even for a stalled peer.
    else socket.destroy();
  }
  async wait() {
    // EOF can follow a script that starts a server. Keep driving it until
    // the guest releases all listeners and clients or explicitly quits.
    while (this.service.handles.size)
      await new Promise(resolve => {this.service.idle = resolve;});
  }
}
