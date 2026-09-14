"""macOS sequential I/O probe. Only creates/removes its own exclusive file.
Usage: python3 benchmark-drive.py DIRECTORY [GiB=16]
F_NOCACHE avoids counting ordinary OS file-cache hits as disk bandwidth.
"""
import csv, fcntl, hashlib, os, pathlib, sys, time
root = pathlib.Path(sys.argv[1]); root.mkdir(parents=True, exist_ok=True)
size = int(sys.argv[2]) * 1024**3 if len(sys.argv)>2 else 16*1024**3
path = root/'sequential-probe.bin'
chunk = os.urandom(8*1024**2)
assert size % len(chunk) == 0
rows=[]
fd=os.open(path,os.O_CREAT|os.O_EXCL|os.O_WRONLY,0o600)
try:
    fcntl.fcntl(fd,48,1)
    start=time.monotonic()
    for i in range(size//len(chunk)):
        view=memoryview(chunk)
        while view: view=view[os.write(fd,view):]
    os.fsync(fd)
    seconds=time.monotonic()-start
    rows.append(dict(operation='write_fsync',bytes=size,seconds=seconds,MiB_s=size/2**20/seconds,nocache=True))
finally: os.close(fd)
expected=hashlib.sha256()
for i in range(size//len(chunk)): expected.update(chunk)
for rep in range(2):
    fd=os.open(path,os.O_RDONLY); fcntl.fcntl(fd,48,1)
    digest=hashlib.sha256(); start=time.monotonic(); count=0
    try:
        while True:
            data=os.read(fd,len(chunk))
            if not data: break
            count+=len(data); digest.update(data)
    finally: os.close(fd)
    seconds=time.monotonic()-start
    assert count==size and digest.digest()==expected.digest()
    rows.append(dict(operation=f'read_verify_{rep+1}',bytes=size,seconds=seconds,MiB_s=size/2**20/seconds,nocache=True))
with (root/'sequential-io.csv').open('w') as f:
    w=csv.DictWriter(f,fieldnames=rows[0],lineterminator='\n');w.writeheader();w.writerows(rows)
path.unlink()
print(rows,flush=True)
