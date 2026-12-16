from pathlib import Path
import tarfile,sys
count=0
mismatch=[]
with tarfile.open(sys.argv[1]) as archive:
    for member in archive:
        if member.isfile():
            target=Path(sys.argv[2])/member.name
            count+=1
            if not target.is_file() or target.read_bytes()!=archive.extractfile(member).read():
                mismatch.append(member.name)
print(count,len(mismatch),mismatch[:3])
if mismatch:sys.exit(1)
