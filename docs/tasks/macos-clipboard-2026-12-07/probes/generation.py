import subprocess,uuid
from pathlib import Path
exe=str(Path(__file__).resolve().with_name('generation'))
for mode in ('live','dead','replacement'):
 name='org.glance.probe.'+str(uuid.uuid4())
 p=subprocess.Popen([exe,name,'publish'],stdout=subprocess.PIPE,text=True)
 try:
  ok,generation=p.stdout.readline().strip().split(); print(mode,ok,generation)
  def call(*args):
   r=subprocess.run([exe,name,*args],text=True,capture_output=True,check=True);print(r.stdout.strip());return r.stdout
  call('read')
  if mode=='dead':p.kill();p.wait()
  if mode=='replacement':call('replace')
  call('write',generation)
  call('read')
 finally:
  if p.poll() is None:p.kill();p.wait()
  subprocess.run([exe,name,'release'],check=True)
