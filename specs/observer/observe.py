import hashlib,json,os,pathlib,re,subprocess,sys,tomllib,uuid
from threading import Thread

root=pathlib.Path.cwd()
args=sys.argv[1:]
generation=os.environ['SAPI_TEST_GENERATION']
original=sys.stdin.buffer.read()
marked=original
role=cid=None
def digest(b): return hashlib.sha256(b).hexdigest()
def write_record(obj):
    dest=pathlib.Path(os.environ['SAPI_OBSERVER_LOG']) / (str(uuid.uuid4())+'.json')
    dest.write_text(json.dumps(obj),encoding='utf-8')
try:
    profiles=tomllib.loads((root/'connect.toml').read_text(encoding='utf-8-sig'))['profiles']
    model=args[args.index('-m')+1]
    effort,=[json.loads(v.split('=',1)[1]) for v in args if v.startswith('model_reasoning_effort=')]
    role,=[k for k,p in profiles.items() if p.get('model')==model and p.get('effort')==effort]
    packet=json.loads(original.rsplit(b'\n',1)[-1])
    request=packet['request'] if role=='judge' else packet['packet']['request']
    calls=json.loads((root/'state.json').read_bytes())['calls']
    eligible=[c for c in calls if c['state']=='running' and c['request']==request and c['worker']==('code' if role=='judge' else role)]
    call,=eligible; cid=call['call_id']
    if not re.fullmatch(r'[A-Za-z0-9._~-]+',cid) or cid in ('.','..') or not generation.isdigit():raise ValueError('invalid evidence path')
    marker=f'[sapi-live {generation} {cid} {role}]\n'.encode()
    marked=marker+original
except Exception as ex:
    write_record({'case':os.environ.get('SAPI_TEST_CASE'),'correlation':'unattributed','error':type(ex).__name__});cid=None
# Child stderr is inherited without processing; all stdout bytes are copied as received.
with subprocess.Popen([os.environ['SAPI_REAL_CODEX'],*args],stdin=subprocess.PIPE,stdout=subprocess.PIPE,stderr=sys.stderr.buffer) as child:
    def write_packet():
        try:child.stdin.write(marked);child.stdin.flush()
        except BrokenPipeError:pass
        finally:child.stdin.close()
    writer=Thread(target=write_packet);writer.start()
    for line in child.stdout:
        if cid:
            try:data=json.loads(line)
            except (ValueError,UnicodeDecodeError):data={}
            if data.get('type')=='thread.started':
                sid=str(uuid.UUID(data['thread_id']))
                base=root/'.sapi-live'/generation/cid
                base.mkdir(parents=True,exist_ok=True)
                dest=base/(role+'.thread')
                temp=base/(role+'-'+str(uuid.uuid4())+'.tmp')
                temp.write_text(sid,encoding='ascii');temp.replace(dest)
                write_record({'case':os.environ.get('SAPI_TEST_CASE'),'generation':generation,'call':cid,'role':role,'thread':sid,'packetSha256':digest(original),'markedSha256':digest(marked),'cwd':str(root),'model':model,'effort':effort})
        sys.stdout.buffer.write(line);sys.stdout.buffer.flush()
    writer.join();sys.exit(child.wait())

