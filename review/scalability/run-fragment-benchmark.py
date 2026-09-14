"""Run the dense cohort stages, then kill/resume a second beta-binomial run.
Usage: python3 run-fragment-benchmark.py DATA_DIRECTORY LOG_DIRECTORY
Uses the caller's R_LIBS. Run where macOS resource counters are accessible.
"""
import os,pathlib,signal,subprocess,sys,time
data=pathlib.Path(sys.argv[1]).resolve();logs=pathlib.Path(sys.argv[2]).resolve()
logs.mkdir(parents=True,exist_ok=True)
script=pathlib.Path(__file__).with_name('benchmark-fragment-cohort.R').resolve()
def run(name,stage,overrides=None,interrupt=False):
    marker=data/f'{name}.done'
    if marker.exists():return
    env=os.environ.copy();env.pop('GENERATE_LIMIT',None)
    if overrides:env.update(overrides)
    ready=data/'interrupt-ready.txt'
    if interrupt:ready.unlink(missing_ok=True)
    (logs/'stage.txt').write_text(name+'\n')
    print('Starting',name,flush=True)
    with (logs/f'{name}.log').open('w') as log:
        p=subprocess.Popen(['/usr/bin/time','-l','Rscript',str(script),str(data),stage,'400'],env=env,stdout=log,stderr=subprocess.STDOUT)
        killed=False
        while p.poll() is None:
            if interrupt and not killed and ready.exists():
                pid=int(ready.read_text().strip())
                parent=int(subprocess.check_output(['ps','-p',str(pid),'-o','ppid='],text=True).strip())
                if parent!=p.pid:raise RuntimeError('Refusing to kill a process outside the launched benchmark')
                os.kill(pid,signal.SIGKILL);killed=True
            time.sleep(.5)
        if interrupt:
            if not killed or p.returncode==0:raise RuntimeError('Crash test did not reach its committed checkpoint')
        elif p.returncode:
            raise RuntimeError(f'{name} exited {p.returncode}; inspect {logs/name}.log')
    marker.write_text('completed\n');print(name,'complete',flush=True)
if not (data/'generate.done').exists():
    # Independent generator processes, distinct sample ownership and scratch.
    processes=[]
    for worker in range(1,4):
        env=os.environ.copy();env.pop('GENERATE_LIMIT',None)
        env.update(GENERATE_WORKER=str(worker),GENERATE_WORKERS='3')
        log=(logs/f'generate-{worker}.log').open('w')
        p=subprocess.Popen(['/usr/bin/time','-l','Rscript',str(script),str(data),'generate','400'],env=env,stdout=log,stderr=subprocess.STDOUT)
        processes.append((p,log))
    (logs/'stage.txt').write_text('generate: three independent writers\n')
    for p,log in processes:
        code=p.wait();log.close()
        if code:raise RuntimeError(f'Generator worker exited {code}')
    # All files now have markers; rebuild the complete aggregate manifest once.
    run('generate','generate')
for stage in ['import','positions','windows','beta','validate']:run(stage,stage)
run('beta-interrupted','beta',{'BETA_OUTPUT':'beta_restart','INTERRUPT_AFTER_BATCHES':'3'},interrupt=True)
run('beta-resumed','beta',{'BETA_OUTPUT':'beta_restart','ENGINE_MEMORY':'512MB'})
(logs/'stage.txt').write_text('complete; recovery comparison pending\n')
