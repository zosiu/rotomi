// Long calculations (draw_chain with many actions can take a minute) run in worker threads and as jobs:
// the call waits a while, and if the answer is not ready it returns a job id to poll with chain_job.
// The finished answer is also written to a file.

const fs = require("fs");
const os = require("os");
const path = require("path");
const { Worker } = require("worker_threads");

// Workers are kept for the next request (loading the Elm code takes a moment); at most `max` run at once, the rest wait.
// A worker's JS heap is capped (default 4 GB, ROTOMI_CHAIN_HEAP_MB): big plans keep millions of states.
function createPool({ file = path.join(__dirname, "chain-worker.js"), max = 3, heapMb = Number(process.env.ROTOMI_CHAIN_HEAP_MB) || 4096 } = {}) {
  const idle = [];
  const queue = [];
  let live = 0;
  let nextId = 1;

  function spawn() {
    const worker = new Worker(file, { resourceLimits: { maxOldGenerationSizeMb: heapMb } });
    live += 1;
    worker.unref();
    worker.on("exit", () => {
      live -= 1;
      const at = idle.indexOf(worker);
      if (at !== -1) idle.splice(at, 1);
      pump();
    });
    return worker;
  }

  function assign(task, worker) {
    const id = nextId++;
    task.worker = worker;
    const done = () => {
      worker.off("message", onMessage);
      worker.off("error", onError);
      task.worker = null;
    };
    const onMessage = (m) => {
      if (m.id !== id) return;
      done();
      idle.push(worker);
      if (m.ok) task.resolve(m.result);
      else task.reject(new Error(m.error));
      pump();
    };
    const onError = (e) => {
      done();
      worker.terminate();
      if (e && e.code === "ERR_WORKER_OUT_OF_MEMORY") {
        task.reject(new Error(`The calculation ran out of memory (heap limit ${heapMb} MB): too many states. Do not retry the same request or raise the limit: split it. One call per question (the order; the playbook after a reveal; a hand reset such as Judge or Stamp in its own call, with the core of the turn fixed as facts), fewer actions (a choose_order of 6 actions is 36 steps, a hand reset with a 4-card draw multiplies that), fewer tracked card names, cases for the unknowns.`));
      } else task.reject(e);
    };
    worker.on("message", onMessage);
    worker.on("error", onError);
    worker.postMessage({ id, kind: task.kind, request: task.request });
  }

  function pump() {
    while (queue.length > 0 && (idle.length > 0 || live < max)) {
      assign(queue.shift(), idle.pop() || spawn());
    }
  }

  // { promise, cancel }
  function run(kind, request) {
    const task = { kind, request, worker: null };
    task.promise = new Promise((resolve, reject) => {
      task.resolve = resolve;
      task.reject = reject;
    });
    queue.push(task);
    pump();
    const cancel = () => {
      const queued = queue.indexOf(task);
      if (queued !== -1) queue.splice(queued, 1);
      else if (task.worker) task.worker.terminate();
      task.reject(new Error("cancelled"));
    };
    return { promise: task.promise, cancel };
  }

  return { run };
}

const sleep = (ms) => new Promise((resolve) => setTimeout(resolve, ms).unref());

function createJobs({ dir = path.join(process.env.ROTOMI_OUT_DIR || path.join(__dirname, "out"), "chain-jobs"), keep = 50, onFinish = () => {} } = {}) {
  const jobs = new Map();
  let counter = 0;

  // compute(run): an async function; `run(pool, kind, request)`-style asks go through job.ask so that cancel can stop them.
  function start(label, compute) {
    const job = { id: `job-${Date.now().toString(36)}-${++counter}`, label, status: "running", startedAt: Date.now(), tasks: new Set(), cancelled: false };
    job.ask = (pool, kind, request) => {
      const task = pool.run(kind, request);
      job.tasks.add(task);
      return task.promise.finally(() => job.tasks.delete(task));
    };
    job.done = (async () => {
      try {
        job.result = await compute(job);
        job.status = "done";
        try {
          fs.mkdirSync(dir, { recursive: true });
          job.file = path.join(dir, `${job.id}.json`);
          fs.writeFileSync(job.file, JSON.stringify(job.result, null, 2));
        } catch {
          job.file = undefined;
        }
      } catch (e) {
        job.status = job.cancelled ? "cancelled" : "error";
        job.error = e.message;
      } finally {
        job.finishedAt = Date.now();
        try {
          onFinish(job);
        } catch {}
      }
    })();
    jobs.set(job.id, job);
    while (jobs.size > keep) jobs.delete(jobs.keys().next().value);
    return job;
  }

  // Resolves when the job is no longer running or `ms` has passed.
  async function wait(job, ms) {
    if (job.status !== "running" || ms <= 0) return;
    await Promise.race([job.done, sleep(ms)]);
  }

  function cancel(job) {
    if (job.status !== "running") return false;
    job.cancelled = true;
    for (const task of [...job.tasks]) task.cancel();
    return true;
  }

  const get = (id) => jobs.get(id);
  const summary = (job) => ({ job: job.id, label: job.label, status: job.status, seconds: Math.round(((job.finishedAt || Date.now()) - job.startedAt) / 100) / 10, ...(job.file ? { file: job.file } : {}), ...(job.error ? { error: job.error } : {}) });

  // A finished answer survives a server restart in its file; a job that was still running then is lost.
  const finished = (id) => {
    if (!/^job-[a-z0-9]+-\d+$/.test(id)) return undefined;
    try {
      return JSON.parse(fs.readFileSync(path.join(dir, `${id}.json`), "utf8"));
    } catch {
      return undefined;
    }
  };

  return { start, wait, cancel, get, summary, finished };
}

module.exports = { createPool, createJobs };
