// Adapter for dev/tools/recent_families.py. Use a built Emscripten module.
import {readFileSync, writeFileSync} from 'node:fs';
import {pathToFileURL} from 'node:url';

const [input, output, moduleFile] = process.argv.slice(2);
const {default: create} = await import(pathToFileURL(moduleFile));
const api = await create();
const results = JSON.parse(readFileSync(input, 'utf8')).map(({key, id, x, held, names}) => {
  const data = Float64Array.from(x);
  const fit = api['fit'+id](data, held, {});
  if (fit.kind === 'nomle') return {kind: fit.kind, reason: fit.reason, upper: fit.loglik_upper};
  const {estimates, certified, unique, fixed, logLik, model} = fit;
  if (fit.kind === 'limit') {
    return {kind: fit.kind, model, estimates, certified, logLik: fit.limit_loglik};
  }
  if (fit.status !== 'Ok') throw new Error(key+' '+fit.error);
  for (const [name, value] of Object.entries(held)) {
    if (estimates[name] !== value) throw new Error(key+' changed '+name);
  }
  const values = api['d'+id](data, names.map(name => estimates[name]), true, true);
  return {kind: 'estimate', estimates, fixed, certified, unique, logLik,
          density_sum: values.reduce((a, b) => a+b, 0)};
});
writeFileSync(output, JSON.stringify(results));
