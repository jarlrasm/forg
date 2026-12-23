import { pathToFileURL } from 'node:url';

const { Geometry, ForgError } = await import(pathToFileURL(process.argv[2]).href);
const g = await Geometry.load();
const shown = (value) => JSON.stringify(value, (_, v) => (typeof v === 'bigint' ? `${v}n` : v));
const line = (name, value) => console.log(`${name}: ${shown(value)}`);

line('area of a square', g.area({ tag: 'Square', value: 3 }));
line('area of a circle', g.area({ tag: 'Circle', value: { x: 2, y: 1.5 } }));
line('describe', g.describe('a square', 4n));
line('sizes', [...g.sizes([1, 20, 3])]);
line('parse', g.parse('42'));
try {
  g.parse('many');
} catch (e) {
  line('parse failed', { known: e instanceof ForgError, error: e.error });
}
line('find', g.find(['a', 'b', 'c'], 'c'));
line('find nothing', g.find(new Set(['a']), 'z'));
line('report', await g.report('hello'));
line('measure', await g.measure(2.5));
line('twice', await Promise.all([g.measure(1), g.measure(2)]));
