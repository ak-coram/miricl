export let current = 40;
export let compute = n => current + n;

export function change(n) {
  current = n;
  compute = value => current * value;
}
