import TypeScript.ShimElab

open Lean TypeScript

typescript section

import * as React from "react";

export interface ComponentProps<A> {
  x: number;
  el?: A;
}

export default function Component(props: ComponentProps<React.HTMLElement>) {
  let x: number | null = 0;
  const y = {[x]: "sorry"};
  const emailRegex = /^[^\s@]+@[^\s@]+\.[^\s@]+$/;
  x = y?.x.z ?.();
  () => 0;
  f: number => f + 1;
  (function a() { a + 1; })();
  return <>{x}</>;
}

end

#print_ts_shim
