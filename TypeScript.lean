import TypeScript.ShimElab

/-
TypeScript Main Module
-/

/-!
# TypeScript for Lean4

This module provides TypeScript/TSX language embedding for Lean4,
allowing you to write TypeScript code directly within Lean files
with full type checking and IDE support.

## Usage

```lean
import TypeScript

-- Define a TypeScript function
typescript section
  function greet(name: string): string {
    return `Hello, ${name}!`;
  }
end

-- Define a React component with TSX
typescript section
  interface CounterProps {
    initialCount?: number;
  }
  
  function Counter({ initialCount = 0 }: CounterProps) {
    const [count, setCount] = useState<number>(initialCount);
    
    return (
      <div>
        <p>Count: {count}</p>
        <button onClick={() => setCount(count + 1)}>
          Increment
        </button>
      </div>
    );
  }
end
```

The TypeScript code is validated by the TypeScript language server
and can be extracted for compilation or bundling.
-/
