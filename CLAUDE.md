# TypeScript Elaborator Implementation Strategy

## Key Insights from Alloy

### 1. Architecture Pattern: Shim-Based Language Embedding
Alloy uses a "shim" architecture where embedded C code is collected into a separate compilation unit that can be validated by external tools (clangd). This approach provides:
- Clean separation between host (Lean) and embedded (C) languages
- External validation via language servers
- Ability to generate both Lean definitions and target language code

### 2. Parser Infrastructure
Alloy leverages Lean4's powerful parser infrastructure:
- Custom syntax categories (`declare_syntax_cat`)
- Parser combinators for language-specific constructs
- TypedSyntax (`TSyntax`) for type-safe syntax manipulation
- Modular grammar definitions with clear separation of concerns

### 3. Elaboration Framework
Alloy implements a sophisticated elaboration system:
- Custom elaborators via attributes (`@[shim_elab]`)
- Recursive syntax traversal with macro expansion
- Integration with Lean's command elaboration infrastructure
- Support for generating both Lean definitions and target code

### 4. External Tool Integration
Alloy integrates with clangd for C language support:
- Language server protocol (LSP) integration
- Real-time diagnostics from external tools
- Document synchronization between Lean and external tools
- Configurable server parameters

## TypeScript Implementation Strategy

### Phase 1: Core Infrastructure

1. **Grammar Definition** (`TypeScript/Grammar.lean`)
   - Define syntax categories for TypeScript/TSX constructs
   - Implement parsers for TypeScript expressions, types, and statements
   - Support JSX/TSX syntax elements
   - Handle TypeScript-specific features (generics, interfaces, etc.)

2. **Syntax Utilities** (`TypeScript/Syntax.lean`)
   - Create TypedSyntax aliases for type safety
   - Define coercion instances for syntax conversions
   - Implement syntax helper functions

3. **Shim Infrastructure** (`TypeScript/Shim.lean`)
   - Create TypeScript shim data structure
   - Implement shim management (adding code, tracking positions)
   - Support source map generation for debugging

### Phase 2: Elaboration System

1. **Base Elaboration** (`TypeScript/ShimElab.lean`)
   - Implement core elaboration monad
   - Create elaboration attribute system
   - Handle syntax traversal and macro expansion
   - Support choice nodes and alternatives

2. **TypeScript Elaborators** (`TypeScript/Elab/*.lean`)
   - Implement elaborators for each TypeScript construct
   - Generate both Lean types and TypeScript code
   - Handle TypeScript-to-Lean type mapping
   - Support async/await patterns

3. **TSX Support** (`TypeScript/TSX/*.lean`)
   - Implement JSX/TSX element parsing
   - Support component props and children
   - Handle JSX expressions and fragments
   - Generate appropriate React/JSX code

### Phase 3: Language Server Integration

1. **TypeScript Language Server** (`TypeScript/Server/TSServer.lean`)
   - Integrate with TypeScript language server (tsserver)
   - Handle document synchronization
   - Fetch diagnostics and completions
   - Support hover information and go-to-definition

2. **Diagnostic Integration** (`TypeScript/Server/Diagnostics.lean`)
   - Map TypeScript diagnostics to Lean messages
   - Support real-time error reporting
   - Handle type checking results
   - Provide quick fixes when available

### Phase 4: Code Generation

1. **Type Translation** (`TypeScript/Translator.lean`)
   - Map TypeScript types to Lean types
   - Handle generic type parameters
   - Support union and intersection types
   - Generate type-safe Lean interfaces

2. **Runtime Bridge** (`TypeScript/Runtime.lean`)
   - Create FFI definitions for TypeScript interop
   - Support Promise/Task mapping
   - Handle JavaScript object representations
   - Implement marshalling for complex types

### Phase 5: Advanced Features

1. **Module System** (`TypeScript/Module.lean`)
   - Support ES modules and imports
   - Handle TypeScript module resolution
   - Generate appropriate Lean namespaces
   - Support re-exports and barrel files

2. **React Integration** (`TypeScript/React.lean`)
   - Special support for React components
   - Props validation and type generation
   - Hook support (useState, useEffect, etc.)
   - Component composition helpers

## Implementation Priorities

1. **Start with Core TypeScript**: Focus on basic TypeScript syntax before TSX
2. **Incremental Development**: Build features incrementally with tests
3. **External Validation**: Prioritize tsserver integration for correctness
4. **Type Safety**: Ensure strong typing between Lean and TypeScript
5. **Developer Experience**: Provide good error messages and diagnostics

## Technical Considerations

### Parser Design
- Use Lean's parser precedence system for operator handling
- Support TypeScript's complex grammar (especially type syntax)
- Handle ambiguities between TSX and TypeScript generics
- Implement proper whitespace and comment handling

### Elaboration Strategy
- Generate both Lean definitions and TypeScript code simultaneously
- Maintain source position information for accurate diagnostics
- Support incremental elaboration for interactive development
- Handle circular dependencies gracefully

### Type System Integration
- Map TypeScript's structural typing to Lean's nominal typing
- Handle TypeScript's `any` and `unknown` types using Lean's `Dynamic` type
- Support TypeScript's type inference in Lean contexts
- Generate runtime type checks when necessary

### Performance Optimization
- Cache elaboration results for unchanged code
- Minimize communication with tsserver
- Use batch operations for multiple diagnostics
- Implement lazy loading for large TypeScript files

## Example Usage Vision

```lean
import TypeScript

-- Define a React component in Lean using TSX syntax
tsx% component Counter where
  const [count, setCount] = useState<number>(0)
  
  return (
    <div>
      <p>Count: {count}</p>
      <button onClick={() => setCount(count + 1)}>
        Increment
      </button>
    </div>
  )

-- Use TypeScript types in Lean
typescript% type User := {
  id: number
  name: string
  email?: string
}

-- Define a function with TypeScript implementation
typescript% def fetchUser (id : number) : Promise<User> := {
  const response = await fetch(`/api/users/${id}`)
  return response.json()
}
```

## Next Steps

1. Create basic project structure with core modules
2. Implement minimal TypeScript grammar for expressions
3. Build simple elaboration for basic types
4. Integrate with tsserver for validation
5. Iterate and expand functionality
