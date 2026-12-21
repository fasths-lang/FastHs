# Explicit effects

An effect signature records which operations an action may use. In [PrintFile](../examples/effects/PrintFile.hs), reading the file and writing to the console require distinct capabilities. Try removing the file permission while keeping the read. Check the compiler's diagnostic before running a modified program.

~~~sh
bin/fhs -O2 examples/effects/PrintFile.hs -o build/print-file
~~~

## Composing rows

`Effect [FileSystem, Console] a` admits both effects. A wrapper of type `Effect e a -> Effect [Console, e] a` adds console access to the caller's row. In a conditional the declared row must account for actions reachable through either branch. Narrow the interface by moving the action that needs the extra capability into its caller.

The [language reference](LANGUAGE.md#explicit-effects) covers type synonyms, signatures, instance restrictions and interaction with `IO`. Row checking happens before specialization. Rows are erased and impose no runtime authorization boundary. Foreign calls, untyped inputs, runtime failures, blocking and resource limits require separate review. See [the application profile](../qa/profile/README.md) for restrictions on critical entry points.
