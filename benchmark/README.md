
`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.ParserBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10  101.395 ± 0.204  us/op
ParserBenchmark.ceesveeVector  avgt   10   71.564 ± 0.234  us/op
ParserBenchmark.scalaCsv       avgt   10  804.633 ± 2.043  us/op
ParserBenchmark.univocity      avgt   10  201.648 ± 0.475  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                      Mode  Cnt    Score   Error  Units
ParserBenchmark.ceesvee        avgt   10   95.476 ± 0.339  us/op
ParserBenchmark.ceesveeVector  avgt   10  502.357 ± 3.020  us/op
ParserBenchmark.scalaCsv       avgt   10  690.650 ± 1.468  us/op
ParserBenchmark.univocity      avgt   10  198.360 ± 0.467  us/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.DecoderBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                   Mode  Cnt  Score    Error  Units
DecoderBenchmark.ceesvee    avgt   10  0.049 ±  0.001  us/op
DecoderBenchmark.univocity  avgt   10  0.006 ±  0.001  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                   Mode  Cnt  Score    Error  Units
DecoderBenchmark.ceesvee    avgt   10  0.031 ±  0.001  us/op
DecoderBenchmark.univocity  avgt   10  0.006 ±  0.001  us/op
```

`benchmark/Jmh/run -i 10 -wi 5 -f 1 -t 2 ceesvee.benchmark.WriterBenchmark`

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1
Benchmark                                          Mode  Cnt    Score    Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  138.902 ±  0.594  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10   85.297 ±  0.225  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10   45.930 ±  0.068  us/op
```

```
# JMH version: 1.37
# VM version: JDK 25.0.5.1, OpenJDK 64-Bit Server VM, 25.0.5.1+2-jvmci-25.6-b29
Benchmark                                          Mode  Cnt    Score    Error  Units
WriterBenchmark.ceesveeEncodeWithHeader            avgt   10  119.112 ±  0.290  us/op
WriterBenchmark.ceesveeFieldsToLine                avgt   10   79.826 ±  0.227  us/op
WriterBenchmark.ceesveeFieldsToLineWithoutQuoting  avgt   10   58.149 ±  0.131  us/op
```
