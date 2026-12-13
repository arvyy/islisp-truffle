#!/bin/bash
# helper script to run islisp through compiled java modules instead of building native image
DIR=$(dirname "$0")
if [[ "$JAVA_DEBUG" == "true" ]]; then
    DEBUG_PARAM="-agentlib:jdwp=transport=dt_socket,server=y,suspend=n,address=1044 -DislispFullStacktraces=true"
else
    DEBUG_PARAM=""
fi
if [[ "$TRUFFLE_DEBUG" == "true" ]]; then
    #TRUFFLE_PARAMS="--experimental-options --engine.TraceCompilation=true --compiler.TracePerformanceWarnings=all --engine.CompilationFailureAction=Print"
    #TRUFFLE_PARAMS="--experimental-options --engine.TraceCompilation=true --compiler.TracePerformanceWarnings=all --engine.TraceNodeExpansion=truffleTier --engine.TraceInlining"
    TRUFFLE_PARAMS="--experimental-options --engine.TraceCompilation=true --compiler.TracePerformanceWarnings=all --engine.CompilationFailureAction=Print --engine.CompilationStatisticDetails"
else
    TRUFFLE_PARAMS=""
fi
java -ea ${DEBUG_PARAM} -p "$DIR/target/deps:$DIR/target/launcher-0.0.1-local.jar" -m com.github.arvyy.islisp.launcher/com.github.arvyy.islisp.launcher.Main ${TRUFFLE_PARAMS} "$@"
