#include <stdio.h>
#include <signal.h>
#include "Rts.h"

extern void installHandlerForSigUSR1(void);

static bool writeEventLog(void *events STG_UNUSED, size_t size STG_UNUSED)
{
    return true;
}

/* hs_exit calls this after it frees the capabilities. If the low-level
 * handler of the RTS is still installed here, it must not use them.
 */
static void stopEventLogWriter(void)
{
    struct sigaction sa;
    sigaction(SIGUSR1, NULL, &sa);
    if (sa.sa_handler != SIG_DFL) {
        raise(SIGUSR1);
    }
    printf("%s\n", sa.sa_handler == SIG_DFL ? "reset" : "not reset");
}

static const EventLogWriter writer = {
    .initEventLogWriter = NULL,
    .writeEventLog = writeEventLog,
    .flushEventLog = NULL,
    .stopEventLogWriter = stopEventLogWriter,
};

int main(int argc, char *argv[])
{
    RtsConfig conf = defaultRtsConfig;
    conf.rts_opts_enabled = RtsOptsAll;
    conf.rts_opts = "-l";
    conf.eventlog_writer = &writer;
    hs_init_ghc(&argc, &argv, conf);
    installHandlerForSigUSR1();
    hs_exit();
    return 0;
}
