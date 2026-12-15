/*
 * The first interrupting signal that reaches the process, noted in the signal handler itself.
 * GHC's runtime runs a Haskell handler in a thread of its own once a capability is free.
 * A signal thus reaches the process some time before its Haskell handler runs.
 * The supervisor reads this note just before the process ends, so a signal whose Haskell handler hasn't run yet still ends the process.
 */
#include <errno.h>
#include <pthread.h>
#include <signal.h>
#include <stdatomic.h>

static atomic_int first_arrival = 0;
static struct sigaction runtime_action[NSIG];

/* Notes the signal unless a signal came before it, and then runs the runtime's handler. */
static void note_arrival(int signal, siginfo_t *info, void *context)
{
    int none = 0;
    atomic_compare_exchange_strong(&first_arrival, &none, signal);
    if (runtime_action[signal].sa_flags & SA_SIGINFO) {
        runtime_action[signal].sa_sigaction(signal, info, context);
    } else {
        runtime_action[signal].sa_handler(signal);
    }
}

/*
 * Puts the note in front of the handler that the runtime installed for the signal, and answers what sigaction answers, with errno set on its failure.
 * A signal without a handler of the runtime fails as sigaction fails, with errno set to EINVAL.
 */
int infector_note_arrivals(int signal)
{
    struct sigaction noting;
    if (signal <= 0 || signal >= NSIG) {
        errno = EINVAL;
        return -1;
    }
    if (sigaction(signal, NULL, &runtime_action[signal]) != 0) {
        return -1;
    }
    if (!(runtime_action[signal].sa_flags & SA_SIGINFO) && (runtime_action[signal].sa_handler == SIG_DFL || runtime_action[signal].sa_handler == SIG_IGN)) {
        errno = EINVAL;
        return -1;
    }
    noting = runtime_action[signal];
    noting.sa_flags |= SA_SIGINFO;
    noting.sa_sigaction = note_arrival;
    return sigaction(signal, &noting, NULL);
}

/* The number of the first signal that reached a noting handler, or 0 before any did. */
int infector_first_arrival(void)
{
    return atomic_load(&first_arrival);
}

/*
 * A process can exit before another thread receives a signal sent to the whole process.
 * Unblock and raise it on the calling thread before the runtime can switch threads.
 */
void infector_raise_default(int signo)
{
    struct sigaction action = { .sa_handler = SIG_DFL };
    sigset_t signals;
    if (sigemptyset(&action.sa_mask) == 0 && sigaction(signo, &action, NULL) == 0 &&
        sigemptyset(&signals) == 0 && sigaddset(&signals, signo) == 0 &&
        pthread_sigmask(SIG_UNBLOCK, &signals, NULL) == 0) {
        raise(signo);
    }
}
