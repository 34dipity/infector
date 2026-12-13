/*
 * The two checks of a command's guard that need C structures.
 * The guard learns of the command's end without reaping it, so the command's group ID stays reserved for the guard's last signal.
 * The guard also starts only when its standard input is the connected control socket that the campaign gave it.
 */
#include <errno.h>
#include <signal.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/types.h>
#include <sys/wait.h>

/*
 * Whether the child with this process ID ended, without reaping it.
 * Return 1 after the child exits, 0 while it runs, and a negative value with errno set on failure.
 */
int infector_leader_ended(pid_t leader)
{
    siginfo_t info;
    int status;
    memset(&info, 0, sizeof info);
    do {
        status = waitid(P_PID, (id_t)leader, &info, WEXITED | WNOHANG | WNOWAIT);
    } while (status == -1 && errno == EINTR);
    if (status == -1) {
        return -1;
    }
    return info.si_pid == leader;
}

/*
 * Whether the descriptor is an AF_UNIX stream socket.
 * The local type and family still identify a guard after the peer closes.
 * Starting a command also requires a request from a connected peer.
 */
int infector_control_socket(int descriptor)
{
    int type = 0;
    socklen_t type_length = sizeof type;
    struct sockaddr_storage own;
    socklen_t own_length = sizeof own;
    memset(&own, 0, sizeof own);
    if (getsockopt(descriptor, SOL_SOCKET, SO_TYPE, &type, &type_length) != 0 || type != SOCK_STREAM) {
        return 0;
    }
    if (getsockname(descriptor, (struct sockaddr *)&own, &own_length) != 0) {
        return 0;
    }
    return own.ss_family == AF_UNIX;
}
