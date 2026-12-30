
#include "test.h"

void CTwo__tick(const termina__event_t * const termina__ev,
                void * const termina__this,
                const TimeVal termina__ignored__now) {
    
    (void)termina__ev;
    (void)termina__ignored__now;

    CTwo * self = (CTwo *)termina__this;

    self->count = (uint32_t)(self->count + 1U) % 1000U;

    return;

}

void termina__task_entry__CTwo(void * const arg) {
    
    CTwo * self = (CTwo *)arg;

    termina__error_code_t status = termina__error__none;

    termina__event_t event;

    TimeVal tick__msg_data;

    for (;;) {
        
        termina__msg_queue__recv(self->_task_msg_queue_id, &event, &status);

        if (status != termina__error__none) {
            termina__except__msg_queue_recv_error(self->_task_msg_queue_id,
                                                  status);
        }

        switch (event.port_id) {
            
            case CTwo__first:

                termina__msg_queue__recv(self->first, (void *)&tick__msg_data,
                                         &status);

                if (status != termina__error__none) {
                    termina__except__msg_queue_recv_error(self->first, status);
                }

                CTwo__tick(&event, self, tick__msg_data);

                break;

            case CTwo__second:

                termina__msg_queue__recv(self->second, (void *)&tick__msg_data,
                                         &status);

                if (status != termina__error__none) {
                    termina__except__msg_queue_recv_error(self->second, status);
                }

                CTwo__tick(&event, self, tick__msg_data);

                break;

            default:

                termina__except__runtime_failure(0U,
                                                 termina__runtime_operation__task_dispatch,
                                                 termina__error__invalid_id);

                break;

        }

    }

    return;

}

PeriodicTimer fast;

PeriodicTimer slow;

CTwo two;
