'use strict';

// Un solo aggancio al rilascio del pannello, preservando il callback del Core.
const owners = new WeakMap();
module.exports = function onDispose(owner, cleanup) {
    if (!owner) return;
    let state = owners.get(owner);
    if (!state) {
        state = { disposed: false, callbacks: new Set() };
        owners.set(owner, state);
        const previous = owner.onDisposed;
        owner.onDisposed = function(...args) {
            if (state.disposed) return;
            state.disposed = true;
            try {
                for (const callback of state.callbacks) callback();
            } finally {
                state.callbacks.clear();
                if (typeof previous === 'function') previous.apply(this, args);
            }
        };
    }
    if (state.disposed) cleanup();
    else state.callbacks.add(cleanup);
};
