// hunt.unit is linked into browser bundles (fur's core depends on it; its test bodies are
// stripped there). The browser never runs a test, so the CPU-wait probe is simply 0.
//Provides: hunt_runnable_ns const
function hunt_runnable_ns(_unit) { return 0; }

//Provides: hunt_now_ns const
function hunt_now_ns(_unit) { return 0; }

//Provides: hunt_cpu_ns const
function hunt_cpu_ns(_unit) { return 0; }

//Provides: hunt_isatty_stdout const
function hunt_isatty_stdout(_unit) { return 0; }

//Provides: hunt_setenv const
function hunt_setenv(_k, _v) { return 0; }

//Provides: hunt_lock_open const
function hunt_lock_open(_path) { return -1; }

//Provides: hunt_lock_close const
function hunt_lock_close(_fd) { return 0; }

//Provides: hunt_lock const
function hunt_lock(_fd, _kind, _len) { return 0; }
