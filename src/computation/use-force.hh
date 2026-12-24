#ifndef COMPUTATION_USE_FORCE_HH
#define COMPUTATION_USE_FORCE_HH

// Both demands obtain a value. Only USE makes changes to that value invalidate the step.
enum class use_force_mode : unsigned char {use, force};

#endif
