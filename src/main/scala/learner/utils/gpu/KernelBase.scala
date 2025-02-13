package learner.utils.gpu

import com.aparapi.Kernel

abstract class KernelBase extends Kernel{
  this.setExplicit(true)
  //this.setExecutionMode(Kernel.EXECUTION_MODE.JTP)
  //this.setAutoCleanUpArrays(true)
}
