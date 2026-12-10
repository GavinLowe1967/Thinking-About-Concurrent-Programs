ROOT = ../tacp

DIR = $(ROOT)/trapezium

LOCK_SRC_DIR = ../09.Locks

EXERCISES =  $(DIR)/Pi.class $(DIR)/ArrayMax.class $(DIR)/Matrix.class $(DIR)/Queens.class

all:   $(DIR)/TrapeziumTest.class $(DIR)/TrapeziumExperiment.class $(EXERCISES)

clean:
	rm $(DIR)/*.class; fsc -shutdown

FSC = fsc -deprecation -d .. -cp .:.. 

# FSCX = fsc  -deprecation -d .. -cp .:..
# :/home/gavin/Scala/Util

$(DIR)/Trapezium.class: $(DIR)/TrapeziumT.class

$(DIR)/TrapeziumBag.class $DIR)/BagOfTasks.class: $(DIR)/Trapezium.class

$(DIR)/TrapeziumBagObjects.class: $(DIR)/TrapeziumT.class $(DIR)/BagOfTasks.class $(DIR)/BagOfTasksLock.class

$(DIR)/BagOfTasksLock.class: $(LOCK_SRC_DIR)/BagOfTasksLock.scala
	cd $(LOCK_SRC_DIR); make trapezium

$(DIR)/TrapeziumTest.class $(DIR)/TrapeziumRun.class: $(DIR)/Trapezium.class $(DIR)/TrapeziumBag.class $(DIR)/TrapeziumBagObjects.class



$(DIR)/TrapeziumExperiment.class: $(DIR)/TrapeziumRun.class

bagOfTasks: $(DIR)/BagOfTasks.class

# $(DIR)/TrapeziumExperiment.class: TrapeziumExperiment.scala
# 	$(FSCX) $<
# $(DIR)/TrapeziumRun.class: TrapeziumRun.scala
# 	$(FSCX) $<
# TrapeziumExperiment.scala

$(DIR)/%.class:     %.scala
	$(FSC)  $<
