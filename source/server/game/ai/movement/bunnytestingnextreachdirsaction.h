#ifndef WSW_070ae985_cb80_4626_bc36_42ebcb6f2716_H
#define WSW_070ae985_cb80_4626_bc36_42ebcb6f2716_H

#include "bunnytestingmultipledirsaction.h"

class BunnyTestingNextReachDirsAction final : public BunnyTestingSavedLookDirsAction {
	static constexpr const char *NAME = "BunnyTestingNextReachDirsAction";

	void saveSuggestedLookDirs( PredictionContext *context ) override;
public:
	explicit BunnyTestingNextReachDirsAction( MovementSubsystem *subsystem )
		: BunnyTestingSavedLookDirsAction( subsystem, NAME, COLOR_RGB( 0, 192, 0 ) ) {}
};

#endif
