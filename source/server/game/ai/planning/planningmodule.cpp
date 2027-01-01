#include "planningmodule.h"
#include "planninglocal.h"

BotPlanningModule::BotPlanningModule( Bot *bot_ )
	: bot( bot_ )
	, planner( bot_, this )
	, grabItemGoal( this )
	, roamGoal( this )
	, runToNavEntityAction( this )
	, pickupNavEntityAction( this )
	, waitForNavEntityAction( this )
	, fleeToSpotAction( this )
	, itemsSelector( bot_ )
	, roamingManager( bot_ ) {}

void BotPlanningModule::RegisterBuiltinGoalsAndActions() {
	RegisterBuiltinGoal( grabItemGoal );
	RegisterBuiltinGoal( roamGoal );

	RegisterBuiltinAction( runToNavEntityAction );
	RegisterBuiltinAction( pickupNavEntityAction );
	RegisterBuiltinAction( waitForNavEntityAction );
}

bool BotPlanningModule::IsPerformingPursuit() const {
	// TODO: Check whether it's the current action
	return false;
}