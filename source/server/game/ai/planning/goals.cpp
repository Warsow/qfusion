#include "planninglocal.h"
#include "goals.h"
#include "../bot.h"

BotGoal::BotGoal( BotPlanningModule *module_, const char *name_, int debugColor_, unsigned updatePeriod_ )
	: AiGoal( module_->bot, name_, updatePeriod_ ), module( module_ ) {
	this->debugColor = debugColor_;
}

inline const std::optional<SelectedNavEntity> &BotGoal::getSelectedNavEntity() const {
	return Self()->GetSelectedNavEntity();
}

inline const BotWeightConfig &BotGoal::WeightConfig() const {
	return Self()->WeightConfig();
}

inline PlannerNode *BotGoal::ApplyExtraActions( PlannerNode *firstTransition, const WorldState &worldState ) {
	// TODO: Unused for now
	return firstTransition;
}

void GrabItemGoal::UpdateWeight( const WorldState &currWorldState ) {
	this->weight = 0.0f;

	const std::optional<SelectedNavEntity> &maybeSelectedNavEntity = getSelectedNavEntity();
	if( !maybeSelectedNavEntity ) {
		return;
	}

	const auto &configGroup = WeightConfig().nativeGoals.grabItem;
	this->weight = configGroup.baseWeight + configGroup.selectedGoalWeightScale * maybeSelectedNavEntity->pickupGoalWeight;
}

bool GrabItemGoal::IsSatisfiedBy( const WorldState &worldState ) const {
	return isSpecifiedAndTrue( worldState.getBool( WorldState::HasPickedGoalItem ) );
}

#define TRY_APPLY_ACTION( action )                                                           \
	do {                                                                                     \
		if( PlannerNode *currTransition = ( action )->TryApply( worldState ) ) {             \
            currTransition->worldStateHash = currTransition->worldState.computeHash();       \
			currTransition->nextTransition = firstTransition;                                \
			firstTransition = currTransition;                                                \
		}                                                                                    \
	} while( 0 )

PlannerNode *GrabItemGoal::GetWorldStateTransitions( const WorldState &worldState ) {
	PlannerNode *firstTransition = nullptr;

	TRY_APPLY_ACTION( &module->runToNavEntityAction );
	TRY_APPLY_ACTION( &module->pickupNavEntityAction );
	TRY_APPLY_ACTION( &module->waitForNavEntityAction );

	return ApplyExtraActions( firstTransition, worldState );
}

void RoamGoal::UpdateWeight( const WorldState &currWorldState ) {
	this->weight = 0.0f;

	// This goal is a fallback goal. Set the lowest feasible weight if it should be positive.
	if( Self()->ShouldUseRoamSpotAsNavTarget() ) {
		this->weight = 1e-6f;
	}
}

bool RoamGoal::IsSatisfiedBy( const WorldState &worldState ) const {
	if( const auto maybeBotOrigin = worldState.getVec3( WorldState::BotOrigin ) ) {
		return Vec3( *maybeBotOrigin ).squareDistanceTo( module->roamingManager.GetCachedRoamingSpot() ) < 1.0f;
	}
	return false;
}

PlannerNode *RoamGoal::GetWorldStateTransitions( const WorldState &worldState ) {
	PlannerNode *firstTransition = nullptr;

	TRY_APPLY_ACTION( &module->fleeToSpotAction );

	return ApplyExtraActions( firstTransition, worldState );
}