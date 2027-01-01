#ifndef WSW_607da844_a2a6_4c8f_b6e1_9120aa212c87_H
#define WSW_607da844_a2a6_4c8f_b6e1_9120aa212c87_H

#include "planner.h"

class BotPlanningModule;
class SelectedEnemy;
class BotWeightConfig;

class BotGoal : public AiGoal {
	wsw::StaticVector<AiAction *, AiPlanner::MAX_ACTIONS> extraApplicableActions;
public:
	BotGoal( BotPlanningModule *module_, const char *name_, int debugColor_, unsigned updatePeriod_ );

	void AddExtraApplicableAction( AiAction *action ) {
		extraApplicableActions.push_back( action );
	}
protected:
	BotPlanningModule *const module;

	float DamageToBeKilled() const;
	PlannerNode *ApplyExtraActions( PlannerNode *firstTransition, const WorldState &worldState );

	Bot *Self() { return (Bot *)self; }
	const Bot *Self() const { return (Bot *)self; }

	const std::optional<struct SelectedNavEntity> &getSelectedNavEntity() const;
	const class BotWeightConfig &WeightConfig() const;
};

class GrabItemGoal : public BotGoal {
public:
	explicit GrabItemGoal( BotPlanningModule *module_ )
		: BotGoal( module_, "GrabItemGoal", COLOR_RGB( 0, 255, 0 ), 950 ) {}

	void UpdateWeight( const WorldState &currWorldState ) override;
	bool IsSatisfiedBy( const WorldState &worldState ) const override;
	PlannerNode *GetWorldStateTransitions( const WorldState &worldState ) override;
};

class RoamGoal : public BotGoal {
public:
	explicit RoamGoal( BotPlanningModule *module_ )
		: BotGoal( module_, "RoamGoal", COLOR_RGB( 0, 0, 80 ), 400 ) {}

	void UpdateWeight( const WorldState &currWorldState ) override;
	bool IsSatisfiedBy( const WorldState &worldState ) const override;
	PlannerNode *GetWorldStateTransitions( const WorldState &worldState ) override;
};

#endif
