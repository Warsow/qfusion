#ifndef WSW_ea299e83_b6a8_432c_9c13_98d1fa0d0def_H
#define WSW_ea299e83_b6a8_432c_9c13_98d1fa0d0def_H

#include "planner.h"
#include "itemsselector.h"

constexpr const float GOAL_PICKUP_ACTION_RADIUS = 72.0f;

class Bot;

class BotPlanningModule;

[[nodiscard]]
inline bool isSpecifiedAndTrue( const std::optional<bool> &var ) {
	return var && *var;
}
[[nodiscard]]
inline bool isUnspecifiedOrFalse( const std::optional<bool> &var ) {
	return !var || !*var;
}

class BotActionRecord : public AiActionRecord {
protected:
	Bot *Self() { return (Bot *)self; }
	const Bot *Self() const { return (const Bot *)self; }
public:
	BotActionRecord( wsw::FreelistAllocator *allocator, Bot *self_, const char *name_ );

	void Activate() override;
	void Deactivate() override;
};

class BotAction : public AiAction {
protected:
	BotPlanningModule *const module;
	Bot *Self() { return (Bot *)self; }
	const Bot *Self() const { return (const Bot *)self; }
public:
	BotAction( BotPlanningModule *module_, const char *name_ );

	float DamageToBeKilled() const;
	float DamageToKill() const;

	inline const class BotWeightConfig &WeightConfig() const;
};

class RunToNavEntityActionRecord : public BotActionRecord {
	const SelectedNavEntity m_selectedNavEntity;

	bool ShouldUseSneakyBehaviour( const WorldState &currWorldState ) const;
	bool IsInPhsForEnemyTeam() const;
public:
	RunToNavEntityActionRecord( wsw::FreelistAllocator *allocator, Bot *self_, const SelectedNavEntity &selectedNavEntity )
		: BotActionRecord( allocator, self_, "RunToNavEntityActionRecord" ), m_selectedNavEntity( selectedNavEntity ) {}

	void Activate() override;
	void Deactivate() override;
	Status UpdateStatus( const WorldState &currWorldState ) override;
};

#define DECLARE_ACTION( actionName, poolSize )                                    \
	class actionName final : public BotAction {                                   \
		AllocatorAdapter<actionName ## Record, poolSize> allocator;               \
	public:                                                                       \
		explicit actionName( BotPlanningModule * module_ )                        \
			: BotAction( module_, #actionName )                                   \
			, allocator( "Allocator<" #actionName "Record>" ) {}                  \
		PlannerNode *TryApply( const WorldState &worldState ) override;           \
	}

#define DECLARE_INHERITED_ACTION( actionName, baseActionName, poolSize )          \
	class actionName : public baseActionName {                                    \
		AllocatorAdapter<actionName ## Record, poolSize> allocator;               \
public:                                                                           \
		actionName( BotPlanningModule * module_ )                                 \
			: baseActionName( module_, #actionName )                              \
			, allocator( "Allocator<" #actionName "Record>" ) {}                  \
		PlannerNode *TryApply( const WorldState &worldState ) override;           \
	}

DECLARE_ACTION( RunToNavEntityAction, 3 );

class PickupNavEntityActionRecord : public BotActionRecord {
	const SelectedNavEntity m_selectedNavEntity;
public:
	PickupNavEntityActionRecord( wsw::FreelistAllocator *allocator, Bot *self_, const SelectedNavEntity &selectedNavEntity )
		: BotActionRecord( allocator, self_, "PickupNavEntityActionRecord" ), m_selectedNavEntity( selectedNavEntity ) {}

	void Activate() override;
	void Deactivate() override;
	Status UpdateStatus( const WorldState &currWorldState ) override;
};

DECLARE_ACTION( PickupNavEntityAction, 3 );

class WaitForNavEntityActionRecord : public BotActionRecord {
	const SelectedNavEntity m_selectedNavEntity;
public:
	WaitForNavEntityActionRecord( wsw::FreelistAllocator *allocator, Bot *self_, const SelectedNavEntity &selectedNavEntity )
		: BotActionRecord( allocator, self_, "WaitForNavEntityActionRecord" ), m_selectedNavEntity( selectedNavEntity ) {}

	void Activate() override;
	void Deactivate() override;
	Status UpdateStatus( const WorldState &currWorldState ) override;
};

DECLARE_ACTION( WaitForNavEntityAction, 3 );

class FleeToSpotActionRecord : public BotActionRecord {
	NavSpot navSpot { NavSpot::Dummy() };
public:
	FleeToSpotActionRecord( wsw::FreelistAllocator *allocator, Bot *self_, const Vec3 &destination )
		: BotActionRecord( allocator, self_, "FleeToSpotActionRecord" ) {
		navSpot.Set( destination, GOAL_PICKUP_ACTION_RADIUS, NavTargetFlags::REACH_ON_RADIUS );
	}

	void Activate() override;
	void Deactivate() override;
	Status UpdateStatus( const WorldState &currWorldState ) override;
};

DECLARE_ACTION( FleeToSpotAction, 5 );

#undef DEFINE_ACTION
#undef DEFINE_INHERITED_ACTION

#endif
