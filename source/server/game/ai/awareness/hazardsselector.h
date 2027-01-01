#ifndef WSW_4ce10499_201d_4832_b6cd_18e13e699096_H
#define WSW_4ce10499_201d_4832_b6cd_18e13e699096_H

#include "../planning/planner.h"
#include "hazardsdetector.h"

// TODO: Do we really need to make it an AllocatorChild?
struct Hazard : public AllocatorChild {
	static constexpr unsigned TIMEOUT = 750;

	explicit Hazard( wsw::FreelistAllocator *allocator ) : AllocatorChild( allocator ) {}

	// Sorting by this operator is fast but should be used only
	// to prepare most dangerous entities of the same type.
	// Ai decisions should be made by more sophisticated code.
	bool operator<( const Hazard &that ) const { return this->damage < that.damage; }

	bool IsValid() const { return timeoutAt > level.time; }

	Vec3 hitPoint { 0, 0, 0 };
	Vec3 direction { 0, 0, 0 };
	float damage { 0.0f };
	float splashRadius { 0.0f };
	int64_t timeoutAt { 0 };
	const edict_t *attacker { nullptr };

	bool IsSplashLike() const { return splashRadius > 0; };

	bool SupportsImpactTests() const { return IsSplashLike(); }

	bool HasImpactOnPoint( const Vec3 &point ) const {
		return HasImpactOnPoint( point.data() );
	}

	bool HasImpactOnPoint( const vec3_t point ) const {
		// Currently only splash-like hazards are supported
		return IsSplashLike() && hitPoint.squareDistanceTo( point ) <= splashRadius * splashRadius;
	}
};

class HazardsSelector {
	friend class BotAwarenessModule;

	Bot *const bot;

	static constexpr auto MAX_CLASS_HAZARDS = 1;

	// Currently there is no more than a single active hazard. It might be changed in future.
	Hazard *primaryHazard { nullptr };

	// We need a bit more space for intermediate results
	AllocatorAdapter<Hazard, 3> hazardsAllocator { "HazardsAllocator" };

	void FindProjectileHazards( const EntNumsVector &entNums );
	void FindWaveHazards( const EntNumsVector &entNums );
	void FindPlasmaHazards( const EntNumsVector &entNums );
	void FindLaserHazards( const EntNumsVector &entNums );
public:
	explicit HazardsSelector( Bot *bot_ ): bot( bot_ ) {}

	void BeginUpdate();
	void EndUpdate();

	const Hazard *PrimaryHazard() const { return primaryHazard; }

	bool TryAddHazard( float damageScore,
					   const vec3_t hitPoint,
					   const vec3_t direction,
					   const edict_t *owner,
					   float splashRadius = 0.0f );
};

#endif
