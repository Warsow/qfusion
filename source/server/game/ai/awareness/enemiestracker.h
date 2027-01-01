#ifndef WSW_3da5c088_b618_40ab_885f_273c60bffd82_H
#define WSW_3da5c088_b618_40ab_885f_273c60bffd82_H

#include "../component.h"
#include <common/helpers/freelistallocator.h>
#include <common/types/staticdeque.h>
#include <common/types/staticvector.h>
#include "../vec3.h"
#include <common/facilities/q_comref.h>

#include "trackedenemy.h"

class EnemiesTracker;

class AttackStats {
	friend class EnemiesTracker;

	// Very close to 8 game seconds
	static constexpr unsigned kMaxKeptFrames = 64 * 8;

	static_assert( wsw::isPowerOf2( kMaxKeptFrames ), "Should be a power of 2 for fast modulo computation" );

	// Damage is saturated up to 255 units.
	// Storing greater values not only does not make sense, but leads to non-efficient memory usage/cache access.
	uint8_t m_frameDamages[kMaxKeptFrames] {};

	unsigned m_frameIndex { 0 };
	unsigned m_totalAttacks { 0 };
	int64_t m_lastDamageAt { 0 };
	int64_t m_lastTouchAt { 0 };
	int m_totalDamage { 0 };
	const int m_entNum { -1 };

public:
	AttackStats *prev { nullptr }, *next { nullptr };

	explicit AttackStats( int entNum ) : m_entNum( entNum ) {}

	// Call it once in a game frame
	void Frame() {
		const uint8_t overwrittenDamage = m_frameDamages[m_frameIndex];
		m_frameIndex = ( m_frameIndex + 1 ) % kMaxKeptFrames;
		m_totalDamage -= overwrittenDamage;
		m_frameDamages[m_frameIndex] = 0;

		if( overwrittenDamage > 0 ) {
			m_totalAttacks--;
		}
	}

	// Call it after Frame() in the same frame
	void OnDamage( float damage ) {
		if( damage > 0.0f ) {
			m_frameDamages[m_frameIndex] = (uint8_t)( wsw::clamp( damage, 1.0f, 255.0f ) );
			m_totalDamage += m_frameDamages[m_frameIndex];
			m_totalAttacks++;
			m_lastDamageAt = level.time;
		}
	}

	// Call it after Frame() in the same frame if damage is not registered
	// but you want to mark frame as a frame of activity anyway
	void Touch() { m_lastTouchAt = level.time; }

	[[nodiscard]]
	int64_t LastActivityAt() const { return wsw::max( m_lastDamageAt, m_lastTouchAt ); }
};

class BotAwarenessModule;

class EnemiesTracker : public AiComponent {
	friend class TrackedEnemy;
	friend class BotAwarenessModule;
	friend class AiSquad;

	static constexpr unsigned kAttackerTimeout = 7500;
	static constexpr unsigned kTargetTimeout   = 5000;
private:
	Bot *const m_bot;
	BotAwarenessModule *const m_module;

	// An i-th element corresponds to i-th entity
	TrackedEnemy *m_entityToEnemyTable[MAX_EDICTS] {};

	AttackStats *m_entityToAttackerStatsTable[MAX_EDICTS] {};
	AttackStats *m_entityToTargetStatsTable[MAX_EDICTS] {};

	// List heads for tracked and active enemies lists
	TrackedEnemy *m_trackedEnemiesHead { nullptr };

	AttackStats *m_trackedAttackerStatsHead { nullptr };
	AttackStats *m_trackedTargetStatsHead { nullptr };

	wsw::HeapBasedFreelistAllocator m_trackedEnemiesAllocator { sizeof( TrackedEnemy ), MAX_EDICTS };
	wsw::HeapBasedFreelistAllocator m_attackerStatsAllocator { sizeof( AttackStats ), MAX_EDICTS };
	wsw::HeapBasedFreelistAllocator m_targetStatsAllocator { sizeof( AttackStats ), MAX_EDICTS };

	void RemoveEnemy( TrackedEnemy *enemy );

	void UpdateEnemyWeight( TrackedEnemy *enemy, int64_t reactionTime );

	virtual float ComputeRawEnemyWeight( const edict_t *enemy );

	/**
	 * Modifies weight for an enemy that has been an attacker of the bot recently.
	 * @param enemy an enemy underlying entity (for a newly added or updated enemy)
	 * @param weightSoFar a weight of the enemy computed to the moment of this call
	 * @return a modified value of the enemy weight (can't be less than the supplied one)
	 */
	virtual float ModifyWeightForAttacker( const edict_t *enemy, float weightSoFar );

	/**
	 * Modifies weight for an enemy that has been hit by the bot recently.
	 * @param enemy an enemy underlying entity (for a newly added or updated enemy)
	 * @param weightSoFar a weight of the enemy computed to the moment of this call
	 * @return a modified value of the enemy weight (can't be less than the supplied one)
	 */
	virtual float ModifyWeightForHitTarget( const edict_t *enemy, float weightSoFar );

	/**
	 * Modifies weight for an enemy based on a "kill enemy/be killed by enemy" damage ratio
	 * @param enemy an enemy underlying entity (for a newly added or updated enemy)
	 * @param weightSoFar a weight of the enemy computed to the moment of this call
	 * @return a modified value of the enemy weight (can't be less that the supplied one)
	 */
	virtual float ModifyWeightForDamageRatio( const edict_t *enemy, float weightSoFar );

	AttackStats * EnqueueAttacker( const edict_t *attacker, int damage );

protected:
public:
	EnemiesTracker( Bot *bot, BotAwarenessModule *module ) : m_bot( bot ), m_module( module ) {}
	~EnemiesTracker() override;

	[[nodiscard]]
	auto TrackedEnemiesHead() const -> const TrackedEnemy * { return m_trackedEnemiesHead; }

	void Update();

	void OnEnemyViewed( const edict_t *enemy );
	void OnEnemyOriginGuessed( const edict_t *enemy,
							   unsigned minMillisSinceLastSeen,
							   const float *guessedOrigin = nullptr );

	const TrackedEnemy *ChooseVisibleEnemy();
	const TrackedEnemy *ChooseLostOrHiddenEnemy( std::optional<unsigned> timeout = std::nullopt );

	void OnPain( const edict_t *bot, const edict_t *enemy, float kick, int damage );
	void OnEnemyDamaged( const edict_t *bot, const edict_t *target, int damage );

	void EnqueueTarget( const edict_t *target );

	// Returns zero if ent not found
	int64_t LastAttackedByTime( const edict_t *ent ) const;
	int64_t LastTargetTime( const edict_t *ent ) const;

	float TotalDamageInflictedBy( const edict_t *ent ) const;
};

inline int64_t TrackedEnemy::LastAttackedByTime() const { return m_parent->LastAttackedByTime( m_ent ); }
inline float TrackedEnemy::TotalInflictedDamage() const { return m_parent->TotalDamageInflictedBy( m_ent ); }

#endif
