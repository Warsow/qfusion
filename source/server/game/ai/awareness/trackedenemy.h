#ifndef WSW_375cb332_97ee_426c_add1_401b1441add0_H
#define WSW_375cb332_97ee_426c_add1_401b1441add0_H

#include <common/types/staticdeque.h>

inline bool HasQuad( const edict_t *ent ) {
	return ent && ent->r.client && ent->r.client->ps.inventory[POWERUP_QUAD];
}

inline bool HasShell( const edict_t *ent ) {
	return ent && ent->r.client && ent->r.client->ps.inventory[POWERUP_SHELL];
}

inline bool HasPowerups( const edict_t *ent ) {
	if( !ent || !ent->r.client ) {
		return false;
	}
	return ent->r.client->ps.inventory[POWERUP_QUAD] && ent->r.client->ps.inventory[POWERUP_SHELL];
}

inline bool IsCarrier( const edict_t *ent ) {
	return ent && ent->r.client && ( ent->s.effects & EF_CARRIER );
}

float DamageToKill( const edict_t *ent, float armorProtection, float armorDegradation );

float DamageToKill( float health, float armor, float armorProtection, float armorDegradation );

class EnemiesTracker;

class TrackedEnemy {
	friend class EnemiesTracker;
	const EnemiesTracker *const m_parent { nullptr };
public:
	enum class HitFlags: int {
		NONE = 0,
		RAIL = 1,
		ROCKET = 2,
		SHAFT = 4,
		ALL = 7
	};

	TrackedEnemy *prev { nullptr }, *next { nullptr };

	[[nodiscard]]
	auto NextInTrackedList() const -> const TrackedEnemy * { return next; };
private:
	float m_lastSelectionWeight { 0.0f };
	float m_avgPositiveWeightSoFar { 0.0f };
	float m_maxPositiveWeightSoFar { 0.0f };
	unsigned m_positiveWeightsCount { 0 };

	const int64_t m_registeredAt { 0 };

	// Same as front() of lastSeenTimestamps, used for faster access
	int64_t m_lastSeenAt { 0 };

	// Same as front() of lastSeenOrigins, used for faster access
	Vec3 m_lastSeenOrigin { 0, 0, 0 };
	// Same as front() of lastSeenVelocities, used for faster access
	Vec3 m_lastSeenVelocity { 0, 0, 0 };

	// Some intermediates that should be cached for consequent MightBlockArea() flags
	mutable int64_t m_lookDirComputedAt { 0 };
	mutable int64_t m_weaponHitFlagsComputedAt { 0 };

	mutable HitFlags m_cachedWeaponHitFlags { 0 };
	mutable float m_cachedWeaponHitKillDamage { 0.0f };

	mutable vec3_t m_lookDir { 0.0f, 0.0f, 1.0f };

	// TODO: Just use pragmas?

	struct alignas( 4 ) FrameCachedFloat {
		mutable Int64Align4 computedAt { -1 };
		mutable float value { std::numeric_limits<float>::infinity() };
	};

	struct alignas( 4 ) FrameCachedBool {
		mutable Int64Align4 computedAt { -1 };
		mutable bool value { false };
	};

	mutable FrameCachedFloat m_maxThreatFactor;
	mutable FrameCachedBool m_canEnemiesHit;
	mutable FrameCachedBool m_couldHitIfTurns;
	mutable FrameCachedFloat m_botViewDirDotToEnemyDir;
	mutable FrameCachedFloat m_enemyViewDirDotToBotDir;
	mutable FrameCachedBool m_aboutToHitEBorIG;
	mutable FrameCachedBool m_aboutToHitLGorPG;
	mutable FrameCachedBool m_aboutToHitRLorSW;
	mutable FrameCachedBool m_arePotentiallyHittable;

	HitFlags ComputeCheckForWeaponHitFlags( float damageToKillTarget ) const;
	bool TestIsPotentiallyHittable() const;

	bool TestAboutToHitEBorIG( int64_t levelTime ) const;
	bool TestAboutToHitLGorPG( int64_t levelTime ) const;
	bool TestAboutToHitRLorSW( int64_t levelTime ) const;

	bool IsAboutToHit( FrameCachedBool *cached, bool ( TrackedEnemy::*testHit )( int64_t ) const ) const;
public:
	const edict_t *const m_ent;

	TrackedEnemy( const EnemiesTracker *parent, const edict_t *ent, int64_t registeredAt )
		: m_parent( parent ), m_registeredAt( registeredAt ), m_ent( ent ) {}

	static constexpr unsigned MAX_TRACKED_SNAPSHOTS = 16;

	void Clear();
	void OnViewed( const float *overrideEntityOrigin = nullptr );

	inline const char *Nick() const {
		if( !m_ent ) {
			return "???";
		}
		return m_ent->r.client ? m_ent->r.client->netname.data() : m_ent->classname;
	}

	int EntNum() const { return m_ent->s.number; }

	bool HasQuad() const { return ::HasQuad( m_ent ); }
	bool HasShell() const { return ::HasShell( m_ent ); }
	bool HasPowerups() const { return ::HasPowerups( m_ent ); }
	bool IsCarrier() const { return ::IsCarrier( m_ent ); }

	template<int Weapon>
	int AmmoReadyToFireCount() const {
		if( auto *client = m_ent->r.client ) {
			if( const int *inventory = client->ps.inventory; inventory[Weapon] ) {
				constexpr int indexShift = Weapon - WEAP_GUNBLADE;
				return inventory[AMMO_GUNBLADE + indexShift] + inventory[AMMO_WEAK_GUNBLADE + indexShift];
			}
		}
		return 0;
	}

	int ShellsReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_RIOTGUN>(); }
	int GrenadesReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_GRENADELAUNCHER>(); }
	int RocketsReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_ROCKETLAUNCHER>(); }
	int PlasmasReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_PLASMAGUN>(); }
	int BulletsReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_MACHINEGUN>(); }
	int LasersReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_LASERGUN>(); }
	int BoltsReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_ELECTROBOLT>(); }
	int WavesReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_SHOCKWAVE>(); }
	int InstasReadyToFireCount() const { return AmmoReadyToFireCount<WEAP_INSTAGUN>(); }

	bool IsShootableCurrWeapon( int weapon ) const;
	bool IsShootableCurrOrPendingWeapon( int weapon ) const;

	bool TriesToKeepUnderXhair( const float *origin ) const;

	inline unsigned FireDelay() const {
		return m_ent->r.client ? m_ent->r.client->ps.stats[STAT_WEAPON_TIME] : 0u;
	}

	int64_t LastSeenAt() const { return m_lastSeenAt; }
	Vec3 LastSeenOrigin() const { return m_lastSeenOrigin; }
	Vec3 LastSeenVelocity() const { return m_lastSeenVelocity; }

	int64_t LastAttackedByTime() const;
	float TotalInflictedDamage() const;

	bool IsValid() const {
		return m_ent && !( G_ISGHOSTING( m_ent ) );
	}

	float AvgWeight() const { return m_avgPositiveWeightSoFar; }
	float MaxWeight() const { return m_maxPositiveWeightSoFar; }

	Vec3 LookDir() const;
	float DamageToKill() const;
	int PendingWeapon() const;

	float MaxThreatFactor() const;
	static float ComputeThreatFactor( const Bot *bot, const edict_t *ent,
									  const TrackedEnemy *useForCacheLookup = nullptr );

	// Checks whether a bot can potentially hit enemies from its origin if it adjusts view angles properly
	bool IsPotentiallyHittable() const;

	bool EnemyCanHit() const;
	static bool TestCanHit( const edict_t *attacker, const edict_t *victim, float viewDot );

	bool EnemyCanBeHit() const;
	bool CouldBeHitIfBotTurns() const;

	float GetBotViewDirDotToEnemyDir() const;
	float GetEnemyViewDirDotToBotDir() const;

	bool IsAboutToHitEBorIG() const {
		return IsAboutToHit( &m_aboutToHitEBorIG, &TrackedEnemy::TestAboutToHitEBorIG );
	}
	bool IsAboutToHitLGorPG() const {
		return IsAboutToHit( &m_aboutToHitRLorSW, &TrackedEnemy::TestAboutToHitRLorSW );
	}
	bool IsAboutToHitRLorSW() const {
		return IsAboutToHit( &m_aboutToHitLGorPG, &TrackedEnemy::TestAboutToHitLGorPG );
	}

	HitFlags GetCheckForWeaponHitFlags( float damageToKillTarget ) const;

	inline Vec3 Angles() const { return Vec3( m_ent->s.angles ); }

	class alignas ( 4 )Snapshot {
		Int64Align4 timestamp;
		int16_t packedOrigin[3];
		int16_t packedVelocity[3];
		int16_t angles[2];
	public:
		Snapshot( const vec3_t origin_, const vec3_t velocity_, const vec3_t angles_, int64_t timestamp_ ) {
			this->timestamp = timestamp_;
			SetPacked4uVec( origin_, this->packedOrigin );
			SetPacked4uVec( velocity_, this->packedVelocity );
			angles[0] = (int16_t)angles_[PITCH];
			angles[1] = (int16_t)angles_[YAW];
		}

		int64_t Timestamp() const { return timestamp; }
		Vec3 Origin() const { return GetUnpacked4uVec( packedOrigin ); }
		Vec3 Velocity() const { return GetUnpacked4uVec( packedVelocity ); }

		Vec3 Angles() const {
			vec3_t result;
			result[PITCH] = angles[0];
			result[YAW] = angles[1];
			result[ROLL] = 0;
			return Vec3( result );
		}
	};

	using SnapshotsQueue = wsw::StaticDeque<Snapshot, MAX_TRACKED_SNAPSHOTS>;
	SnapshotsQueue m_lastSeenSnapshots;
};

#endif
