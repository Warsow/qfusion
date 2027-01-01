#ifndef WSW_0457e810_33e9_4523_9ae9_ad62853bf134_H
#define WSW_0457e810_33e9_4523_9ae9_ad62853bf134_H

#include "enemiestracker.h"

class SelectedEnemy {
	friend class Bot;
	friend class BotAwarenessModule;

	const TrackedEnemy *m_enemy;
	int64_t m_timeoutAt { 0 };
	unsigned m_instanceId { 0 };

	bool IsValid() const { return m_enemy->IsValid() && m_timeoutAt > level.time; }

	bool ShouldInvalidate() const { return !IsValid(); }

	void CheckValid( const char *function ) const {
#ifdef _DEBUG
		if( !IsValid() ) {
			char tag[64];
			AI_FailWith( va_r( tag, sizeof( tag ), "SelectedEnemy::%s()", tag ), "Selected enemies are invalid\n" );
		}
#endif
	}

	SelectedEnemy( const TrackedEnemy *enemy, int64_t timeoutAt, unsigned instanceId )
		: m_enemy( enemy ), m_timeoutAt( timeoutAt ), m_instanceId( instanceId ) {}

public:
	unsigned InstanceId() const { return m_instanceId; }

	bool IsBasedOn( const edict_t *ent ) const {
		return m_enemy->m_ent == ent;
	}

	bool IsBasedOn( const TrackedEnemy *enemy ) const {
		return m_enemy == enemy;
	}

	Vec3 LastSeenOrigin() const {
		CheckValid( "LastSeenOrigin" );
		return m_enemy->LastSeenOrigin();
	}

	Vec3 ActualOrigin() const {
		CheckValid( "ActualOrigin" );
		return Vec3( m_enemy->m_ent->s.origin );
	}

	Vec3 LastSeenVelocity() const {
		CheckValid( "LastSeenVelocity" );
		return m_enemy->LastSeenVelocity();
	}

	int64_t LastSeenAt() const {
		CheckValid( "LastSeenAt" );
		return m_enemy->LastSeenAt();
	}

	Vec3 ActualVelocity() const {
		CheckValid( "ActualVelocity" );
		return Vec3( m_enemy->m_ent->velocity );
	}

	Vec3 LookDir() const {
		CheckValid( "LookDir" );
		return m_enemy->LookDir();
	}

	float DamageToKill() const {
		CheckValid( "DamageToKill" );
		return m_enemy->DamageToKill();
	}

	int PendingWeapon() const {
		CheckValid( "PendingWeapon" );
		return m_enemy->PendingWeapon();
	}

	unsigned FireDelay() const {
		CheckValid( "FireDelay" );
		return m_enemy->FireDelay();
	}

	const TrackedEnemy *GetTrackedEnemy() const {
		CheckValid( "GetTrackedEnemy" );
		return m_enemy;
	}

	bool IsStaticSpot() const {
		return Ent()->r.client == nullptr;
	}

	const edict_t *Ent() const {
		CheckValid( "Ent" );
		return m_enemy->m_ent;
	}

	const edict_t *TraceKey() const {
		CheckValid( "TraceKey" );
		return m_enemy->m_ent;
	}

	bool OnGround() const {
		CheckValid( "OnGround" );
		return m_enemy->m_ent->groundentity != nullptr;
	}

	bool HasQuad() const {
		CheckValid( "HasQuad" );
		return m_enemy->HasQuad();
	}

	bool IsACarrier() const {
		CheckValid( "HasCarrier" );
		return m_enemy->IsCarrier();
	}

	float TotalInflictedDamage() const {
		CheckValid( "TotalInflictedDamage" );
		return m_enemy->TotalInflictedDamage();
	}

	bool IsPotentiallyHittable() const {
		CheckValid( "IsPotentiallyHittable" );
		return m_enemy->IsPotentiallyHittable();
	}

	bool EnemyCanHit() const {
		CheckValid( "EnemyCanHit" );
		return m_enemy->EnemyCanHit();
	}

	bool EnemyCanBeHit() const {
		CheckValid( "EnemyCanBeHit" );
		return m_enemy->EnemyCanBeHit();
	}

	bool CouldBeHitIfBotTurns() const {
		CheckValid( "CouldBeHitIfBotTurns" );
		return m_enemy->CouldBeHitIfBotTurns();
	}

	[[nodiscard]]
	bool IsAboutToHitEBorIG() const {
		CheckValid( "IsAboutToHitEBorIG" );
		return m_enemy->IsAboutToHitEBorIG();
	}

	[[nodiscard]]
	bool IsAboutToHitRLorSW() const {
		CheckValid( "IsAboutToHitRLorSW" );
		return m_enemy->IsAboutToHitRLorSW();
	}

	[[nodiscard]]
	bool IsAboutToHitLGorPG() const {
		CheckValid( "IsAboutToHitLGorPG" );
		return m_enemy->IsAboutToHitLGorPG();
	}

	bool IsThreatening() const {
		CheckValid( "IsThreatening" );
		return MaxThreatFactor() > 0.9f;
	}

	float MaxThreatFactor() const {
		CheckValid( "MaxThreatFactor" );
		return m_enemy->MaxThreatFactor();
	}

	float GetBotViewDirDotToEnemyDir() const {
		CheckValid( "GetBotViewDirDotToEnemyDir" );
		return m_enemy->GetBotViewDirDotToEnemyDir();
	}
	float GetEnemyViewDirDotToBotDir() const {
		CheckValid( "GetEnemyViewDitDotToEnemyDir" );
		return m_enemy->GetEnemyViewDirDotToBotDir();
	}
};

#endif
