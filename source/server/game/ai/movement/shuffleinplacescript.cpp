#include "shuffleinplacescript.h"
#include "movementlocal.h"
#include <server/game/ai/bot.h>
#include <server/game/ai/navigation/aasstaticroutetable.h>

static constexpr float kPointProximityThreshold = 8.0f;

bool ShuffleInPlaceScript::produceBotInput( BotInput *input ) {
	const Bot *bot = m_subsystem->m_bot;
	if( !shouldTryUsingThisScript( bot ) ) {
		return false;
	}

	bool shouldPickNewDir = false;
	if( bot->NavTargetOrigin() != m_lastNavTargetOrigin || bot->NavTargetRadius() != m_lastNavTargetRadius ) {
		shouldPickNewDir = true;
	} else {
		if( m_lastShuffleDestOrigin ) {
			if ( m_lastShuffleDestOrigin->squareDistance2DTo( bot->Origin() ) < wsw::square( kPointProximityThreshold ) ) {
				shouldPickNewDir = true;
			}
		}
	}

	if( !shouldPickNewDir ) {
		m_shuffleInPlaceAction.setTargetPoint( *m_lastShuffleDestOrigin );
		if( !PredictingAndCachingMovementScript::produceBotInput( input ) ) {
			shouldPickNewDir = true;
		}
	}

	if( shouldPickNewDir ) {
		m_predictedMovementActions.clear();
		bool hasBuiltPath = false;
		Vec3 lastTestedDest( 0.0f, 0.0f, 0.0f );
		const float circleRadius    = bot->NavTargetRadius();
		const float squareThreshold = wsw::square( wsw::max( 0.5f * circleRadius, kPointProximityThreshold ) );
		for( int attempt = 0; attempt < 12; ++attempt ) {
			const auto isAcceptableDest = [&]( const Vec3 &dest ) {
				if( dest.squareDistance2DTo( bot->Origin() ) > squareThreshold ) {
					if( !m_lastShuffleDestOrigin || dest.squareDistance2DTo( *m_lastShuffleDestOrigin ) > squareThreshold ) {
						if( attempt == 0 || dest.squareDistance2DTo( lastTestedDest ) > squareThreshold ) {
							return true;
						}
					}
				}
				return false;
			};
			Vec3 testedDest( 0.0f, 0.0f, bot->NavTargetOrigin().z() );
			do {
				const float a  = M_TWOPI * random();
				testedDest.x() = bot->NavTargetOrigin().x() + circleRadius * std::cos( a );
				testedDest.y() = bot->NavTargetOrigin().y() + circleRadius * std::sin( a );
			} while( !isAcceptableDest( testedDest ) );
			lastTestedDest = testedDest;
			m_shuffleInPlaceAction.setTargetPoint( testedDest );
			if( PredictingAndCachingMovementScript::produceBotInput( input ) ) {
				hasBuiltPath = true;
				break;
			}
		}
		if( hasBuiltPath ) {
			m_lastShuffleDestOrigin   = lastTestedDest;
			m_lastNavTargetOrigin     = bot->NavTargetOrigin();
			m_lastNavTargetRadius     = circleRadius;
			m_timeoutAt               = std::numeric_limits<int64_t>::max();
		} else {
			m_lastNavTargetOrigin     = Vec3( 0, 0, 0 );
			m_lastShuffleDestOrigin   = std::nullopt;
			m_lastNavTargetRadius     = 0.0f;
			m_timeoutAt               = 0;
		}
		return hasBuiltPath;
	}

	return true;
}

bool ShuffleInPlaceScript::shouldTryUsingThisScript( const Bot *bot ) {
	if( const std::optional<SelectedNavEntity> selectedNavEntity = bot->GetSelectedNavEntity() ) {
		// TODO: Just compare directly (add necessary getters)
		const NavEntity *navEntity = selectedNavEntity->navEntity;
		if( const int entityId = navEntity->EntityId() ) {
			if( bot->IsNavTargetBasedOnEntity( game.edicts + entityId ) ) {
				if( navEntity->SpawnTime() > level.time || navEntity->ShouldBeReachedOnEvent() ) {
					return bot->IsCloseToNavTarget( bot->NavTargetRadius() + 2.0f * kPointProximityThreshold );
				}
			}
		}
	}
	return false;
}

void ShuffleInPlaceAction::onApplicationSequenceStopped( PredictionContext *context, SequenceStopReason reason,
														 unsigned stoppedAtFrameIndex ) {
	BaseAction::onApplicationSequenceStopped( context, reason, stoppedAtFrameIndex );
	// TODO: Convert to m_isDisabledToPlanning automatically on the parent level if we don't declare supporting restarts
	if( reason == FAILED ) {
		m_isDisabledForPlanning = true;
	}
}

auto ShuffleInPlaceAction::planPredictionStep( PredictionContext *context ) -> PredictionResult {
	if( m_isDisabledForPlanning ) {
		return PredictionResult::Abort;
	}

	const auto &entityPhysicsState = context->movementState->entityPhysicsState;
	auto *const botInput           = &context->record->botInput;

	if( m_targetPoint.squareDistance2DTo( entityPhysicsState.Origin() ) <= wsw::square( kPointProximityThreshold ) ) {
		return PredictionResult::Abort;
	}

	if( const std::optional<Vec3> &keptInFovPoint = m_bot->GetKeptInFovPoint() ) {
		Vec3 viewOrigin( entityPhysicsState.Origin() );
		viewOrigin.z() += playerbox_stand_viewheight;
		Vec3 intendedLookDir( *keptInFovPoint - viewOrigin );
		if( intendedLookDir.normalizeFast() ) {
			botInput->SetIntendedLookDir( intendedLookDir, true );
			assert( botInput->isLookDirSet );
		} else {
			botInput->SetIntendedLookDir( entityPhysicsState.ForwardDir(), true );
		}
	} else {
		botInput->SetIntendedLookDir( entityPhysicsState.ForwardDir(), true );
	}

	if( entityPhysicsState.GroundEntity() ) {
		int keyMoves[2] { 0, 0 };

		Vec3 intendedMoveDir( m_targetPoint - entityPhysicsState.Origin() );
		intendedMoveDir.normalizeFastOrThrow();

		context->TraceCache().makeKeyMovesToTarget( context, intendedMoveDir, keyMoves );
		if( !( keyMoves[0] | keyMoves[1] ) ) {
			return PredictionResult::Abort;
		}

		botInput->SetForwardMovement( keyMoves[0] );
		botInput->SetRightMovement( keyMoves[1] );
		botInput->isUcmdSet = true;
	} else {
		botInput->isUcmdSet = true;
	}

	return PredictionResult::Continue;
}

auto ShuffleInPlaceAction::checkPredictionStepResults( PredictionContext *context ) -> PredictionResult {
	if( const auto result = BaseAction::checkPredictionStepResults( context ); result != PredictionResult::Continue ) {
		return result;
	}

	const auto &entityPhysicsState   = context->movementState->entityPhysicsState;
	bool isTargetShortRangeReachable = false;

	int currAreas[2] { 0, 0 };
	if( const int numCurrAreas = entityPhysicsState.PrepareRoutingStartAreas( currAreas ); numCurrAreas > 0 ) {
		const AasStaticRouteTable *routeTable = AasStaticRouteTable::instance();
		for( int i = 0; i < numCurrAreas; ++i ) {
			// TODO: Should there be restrictions on the travel time value?
			if( routeTable->getTravelTimeWalkingOrFallingShort( currAreas[i], m_bot->NavTargetAasAreaNum() ) ) {
				isTargetShortRangeReachable = true;
				break;
			}
		}
	}
	if( !isTargetShortRangeReachable ) {
		return PredictionResult::Abort;
	}

	// TODO: Check distance from start point to target point to prevent blocking (same as bhop script does)

	if( entityPhysicsState.GroundEntity() ) {
		if( m_targetPoint.squareDistance2DTo( entityPhysicsState.Origin() ) < wsw::square( kPointProximityThreshold ) ) {
			return PredictionResult::Complete;
		}
	}

	return PredictionResult::Continue;
}