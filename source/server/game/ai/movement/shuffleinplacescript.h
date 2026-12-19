#ifndef WSW_766d5db1_1463_4a16_a41c_e128d78993a1_H
#define WSW_766d5db1_1463_4a16_a41c_e128d78993a1_H

#include "movementscript.h"
#include "baseaction.h"

class ShuffleInPlaceAction : public BaseAction {
public:
	explicit ShuffleInPlaceAction( MovementSubsystem *movementSubsystem )
		: BaseAction( movementSubsystem, "ShuffleInPlaceAction", COLOR_RGB( 192, 192, 127 ) ) {}

	[[nodiscard]]
	auto planPredictionStep( PredictionContext *context ) -> PredictionResult override;
	[[nodiscard]]
	auto checkPredictionStepResults( PredictionContext *context ) -> PredictionResult override;

	void onApplicationSequenceStopped( PredictionContext *context,
									   SequenceStopReason reason,
									   unsigned stoppedAtFrameIndex ) override;

	void setTargetPoint( const Vec3 &targetPoint ) { m_targetPoint = targetPoint; }
private:
	Vec3 m_targetPoint { 0.0f, 0.0f, 0.0f };
};

class ShuffleInPlaceScript : public PredictingAndCachingMovementScript {
public:
	explicit ShuffleInPlaceScript( MovementSubsystem *movementSubsystem )
		: PredictingAndCachingMovementScript( movementSubsystem ) {
		m_movementActions = m_storageOfActionPtrs;
	}

	bool produceBotInput( BotInput *dest ) override;
	// TODO: Allow to set the nav target
private:
	[[nodiscard]]
	static bool shouldTryUsingThisScript( const Bot *bot );

	ShuffleInPlaceAction m_shuffleInPlaceAction { m_subsystem };
	BaseAction *m_storageOfActionPtrs[1] { &m_shuffleInPlaceAction };

	// We don't have nav target instance id, we have to compare origin
	Vec3 m_lastNavTargetOrigin { 0.0f, 0.0f, 0.0f };
	float m_lastNavTargetRadius { 0.0f };
	std::optional<Vec3> m_lastShuffleDestOrigin;
};

#endif
