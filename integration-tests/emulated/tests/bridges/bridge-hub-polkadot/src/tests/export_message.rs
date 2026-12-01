// Copyright (C) Parity Technologies (UK) Ltd.
// SPDX-License-Identifier: Apache-2.0

// Licensed under the Apache License, Version 2.0 (the "License");
// you may not use this file except in compliance with the License.
// You may obtain a copy of the License at
//
// 	http://www.apache.org/licenses/LICENSE-2.0
//
// Unless required by applicable law or agreed to in writing, software
// distributed under the License is distributed on an "AS IS" BASIS,
// WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
// See the License for the specific language governing permissions and
// limitations under the License.

//! Tests checking who is allowed to export messages over the Polkadot <> Kusama bridge.
//!
//! The only opened bridge/lane is the one between the two Asset Hubs, so only an `ExportMessage`
//! coming from Asset Hub Polkadot over XCM may end up on Bridge Hub Kusama. A user of Bridge Hub
//! Polkadot executing `ExportMessage` locally with `pallet_xcm::execute` must not be able to push
//! anything to the lane.

use crate::tests::*;
use bridge_hub_polkadot_runtime::bridge_to_kusama_config::WithBridgeHubKusamaMessagesInstance;
use frame_support::{assert_err_ignore_postinfo, weights::Weight};
use xcm::v5::InstructionError;

/// The lane of the Asset Hub Polkadot <> Asset Hub Kusama bridge.
const ASSET_HUBS_LANE: LegacyLaneId = LegacyLaneId([0, 0, 0, 1]);

/// `ExportMessage` targeting Asset Hub Kusama, i.e. the destination of the only opened bridge.
fn export_message_to_asset_hub_kusama<Call>() -> Instruction<Call> {
	ExportMessage {
		network: KusamaId,
		destination: [Parachain(AssetHubKusama::para_id().into())].into(),
		xcm: Xcm(vec![ClearOrigin]),
	}
}

/// Number of messages generated so far at the Bridge Hub Polkadot side of the Asset Hubs lane.
fn bridge_hub_polkadot_outbound_nonce() -> u64 {
	BridgeHubPolkadot::execute_with(|| {
		type Runtime = <BridgeHubPolkadot as Chain>::Runtime;
		pallet_bridge_messages::OutboundLanes::<Runtime, WithBridgeHubKusamaMessagesInstance>::get(
			ASSET_HUBS_LANE,
		)
		.expect("the Asset Hubs lane is opened at genesis")
		.latest_generated_nonce
	})
}

/// Asserts that nothing arrived over the bridge: Bridge Hub Kusama did not forward any message and
/// Asset Hub Kusama did not process any.
fn assert_nothing_received_on_kusama_side() {
	BridgeHubKusama::execute_with(|| {
		type RuntimeEvent = <BridgeHubKusama as Chain>::RuntimeEvent;
		let events = <BridgeHubKusama as Chain>::events();
		assert!(
			!events.iter().any(|event| matches!(
				event,
				RuntimeEvent::XcmpQueue(cumulus_pallet_xcmp_queue::Event::XcmpMessageSent { .. }) |
					RuntimeEvent::MessageQueue(pallet_message_queue::Event::Processed { .. })
			)),
			"unexpected bridged message on Bridge Hub Kusama: {events:?}",
		);
	});
	AssetHubKusama::execute_with(|| {
		type RuntimeEvent = <AssetHubKusama as Chain>::RuntimeEvent;
		let events = <AssetHubKusama as Chain>::events();
		assert!(
			!events.iter().any(|event| matches!(
				event,
				RuntimeEvent::MessageQueue(pallet_message_queue::Event::Processed { .. })
			)),
			"unexpected bridged message on Asset Hub Kusama: {events:?}",
		);
	});
}

/// Executes `xcm` on Bridge Hub Polkadot with `pallet_xcm::execute` as a regular signed user and
/// asserts that it fails with `expected_error` without exporting anything over the bridge.
fn user_export_on_bridge_hub_polkadot_fails(xcm: Xcm<()>, expected_error: InstructionError) {
	// Everything is set up for a working bridge, so a failure cannot be blamed on a missing XCM
	// version.
	BridgeHubPolkadot::force_xcm_version(bridge_hub_kusama_location(), XCM_VERSION);

	let user = BridgeHubPolkadotSender::get();
	BridgeHubPolkadot::fund_accounts(vec![(user.clone(), BRIDGE_HUB_POLKADOT_ED * 1_000)]);

	let nonce_before = bridge_hub_polkadot_outbound_nonce();

	BridgeHubPolkadot::execute_with(|| {
		type Runtime = <BridgeHubPolkadot as Chain>::Runtime;
		type RuntimeEvent = <BridgeHubPolkadot as Chain>::RuntimeEvent;
		type RuntimeCall = <BridgeHubPolkadot as Chain>::RuntimeCall;

		let InstructionError { index, error } = expected_error;
		assert_err_ignore_postinfo!(
			<BridgeHubPolkadot as BridgeHubPolkadotPallet>::PolkadotXcm::execute(
				<BridgeHubPolkadot as Chain>::RuntimeOrigin::signed(user),
				bx!(VersionedXcm::from(Xcm::<RuntimeCall>::from(xcm))),
				Weight::MAX,
			),
			pallet_xcm::Error::<Runtime>::LocalExecutionIncompleteWithError {
				index,
				error: error.into(),
			}
		);

		// nothing was accepted by the bridge messages pallet
		let events = <BridgeHubPolkadot as Chain>::events();
		assert!(
			!events.iter().any(|event| matches!(
				event,
				RuntimeEvent::BridgeKusamaMessages(
					pallet_bridge_messages::Event::MessageAccepted { .. }
				)
			)),
			"unexpected exported message on Bridge Hub Polkadot: {events:?}",
		);
	});

	// the lane is untouched and nothing reached the Kusama side
	assert_eq!(bridge_hub_polkadot_outbound_nonce(), nonce_before);
	assert_nothing_received_on_kusama_side();
}

#[test]
fn user_cannot_export_message_with_local_execute_on_bridge_hub_polkadot() {
	// The user's origin is `Polkadot/Parachain(BridgeHubPolkadot)/AccountId32`, and there is no
	// bridge opened for Bridge Hub Polkadot itself, so no exporter accepts the message.
	user_export_on_bridge_hub_polkadot_fails(
		Xcm(vec![export_message_to_asset_hub_kusama()]),
		InstructionError { index: 0, error: Error::Unroutable },
	);
}

#[test]
fn user_cannot_export_message_as_asset_hub_with_local_execute_on_bridge_hub_polkadot() {
	// The user tries to pretend to be Asset Hub Polkadot, the owner of the opened bridge.
	let asset_hub = BridgeHubPolkadot::sibling_location_of(AssetHubPolkadot::para_id());
	user_export_on_bridge_hub_polkadot_fails(
		Xcm(vec![AliasOrigin(asset_hub), export_message_to_asset_hub_kusama()]),
		InstructionError { index: 0, error: Error::NoPermission },
	);
}

#[test]
fn user_cannot_export_message_without_origin_with_local_execute_on_bridge_hub_polkadot() {
	user_export_on_bridge_hub_polkadot_fails(
		Xcm(vec![ClearOrigin, export_message_to_asset_hub_kusama()]),
		InstructionError { index: 1, error: Error::BadOrigin },
	);
}

/// The very same `ExportMessage` that is refused for a local user is exported and delivered to
/// Bridge Hub Kusama when it is sent by Asset Hub Polkadot over XCM.
#[test]
fn export_message_from_asset_hub_polkadot_over_xcm_is_delivered_to_bridge_hub_kusama() {
	BridgeHubPolkadot::force_xcm_version(bridge_hub_kusama_location(), XCM_VERSION);

	// first, the user's attempt on Bridge Hub Polkadot fails and nothing is bridged
	user_export_on_bridge_hub_polkadot_fails(
		Xcm(vec![export_message_to_asset_hub_kusama()]),
		InstructionError { index: 0, error: Error::Unroutable },
	);
	let nonce_before = bridge_hub_polkadot_outbound_nonce();

	// then, Asset Hub Polkadot sends the same instruction to Bridge Hub Polkadot over XCM
	AssetHubPolkadot::execute_with(|| {
		assert_ok!(<AssetHubPolkadot as AssetHubPolkadotPallet>::PolkadotXcm::send_xcm(
			Here,
			AssetHubPolkadot::sibling_location_of(BridgeHubPolkadot::para_id()),
			Xcm(vec![
				UnpaidExecution { weight_limit: Unlimited, check_origin: None },
				export_message_to_asset_hub_kusama(),
			]),
		));
	});

	// the message is exported by Bridge Hub Polkadot...
	assert_bridge_hub_polkadot_message_accepted(true);
	assert_eq!(bridge_hub_polkadot_outbound_nonce(), nonce_before + 1);
	// ... and Bridge Hub Kusama dispatches it to Asset Hub Kusama
	assert_bridge_hub_kusama_message_received();
	AssetHubKusama::execute_with(|| {
		type RuntimeEvent = <AssetHubKusama as Chain>::RuntimeEvent;
		assert_expected_events!(
			AssetHubKusama,
			vec![
				// the content of the message is irrelevant here, important is that it was delivered
				RuntimeEvent::MessageQueue(pallet_message_queue::Event::Processed { .. }) => {},
			]
		);
	});
}
