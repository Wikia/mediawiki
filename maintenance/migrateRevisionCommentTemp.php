<?php
/**
 * @license GPL-2.0-or-later
 * @file
 */

use MediaWiki\Maintenance\LoggedUpdateMaintenance;

// @codeCoverageIgnoreStart
require_once __DIR__ . '/Maintenance.php';
// @codeCoverageIgnoreEnd

/**
 * Maintenance script that merges the revision_comment_temp table into the
 * revision table.
 *
 * @ingroup Maintenance
 * @since 1.40
 */
class MigrateRevisionCommentTemp extends LoggedUpdateMaintenance {
	public function __construct() {
		parent::__construct();
		$this->addDescription(
			'Copy the data from the revision_comment_temp into the revision table'
		);
		$this->addOption(
			'sleep',
			'Sleep time (in seconds) between every batch. Default: 0',
			false,
			true
		);
	}

	/** @inheritDoc */
	protected function getUpdateKey() {
		return __CLASS__;
	}

	/** @inheritDoc */
	protected function doDBUpdates() {
		// Fandom - start: $batchSize is set below
		// Fandom - end
		$dbw = $this->getDB( DB_PRIMARY );
		if ( !$dbw->fieldExists( 'revision', 'rev_comment_id', __METHOD__ ) ) {
			$this->output( "Run update.php to create rev_comment_id.\n" );
			return false;
		}
		if ( !$dbw->tableExists( 'revision_comment_temp', __METHOD__ ) ) {
			$this->output( "revision_comment_temp does not exist, so nothing to do.\n" );
			return true;
		}

		$this->output( "Merging the revision_comment_temp table into the revision table...\n" );
		// Fandom - start: update revision rows in rev_id ranges with one UPDATE per batch to speed up the migration
		$updated = 0;
		$highestRevId = (int)$dbw->newSelectQueryBuilder()
			->select( 'rev_id' )
			->from( 'revision' )
			->limit( 1 )
			->caller( __METHOD__ )
			->orderBy( 'rev_id', 'DESC' )
			->fetchField();
		$this->output( "Max rev_id $highestRevId.\n" );
		// Default batchSize from "$this->getBatchSize()" is 200, use 1000 to speed migration up
		// There is "$this->waitForReplication()" after each batch anyway
		$batchSize = 1000;
		$lowId = -1;
		$highId = $batchSize;
		while ( true ) {
			// `coalesce` covers case when some row is missing in revision_comment_temp.
			// Original script used `join` which skipped revision row when `revision_comment_temp` was null.
			//
			// Not sure whether we should try to fix the data first
			// RevisionSelectQueryBuilder::joinComment suggest that all revisions should have rev_comment_id set
			$query = "UPDATE revision
				SET rev_comment_id = COALESCE((SELECT revcomment_comment_id FROM revision_comment_temp WHERE rev_id=revcomment_rev), rev_comment_id)
				WHERE rev_id > $lowId AND rev_id <= $highId";
			$dbw->query( $query, __METHOD__ );
			$affected = $dbw->affectedRows();
			$updated += $affected;
			$this->output( "Updated $affected revision rows from $lowId to $highId\n" );
			$this->waitForReplication();

			if ( $highId > $highestRevId ) {
				// We reached the end
				break;
			}
			$lowId = $highId;
			$highId = $lowId + $batchSize;
		}
		// Fandom - end
		$this->output(
			"Completed merge of revision_comment_temp into the revision table, "
			. "$updated rows updated.\n"
		);
		return true;
	}
}

// @codeCoverageIgnoreStart
$maintClass = MigrateRevisionCommentTemp::class;
require_once RUN_MAINTENANCE_IF_MAIN;
// @codeCoverageIgnoreEnd
