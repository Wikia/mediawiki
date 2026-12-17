<?php
/**
 * @license GPL-2.0-or-later
 * @file
 * @ingroup Maintenance
 */

// Fandom - start
use MediaWiki\MainConfigNames;
// Fandom - end
use MediaWiki\Maintenance\LoggedUpdateMaintenance;
use Wikimedia\Rdbms\IExpression;
use Wikimedia\Rdbms\LikeValue;

// @codeCoverageIgnoreStart
require_once __DIR__ . '/Maintenance.php';
// @codeCoverageIgnoreEnd

/**
 * An error in a previous version of MediaWiki caused B type passwords to be written with
 * an :A: prefix to the database. This script corrects this.
 *
 * @since 1.44
 * @ingroup Maintenance
 */
class FixWrongPasswordPrefixes extends LoggedUpdateMaintenance {
	public function __construct() {
		parent::__construct();
		$this->setBatchSize( 100 );
	}

	/** @inheritDoc */
	protected function getUpdateKey() {
		return __CLASS__;
	}

	/** @inheritDoc */
	protected function doDBUpdates() {
		$dbw = $this->getPrimaryDB();

		// Fandom - start: skip a shared `user` table or one without `user_password`
		// Fandom shares `user` across wikis and has no `user_password` column. This script runs
		// once per wiki through runMaintenance, which bypasses the updater's shared-table check.
		if ( $this->isUserTableShared() ) {
			$this->output( "Skipping: the user table is shared.\n" );
			return true;
		}
		if ( !$dbw->fieldExists( 'user', 'user_password', __METHOD__ ) ) {
			$this->output( "Skipping: the user table has no user_password column.\n" );
			return true;
		}
		// Fandom - end

		$batchSize = $this->getBatchSize();
		$minUserId = 0;

		while ( true ) {
			$res = $dbw->newSelectQueryBuilder()
				->select( [ 'user_id', 'user_password' ] )
				->from( 'user' )
				->where( $dbw->expr( 'user_id', '>', $minUserId ) )
				->andWhere(
					$dbw->expr( 'user_password', IExpression::LIKE, new LikeValue( ':A:', $dbw->anyString() ) )
				)
				->orderBy( 'user_id' )
				->limit( $batchSize )
				->caller( __METHOD__ )
				->fetchResultSet();

			if ( $res->numRows() === 0 ) {
				break;
			}

			foreach ( $res as $row ) {
				$passwordHash = substr( $row->user_password, 3 );
				if ( strpos( $passwordHash, ':' ) > 0 ) {
					$dbw->newUpdateQueryBuilder()
						->update( 'user' )
						->set( [ 'user_password' => ':B:' . $passwordHash ] )
						->where( [ 'user_id' => $row->user_id ] )
						->caller( __METHOD__ )
						->execute();
				}

				$minUserId = $row->user_id;
			}
		}

		$this->output( "Wrongly prefixed user password hashes, if present, have been fixed.\n" );
		return true;
	}

	// Fandom - start: see doDBUpdates()
	private function isUserTableShared(): bool {
		$config = $this->getConfig();
		return $config->get( MainConfigNames::SharedDB ) !== null
			&& in_array( 'user', $config->get( MainConfigNames::SharedTables ), true );
	}
	// Fandom - end
}

// @codeCoverageIgnoreStart
$maintClass = FixWrongPasswordPrefixes::class;
require_once RUN_MAINTENANCE_IF_MAIN;
// @codeCoverageIgnoreEnd
