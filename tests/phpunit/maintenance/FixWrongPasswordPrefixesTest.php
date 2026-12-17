<?php

// Fandom - start: Fandom-only file
namespace MediaWiki\Tests\Maintenance;

use FixWrongPasswordPrefixes;
use MediaWiki\MainConfigNames;

/**
 * Covers the shared-table guard added to FixWrongPasswordPrefixes.
 *
 * @covers \FixWrongPasswordPrefixes
 * @group Database
 */
class FixWrongPasswordPrefixesTest extends MaintenanceBaseTestCase {

	private const WRONG_HASH = ':A:salt:hash';

	protected function getMaintenanceClass() {
		return FixWrongPasswordPrefixes::class;
	}

	public function testFixesWrongPrefixWhenUserTableIsLocal(): void {
		$this->overrideConfigValue( MainConfigNames::SharedDB, null );
		$userId = $this->addUserWithPasswordHash( self::WRONG_HASH );

		$this->assertTrue( $this->maintenance->execute() );

		$this->assertSame( ':B:salt:hash', $this->getPasswordHash( $userId ) );
		$this->expectOutputRegex( '/have been fixed/' );
	}

	public function testSkipsSharedUserTable(): void {
		$this->overrideConfigValues( [
			MainConfigNames::SharedDB => 'shared',
			MainConfigNames::SharedTables => [ 'user' ],
		] );
		$userId = $this->addUserWithPasswordHash( self::WRONG_HASH );

		$this->assertTrue( $this->maintenance->execute() );

		$this->assertSame( self::WRONG_HASH, $this->getPasswordHash( $userId ) );
		$this->expectOutputRegex( '/Skipping: the user table is shared/' );
	}

	public function testRunsWhenSharedDbHoldsOtherTables(): void {
		$this->overrideConfigValues( [
			MainConfigNames::SharedDB => 'shared',
			MainConfigNames::SharedTables => [ 'actor' ],
		] );
		$userId = $this->addUserWithPasswordHash( self::WRONG_HASH );

		$this->assertTrue( $this->maintenance->execute() );

		$this->assertSame( ':B:salt:hash', $this->getPasswordHash( $userId ) );
		$this->expectOutputRegex( '/have been fixed/' );
	}

	private function addUserWithPasswordHash( string $hash ): int {
		$userId = $this->getMutableTestUser()->getUser()->getId();
		$this->getDb()->newUpdateQueryBuilder()
			->update( 'user' )
			->set( [ 'user_password' => $hash ] )
			->where( [ 'user_id' => $userId ] )
			->caller( __METHOD__ )
			->execute();
		return $userId;
	}

	private function getPasswordHash( int $userId ): string {
		return $this->getDb()->newSelectQueryBuilder()
			->select( 'user_password' )
			->from( 'user' )
			->where( [ 'user_id' => $userId ] )
			->caller( __METHOD__ )
			->fetchField();
	}
}
// Fandom - end
