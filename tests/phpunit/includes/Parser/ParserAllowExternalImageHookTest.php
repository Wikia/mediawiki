<?php

// Fandom - start: PLATFORM-4871 Fandom-only file
namespace MediaWiki\Tests\Parser;

use MediaWiki\MainConfigNames;
use MediaWiki\Parser\ParserOptions;
use MediaWiki\Title\Title;
use MediaWikiIntegrationTestCase;

/**
 * Tests for the ParserAllowExternalImage hook.
 *
 * @group Database
 * @covers \MediaWiki\Parser\Parser
 */
class ParserAllowExternalImageHookTest extends MediaWikiIntegrationTestCase {

	private const IMAGE_URL = 'https://static.example.org/image.png';
	private const VIGNETTE_URL = 'https://static.example.org/image.png/revision/latest?cb=1';

	protected function setUp(): void {
		parent::setUp();
		$this->overrideConfigValues( [
			MainConfigNames::AllowExternalImages => false,
			MainConfigNames::AllowExternalImagesFrom => '',
			MainConfigNames::EnableImageWhitelist => false,
		] );
		$this->clearHook( 'ParserAllowExternalImage' );
	}

	private function parse( string $wikitext ): string {
		$parser = $this->getServiceContainer()->getParserFactory()->create();
		$output = $parser->parse(
			$wikitext,
			Title::makeTitle( NS_MAIN, 'ExternalImageTest' ),
			ParserOptions::newFromAnon()
		);
		return $output->getContentHolderText();
	}

	public function testNoHandlerKeepsExternalImagesDisabled() {
		$this->assertStringNotContainsString( '<img', $this->parse( self::IMAGE_URL ) );
	}

	public function testHandlerReturningTrueAllowsUrl() {
		$this->setTemporaryHook( 'ParserAllowExternalImage', static function ( string $url ) {
			return $url === self::VIGNETTE_URL;
		} );

		$this->assertStringContainsString( '<img', $this->parse( self::VIGNETTE_URL ) );
	}

	public function testHandlerReturningFalseKeepsUrlBlocked() {
		$this->setTemporaryHook( 'ParserAllowExternalImage', static function ( string $url ) {
			return $url === self::VIGNETTE_URL;
		} );

		$this->assertStringNotContainsString( '<img', $this->parse( self::IMAGE_URL ) );
	}
}
// Fandom - end
