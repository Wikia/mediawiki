<?php
namespace MediaWiki\Tests\Specials;

use MediaWiki\Context\DerivativeContext;
use MediaWiki\Context\RequestContext;
use MediaWiki\Interwiki\Interwiki;
use MediaWiki\Interwiki\InterwikiLookupAdapter;
use MediaWiki\MainConfigNames;
use MediaWiki\Request\FauxRequest;
use MediaWiki\Site\HashSiteStore;
// Fandom - start: PLATFORM-11316
use MediaWiki\Specials\SpecialGoToInterwiki;
// Fandom - end
use MediaWiki\Title\Title;
use MediaWikiIntegrationTestCase;

/**
 * @covers \MediaWiki\Specials\SpecialGoToInterwiki
 */
class SpecialGoToInterwikiTest extends MediaWikiIntegrationTestCase {

	// Fandom - start: PLATFORM-11316
	public static function provideIsFandomUrl() {
		return [
			'subdomain' => [ 'https://community.fandom.com/wiki/Foo', true ],
			'bare domain' => [ 'https://fandom.com/wiki/Foo', true ],
			'wikia' => [ 'https://muppet.wikia.com/wiki/Foo', true ],
			'gamepedia' => [ 'https://minecraft.gamepedia.com/Foo', true ],
			'upper case and trailing dot' => [ 'https://Community.FANDOM.com./wiki/Foo', true ],
			'protocol-relative' => [ '//community.fandom.com/wiki/Foo', true ],
			'fandom label inside other host' => [ 'https://x.fandom.com.example.org/wiki/Foo', false ],
			'domain suffix without dot' => [ 'https://evilfandom.com/wiki/Foo', false ],
			'fandom in path' => [ 'https://example.org/.fandom.com/Foo', false ],
			'other host' => [ 'https://example.org/wiki/Foo', false ],
			'no host' => [ '/wiki/Foo', false ],
		];
	}

	/**
	 * @dataProvider provideIsFandomUrl
	 */
	public function testIsFandomUrl( string $url, bool $expected ) {
		$this->assertSame( $expected, SpecialGoToInterwiki::isFandomUrl( $url ) );
	}

	public function testExecuteRedirectsOnlyToFandomHosts() {
		$this->setService( 'InterwikiLookup', new InterwikiLookupAdapter(
			new HashSiteStore(), // won't be used
			[
				'fandom' => new Interwiki( 'fandom', 'https://community.fandom.com/wiki/$1',
					'https://community.fandom.com/api.php', 'unittest_fandom', 0 ),
				'lookalike' => new Interwiki( 'lookalike', 'https://x.fandom.com.example.org/wiki/$1',
					'https://x.fandom.com.example.org/api.php', 'unittest_lookalike', 0 ),
			]
		) );
		$this->getServiceContainer()->resetServiceForTesting( 'TitleFormatter' );
		$this->getServiceContainer()->resetServiceForTesting( 'TitleParser' );
		$goToInterwiki = $this->getServiceContainer()->getSpecialPageFactory()
			->getPage( 'GoToInterwiki' );

		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'fandom:Foo' );
		$this->assertSame( 'https://community.fandom.com/wiki/Foo', $context->getOutput()->getRedirect() );

		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'lookalike:Foo' );
		$this->assertSame( '', $context->getOutput()->getRedirect() );
		$this->assertStringContainsString( 'https://x.fandom.com.example.org/wiki/Foo',
			$context->getOutput()->getHTML() );
	}
	// Fandom - end

	public function testExecute() {
		$this->setService( 'InterwikiLookup', new InterwikiLookupAdapter(
			new HashSiteStore(), // won't be used
			[
				'local' => new Interwiki( 'local', 'https://local.example.com/$1',
					'https://local.example.com/api.php', 'unittest_localwiki', 1 ),
				'nonlocal' => new Interwiki( 'nonlocal', 'https://nonlocal.example.com/$1',
					'https://nonlocal.example.com/api.php', 'unittest_nonlocalwiki', 0 ),
				'nonlocalnoproto' => new Interwiki( 'nonlocalnoproto', '//nonlocal.example.com/$1',
					'//nonlocal.example.com/api.php', 'unittest_nonlocalwiki', 0 ),
			]
		) );
		$this->getServiceContainer()->resetServiceForTesting( 'TitleFormatter' );
		$this->getServiceContainer()->resetServiceForTesting( 'TitleParser' );

		$this->assertNotTrue( Title::newFromText( 'Foo' )->isExternal() );
		$this->assertTrue( Title::newFromText( 'local:Foo' )->isExternal() );
		$this->assertTrue( Title::newFromText( 'nonlocal:Foo' )->isExternal() );
		$this->assertTrue( Title::newFromText( 'local:Foo' )->isLocal() );
		$this->assertNotTrue( Title::newFromText( 'nonlocal:Foo' )->isLocal() );

		$goToInterwiki = $this->getServiceContainer()->getSpecialPageFactory()
			->getPage( 'GoToInterwiki' );

		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'Foo' );
		$this->assertSame( Title::newFromText( 'Foo' )->getFullURL(),
			$context->getOutput()->getRedirect() );

		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'local:Foo' );
		$this->assertSame( Title::newFromText( 'local:Foo' )->getFullURL(),
			$context->getOutput()->getRedirect() );

		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'nonlocal:Foo' );
		$this->assertSame( '', $context->getOutput()->getRedirect() );
		$this->assertStringContainsString( Title::newFromText( 'nonlocal:Foo' )->getFullURL(),
			$context->getOutput()->getHTML() );

		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'force/Foo' );
		$this->assertSame( Title::newFromText( 'Foo' )->getFullURL(),
			$context->getOutput()->getRedirect() );

		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'force/local:Foo' );
		$this->assertSame( '', $context->getOutput()->getRedirect() );
		$this->assertStringContainsString( Title::newFromText( 'local:Foo' )->getFullURL(),
			$context->getOutput()->getHTML() );

		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'force/nonlocal:Foo' );
		$this->assertSame( '', $context->getOutput()->getRedirect() );
		$this->assertStringContainsString( Title::newFromText( 'nonlocal:Foo' )->getFullURL(),
			$context->getOutput()->getHTML() );

		$this->overrideConfigValue( MainConfigNames::Server, '//localhost' );
		$this->resetServices();
		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		RequestContext::getMain()->setRequest( new FauxRequest( protocol: 'http' ) );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'nonlocalnoproto:Foo' );
		$this->assertSame( '', $context->getOutput()->getRedirect() );
		$this->assertStringContainsString( Title::newFromText( 'nonlocalnoproto:Foo' )->getFullURL( proto: PROTO_HTTP ),
			$context->getOutput()->getHTML(), 'Displays a HTTP link when the site is accessed over HTTP' );

		$this->overrideConfigValue( MainConfigNames::Server, '//localhost' );
		$this->resetServices();
		RequestContext::resetMain();
		$context = new DerivativeContext( RequestContext::getMain() );
		RequestContext::getMain()->setRequest( new FauxRequest( protocol: 'https' ) );
		$goToInterwiki->setContext( $context );
		$goToInterwiki->execute( 'nonlocalnoproto:Foo' );
		$this->assertSame( '', $context->getOutput()->getRedirect() );
		$this->assertStringContainsString( Title::newFromText( 'nonlocalnoproto:Foo' )->getFullURL( proto: PROTO_HTTPS ),
			$context->getOutput()->getHTML(), 'Displays a HTTPS link when the site is accessed over HTTPS' );
	}

}
