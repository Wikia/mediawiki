<?php
/**
 * @license GPL-2.0-or-later
 * @file
 */

namespace MediaWiki\Specials;

use MediaWiki\SpecialPage\UnlistedSpecialPage;
use MediaWiki\Title\Title;

/**
 * Landing page for non-local interwiki links.
 *
 * This exists for security and privacy reasons.
 *
 * The landing page warns people and obtains consent before leaving
 * the site and visiting a third-party website. This can reduce
 * impact of phishing tricks as well.
 *
 * This is meant to be used as the replacement URL when resolving
 * an interwiki link things in a context where it would be
 * navigated to without clear consent. For example, when doing
 * a simple search (not "advanced") in which we would normally
 * redirect to the first result if there is an exact match
 * (e.g. Special:Search/google:foo).
 *
 * This is not needed for external interwiki links in content,
 * e.g. [[google:foo]] in parser output may link directly.
 *
 * Further context at https://phabricator.wikimedia.org/T122209.
 *
 * @ingroup SpecialPage
 */
class SpecialGoToInterwiki extends UnlistedSpecialPage {
	public function __construct() {
		parent::__construct( 'GoToInterwiki' );
	}

	/** @inheritDoc */
	public function execute( $par ) {
		$par ??= '';

		// Allow forcing an interstitial for local interwikis. This is used
		// when a redirect page is reached via a special page which resolves
		// to a user-dependent value (as defined by
		// RedirectSpecialPage::personallyIdentifiableTarget). See the hack
		// for avoiding T109724 in MediaWiki::performRequest (which also
		// explains why we can't use a query parameter instead).
		$force = str_starts_with( $par, 'force/' );
		if ( $force ) {
			$par = substr( $par, 6 );
		}

		$this->setHeaders();
		$target = Title::newFromText( $par );
		// Disallow special pages as a precaution against
		// possible redirect loops.
		if ( !$target || $target->isSpecialPage() ) {
			$this->getOutput()->setStatusCode( 404 );
			$this->getOutput()->addWikiMsg( 'gotointerwiki-invalid' );
			return;
		}

		$url = $target->getFullURL( proto: PROTO_FALLBACK );
		/* Fandom change - start (PLATFORM-11316) */
		if ( $force || !self::isFandomUrl( $url ) ) {
			$this->getOutput()->addWikiMsg(
				'gotointerwiki-external',
				$url,
				$target->getFullText()
			);
		} else {
			// Just redirect.
			$this->getOutput()->redirect( $url, '301' );
		}
		/* Fandom change - end (PLATFORM-11316) */
	}

	/**
	 * Fandom change (PLATFORM-11316): whether the URL host is a Fandom domain or its subdomain.
	 * The match is on whole host labels, so "x.fandom.com.example.org" is not a Fandom host.
	 *
	 * @internal Public for tests only
	 * @param string $url
	 * @return bool
	 */
	public static function isFandomUrl( string $url ): bool {
		$host = rtrim( strtolower( (string)parse_url( $url, PHP_URL_HOST ) ), '.' );
		foreach ( [ 'fandom.com', 'wikia.com', 'gamepedia.com' ] as $domain ) {
			if ( $host === $domain || str_ends_with( $host, ".$domain" ) ) {
				return true;
			}
		}
		return false;
	}

	/**
	 * @return bool
	 */
	public function requiresWrite() {
		return false;
	}

	/**
	 * @return string
	 */
	protected function getGroupName() {
		return 'redirects';
	}
}

// @codeCoverageIgnoreStart
/** @deprecated class alias since 1.41 */
class_alias( SpecialGoToInterwiki::class, 'SpecialGoToInterwiki' );
// @codeCoverageIgnoreEnd
