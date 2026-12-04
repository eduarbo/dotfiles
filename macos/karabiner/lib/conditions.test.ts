import { describe, it, expect } from 'vitest';
import { ignoreCrkbd, ignoreBeekeb, ignoreFlan36, ignoreGames, ignoreKeebs } from './conditions.js';
import { CRKBD, BEEKEEB, FLAN36, GAMES } from './consts/index.js';

describe('ignoreCrkbd', () => {
  it('creates a device_unless condition for CRKBD vendor', () => {
    expect(ignoreCrkbd).toEqual({
      type: 'device_unless',
      identifiers: [{ vendor_id: CRKBD.vendor_id }],
    });
  });
});

describe('ignoreBeekeb', () => {
  it('creates a device_unless condition for BEEKEEB vendor', () => {
    expect(ignoreBeekeb).toEqual({
      type: 'device_unless',
      identifiers: [{ vendor_id: BEEKEEB.vendor_id }],
    });
  });
});

describe('ignoreFlan36', () => {
  it('creates a device_unless condition for FLAN36 vendor', () => {
    expect(ignoreFlan36).toEqual({
      type: 'device_unless',
      identifiers: [{ vendor_id: FLAN36.vendor_id }],
    });
  });
});

describe('ignoreGames', () => {
  it('creates a frontmost_application_unless condition for games', () => {
    expect(ignoreGames).toEqual({
      type: 'frontmost_application_unless',
      bundle_identifiers: GAMES,
    });
  });
});

describe('ignoreKeebs', () => {
  it('combines CRKBD, BEEKEEB and FLAN36 conditions', () => {
    expect(ignoreKeebs).toHaveLength(3);
    expect(ignoreKeebs[0]).toBe(ignoreCrkbd);
    expect(ignoreKeebs[1]).toBe(ignoreBeekeb);
    expect(ignoreKeebs[2]).toBe(ignoreFlan36);
  });
});
