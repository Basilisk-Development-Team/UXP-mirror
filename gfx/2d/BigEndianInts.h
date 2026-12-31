/* -*- Mode: C++; tab-width: 8; indent-tabs-mode: nil; c-basic-offset: 2 -*- */
/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at http://mozilla.org/MPL/2.0/. */

#ifndef mozilla_BigEndianInts_h
#define mozilla_BigEndianInts_h

#include "mozilla/EndianUtils.h"

namespace mozilla {

#pragma pack(push, 1)

struct BigEndianUint16
{
  MOZ_IMPLICIT BigEndianUint16(const uint16_t aValue)
  {
    value = NativeEndian::swapToBigEndian(aValue);
  }

  operator uint16_t() const
  {
    return NativeEndian::swapFromBigEndian(value);
  }

  friend inline bool
  operator==(const BigEndianUint16& lhs, const BigEndianUint16& rhs)
  {
    return lhs.value == rhs.value;
  }

  friend inline bool
  operator!=(const BigEndianUint16& lhs, const BigEndianUint16& rhs)
  {
    return !(lhs == rhs);
  }

private:
  uint16_t value;
};

struct BigEndianUint32
{
  MOZ_IMPLICIT BigEndianUint32(const uint32_t aValue)
  {
    value = NativeEndian::swapToBigEndian(aValue);
  }

  operator uint32_t() const
  {
    return NativeEndian::swapFromBigEndian(value);
  }

private:
  uint32_t  value;
};

#pragma pack(pop)

} // mozilla

#endif // mozilla_BigEndianInts_h
