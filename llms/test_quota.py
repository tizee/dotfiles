#!/usr/bin/env python3
"""Behavior tests for the Codex rate-limit reset support in quota.py.

Run: python3 -m unittest test_quota -v
"""

from __future__ import annotations

import io
import json
import sys
import unittest
from contextlib import redirect_stderr, redirect_stdout
from datetime import datetime, timezone
from unittest.mock import patch

import quota


def credit(credit_id: str, status: str = "available", expires_at: str | None = None) -> quota.ResetCredit:
    return quota.ResetCredit(id=credit_id, status=status, expires_at=expires_at)


# One reset that runs out soon, one that runs out later, one that never does,
# and one already spent.
HOLDINGS = [
    credit("credit-later", expires_at="2026-10-20T00:00:00Z"),
    credit("credit-sooner", expires_at="2026-10-05T00:00:00Z"),
    credit("credit-forever", expires_at=None),
    credit("credit-spent", status="redeemed", expires_at="2026-09-01T00:00:00Z"),
]


class CodexCommandTests(unittest.TestCase):
    def test_redeem_delegates_confirmation_and_uses_literal_selector(self) -> None:
        args = quota.argparse.Namespace(list_resets=False, redeem="--yes", debounce=0,
                                       json=True, yes=False)
        with patch("quota.subprocess.run", return_value=quota.subprocess.CompletedProcess([], 1)) as run:
            self.assertEqual(quota.run_codex_resets(args), 1)
        self.assertEqual(run.call_args.args[0], ["ai-proxy", "redeem", "use", "--json", "--", "--yes"])

class FetchQuotaTests(unittest.TestCase):
    """A reached limit is still a usage window with a known reset time."""

    def test_keeps_both_windows_when_the_limit_is_reached(self) -> None:
        now = int(datetime.now(timezone.utc).timestamp())
        usage = {
            "plan_type": "plus",
            "rate_limit": {
                "allowed": False,
                "limit_reached": True,
                "primary_window": {
                    "used_percent": 100,
                    "limit_window_seconds": 18000,
                    "reset_after_seconds": 1984,
                    "reset_at": now + 1984,
                },
                "secondary_window": {
                    "used_percent": 16,
                    "limit_window_seconds": 604800,
                    "reset_after_seconds": 544189,
                    "reset_at": now + 544189,
                },
            },
            "rate_limit_reset_credits": {"available_count": 0},
        }
        credits = {"credits": [], "available_count": 0}
        provider = quota.ProviderRegistry.get("codex", "")
        payload = {"usage": usage, "reset_credits": credits}
        answer = quota.subprocess.CompletedProcess([], 0, json.dumps(payload), "")
        with patch("quota.subprocess.run", return_value=answer) as run:
            info = provider.fetch_quota()
        self.assertEqual(run.call_args.args[0], ["ai-proxy", "quota", "codex", "--json"])

        self.assertIsNone(info.error)
        sessions = info.to_dict()["sessions"]
        self.assertEqual(sessions["current"]["used_percent"], 100)
        self.assertEqual(sessions["weekly"]["used_percent"], 16)
        self.assertTrue(sessions["current"]["resets_in"])
        self.assertTrue(sessions["weekly"]["resets_in"])


class ResetListingTests(unittest.TestCase):
    """What a person reads to choose a slot."""

    def render(self, credits: list[quota.ResetCredit], count: int | None = None) -> str:
        out = io.StringIO()
        with redirect_stdout(out):
            quota.print_reset_credits(
                quota.QuotaInfo(provider="codex", reset_credit_count=count, reset_credits=credits)
            )
        return out.getvalue()

    def test_numbers_every_credit_so_a_position_can_be_picked(self) -> None:
        rendered = self.render(HOLDINGS, count=3)

        self.assertIn("3 available", rendered)
        self.assertIn("1.", rendered)
        self.assertIn("credit-later", rendered)
        self.assertIn("redeemed", rendered, "a spent credit is still shown, marked as spent")
        self.assertIn("never", rendered, "a credit with no expiry reads as never running out")

    def test_says_so_when_the_account_holds_none(self) -> None:
        self.assertIn("No rate-limit reset", self.render([], count=0))

    def test_counts_available_credits_when_the_backend_says_nothing(self) -> None:
        # HOLDINGS holds three that can still be spent and one already spent.
        self.assertIn("3 available", self.render(HOLDINGS, count=None))


class CommandlineTests(unittest.TestCase):
    """The redeem path is Codex-only and never sneaks into a normal query."""

    def run_quota(self, *argv: str) -> tuple[int, str, str]:
        out, err = io.StringIO(), io.StringIO()
        previous = sys.argv
        sys.argv = ["quota.py", *argv]
        try:
            with redirect_stdout(out), redirect_stderr(err):
                code = quota.main()
        except SystemExit as exit_code:
            # argparse exits on --help and on an unknown flag, the way the
            # real command does.
            code = exit_code.code if isinstance(exit_code.code, int) else 1
        finally:
            sys.argv = previous
        return code, out.getvalue(), err.getvalue()

    def test_redeem_refuses_a_provider_that_has_no_resets(self) -> None:
        code, _, err = self.run_quota("-p", "claude", "--redeem")
        self.assertNotEqual(code, 0)
        self.assertIn("codex", err.lower())

    def test_redeem_refuses_without_a_provider(self) -> None:
        code, _, err = self.run_quota("--redeem")
        self.assertNotEqual(code, 0)
        self.assertIn("codex", err.lower())

    def test_list_resets_refuses_a_provider_that_has_no_resets(self) -> None:
        code, _, err = self.run_quota("-p", "kimi", "--list-resets")
        self.assertNotEqual(code, 0)
        self.assertIn("codex", err.lower())

    def test_says_how_to_fix_a_missing_codex_sign_in(self) -> None:
        # Resets belong to the ChatGPT account, and the account is reached
        # through ai-proxy's auth.json. Without it there is nothing to read.
        failure = quota.subprocess.CompletedProcess([], 1, "", "run `ai-proxy login codex`")
        with patch("quota.subprocess.run", return_value=failure):
            code, _, err = self.run_quota("-p", "codex", "--list-resets")
        self.assertNotEqual(code, 0)
        self.assertIn("login codex", err.lower(), f"the failure must name the fix, got: {err!r}")

    def test_help_names_the_codex_sign_in_it_needs(self) -> None:
        code, out, err = self.run_quota("--help")
        self.assertEqual(code, 0)
        self.assertIn("login codex", (out + err).lower(), "the help must state the prerequisite")


class DeepSeekPeakPricingTests(unittest.TestCase):
    """Peak pricing follows the published UTC hours, weekdays, and CN holidays."""

    @staticmethod
    def at(year: int, month: int, day: int, hour: int, minute: int = 0) -> datetime:
        return datetime(year, month, day, hour, minute, tzinfo=timezone.utc)

    def test_weekday_peak_windows(self) -> None:
        # 2026-10-16 is a Friday.
        self.assertTrue(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 16, 1, 0)))
        self.assertTrue(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 16, 3, 59)))
        self.assertTrue(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 16, 6, 0)))
        self.assertTrue(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 16, 9, 59)))

    def test_window_boundaries_are_off_peak(self) -> None:
        self.assertFalse(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 16, 4, 0)))
        self.assertFalse(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 16, 5, 59)))
        self.assertFalse(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 16, 10, 0)))

    def test_weekends_are_off_peak_all_day(self) -> None:
        # 2026-10-17 is a Saturday, 2026-10-18 a Sunday.
        for hour in (0, 2, 7, 9, 12, 23):
            self.assertFalse(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 17, hour)))
            self.assertFalse(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 18, hour)))

    def test_chinese_public_holidays_are_off_peak(self) -> None:
        # National Day (Thursday) and Spring Festival (Monday), inside peak windows.
        self.assertFalse(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 10, 1, 7, 0)))
        self.assertFalse(quota.DeepSeekQuotaProvider._is_peak_hour(self.at(2026, 2, 16, 2, 0)))

    def test_refresh_replaces_the_cached_flag(self) -> None:
        info = quota.QuotaInfo(provider="deepseek")
        info.sessions["monthly_cost"] = quota.SessionQuota(
            extra={"peak_valley_is_peak": False, "peak_valley_label": "Valley (1x)"}
        )
        status = {
            "is_peak": True,
            "label": "Peak (2x)",
            "now_utc_str": "07:00",
            "active_windows": ["06:00-10:00"],
            "note": "test",
        }

        with patch.object(quota.PeakValleyPricing, "status", return_value=status):
            quota.refresh_peak_valley(info)

        extra = info.sessions["monthly_cost"].extra
        self.assertTrue(extra["peak_valley_is_peak"])
        self.assertEqual(extra["peak_valley_label"], "Peak (2x)")
        self.assertEqual(extra["peak_valley_windows"], ["06:00-10:00"])

    def test_refresh_updates_opencode_sessions(self) -> None:
        info = quota.QuotaInfo(provider="opencode")
        info.sessions["current"] = quota.SessionQuota(
            extra={"peak_valley_is_peak": False, "peak_valley_label": "Valley (1x)"}
        )
        status = {
            "is_peak": True,
            "label": "Peak (2x)",
            "now_utc_str": "07:00",
            "active_windows": ["06:00-10:00"],
            "note": "test",
        }

        with patch.object(quota.PeakValleyPricing, "status", return_value=status):
            quota.refresh_peak_valley(info)

        extra = info.sessions["current"].extra
        self.assertTrue(extra["peak_valley_is_peak"])
        self.assertEqual(extra["peak_valley_label"], "Peak (2x)")
        self.assertEqual(extra["peak_valley_windows"], ["06:00-10:00"])

    def test_opencode_fetch_marks_the_first_session(self) -> None:
        provider = quota.OpenCodeQuotaProvider("key")
        payload = {
            "usage": {
                "rolling": {"percent": 10, "resetsAt": "2026-11-16T12:00:00Z"},
                "weekly": {"percent": 20},
                "monthly": {"percent": 30},
            }
        }
        status = {
            "is_peak": True,
            "label": "Peak (2x)",
            "now_utc_str": "07:00",
            "active_windows": ["06:00-10:00"],
            "note": "test",
        }

        with patch.object(provider, "_request", return_value=payload), \
             patch.object(quota.PeakValleyPricing, "status", return_value=status):
            info = provider.fetch_quota()

        self.assertIsNone(info.error)
        extra = info.sessions["current"].extra
        self.assertTrue(extra["peak_valley_is_peak"])
        self.assertEqual(extra["peak_valley_label"], "Peak (2x)")
        self.assertEqual(extra["peak_valley_windows"], ["06:00-10:00"])
        self.assertNotIn("peak_valley_label", info.sessions["weekly"].extra)

    def test_refresh_leaves_other_providers_alone(self) -> None:
        info = quota.QuotaInfo(provider="claude")
        info.sessions["current"] = quota.SessionQuota(
            extra={"peak_valley_is_peak": "untouched"}
        )

        quota.refresh_peak_valley(info)

        self.assertEqual(info.sessions["current"].extra["peak_valley_is_peak"], "untouched")


if __name__ == "__main__":
    unittest.main()
