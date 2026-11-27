import pytest


def pytest_collection_modifyitems(items: list[pytest.Item]) -> None:
    """Dynamically modify some tests, e.g. mark as connecting to internet."""
    for item in items:
        if not isinstance(item, pytest.DoctestItem):
            continue
        # To list tests that connect to the wider internet outside GitHub:
        #   python -m pytest --doctest-modules --co -q -m wider_internet
        if '# uses wider internet' in str(item.dtest.docstring):
            item.add_marker(pytest.mark.wider_internet)
