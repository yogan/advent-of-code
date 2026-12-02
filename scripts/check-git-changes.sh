#!/bin/bash
# Usage: check-git-changes.sh <sha> [<base>]
# Counts changed files per area between <base> and <sha>. Without a usable
# <base> (not given, all zeros for a new branch, or not in the clone after a
# force push), only the last commit is compared with its parent.
sha=$1
base=${2:-}
if [ -z "${base}" ] || ! git cat-file -e "${base}^{commit}" 2>/dev/null; then
    base="${sha}^"
fi
names=$(git diff --name-only "${base}" "${sha}" | grep -v README)

changes_ci=$(echo "${names}" | grep -c "^.github/workflows")
changes_docker=$(echo "${names}" | grep -c "^Dockerfile")
changes_scripts=$(echo "${names}" | grep -c "^scripts")
changes_lib=$(echo "${names}" | grep -c "^lib")
changes_templates=$(echo "${names}" | grep -c "^templates")
changes_vim=$(echo "${names}" | grep -c "^vim")
changes_codyssi=$(echo "${names}" | grep -c "^codyssi")
changes_i18n=$(echo "${names}" | grep -c "^i18n")
changes_everybody_codes=$(echo "${names}" | grep -c "^everybody-codes")
changes_2015=$(echo "${names}" | grep -c "^2015")
changes_2016=$(echo "${names}" | grep -c "^2016")
changes_2017=$(echo "${names}" | grep -c "^2017")
changes_2020=$(echo "${names}" | grep -c "^2020")
changes_2021=$(echo "${names}" | grep -c "^2021")
changes_2022=$(echo "${names}" | grep -c "^2022")
changes_2023=$(echo "${names}" | grep -c "^2023")
changes_2024=$(echo "${names}" | grep -c "^2024")
changes_2025=$(echo "${names}" | grep -c "^2025")
changes_2026=$(echo "${names}" | grep -c "^2026")

# Docker changes are intentionally not counted as "any changes"
# Changes to the Dockerfile shall only trigger a rebuild of the Docker image.
# There is no point in running any solution or template tests in that case.
any_changes=$((changes_ci + \
    changes_scripts + \
    changes_lib + \
    changes_templates + \
    changes_vim + \
    changes_codyssi + \
    changes_i18n + \
    changes_everybody_codes + \
    changes_2015 + \
    changes_2016 + \
    changes_2017 + \
    changes_2020 + \
    changes_2021 + \
    changes_2022 + \
    changes_2023 + \
    changes_2024 + \
    changes_2025 + \
    changes_2026))

echo "changes-ci=${changes_ci}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-docker=${changes_docker}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-scripts=${changes_scripts}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-lib=${changes_lib}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-templates=${changes_templates}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-vim=${changes_vim}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-codyssi=${changes_codyssi}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-i18n=${changes_i18n}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-everybody-codes=${changes_everybody_codes}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2015=${changes_2015}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2016=${changes_2016}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2017=${changes_2017}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2020=${changes_2020}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2021=${changes_2021}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2022=${changes_2022}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2023=${changes_2023}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2024=${changes_2024}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2025=${changes_2025}" | tee -a "${GITHUB_OUTPUT}"
echo "changes-2026=${changes_2026}" | tee -a "${GITHUB_OUTPUT}"
echo "any-changes=${any_changes}" | tee -a "${GITHUB_OUTPUT}"
