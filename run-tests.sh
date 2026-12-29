#!/bin/bash

# Test runner script for org-capture-helper
# This script provides an easy way to run tests with different options

set -e

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$SCRIPT_DIR"

EMACS=${EMACS:-emacs}

show_help() {
    cat << EOF
Usage: $0 [OPTIONS]

Test runner for org-capture-helper

OPTIONS:
    -h, --help          Show this help message
    -i, --interactive   Run tests interactively
    -v, --verbose       Run tests with verbose output
    -c, --compile       Compile before testing
    -q, --quiet         Run tests quietly
    --coverage          Run tests with coverage (if available)

EXAMPLES:
    $0                  Run tests in batch mode
    $0 -i               Run tests interactively
    $0 -c               Compile then run tests
    $0 -v               Run tests with verbose output

ENVIRONMENT VARIABLES:
    EMACS              Emacs executable to use (default: emacs)
EOF
}

run_tests() {
    local interactive=false
    local verbose=false
    local compile=false
    local quiet=false
    local coverage=false

    while [[ $# -gt 0 ]]; do
        case $1 in
            -h|--help)
                show_help
                exit 0
                ;;
            -i|--interactive)
                interactive=true
                shift
                ;;
            -v|--verbose)
                verbose=true
                shift
                ;;
            -c|--compile)
                compile=true
                shift
                ;;
            -q|--quiet)
                quiet=true
                shift
                ;;
            --coverage)
                coverage=true
                shift
                ;;
            *)
                echo "Unknown option: $1"
                show_help
                exit 1
                ;;
        esac
    done

    # Check if Emacs is available
    if ! command -v "$EMACS" &> /dev/null; then
        echo "Error: Emacs executable '$EMACS' not found"
        echo "Please install Emacs or set the EMACS environment variable"
        exit 1
    fi

    echo "Using Emacs: $EMACS"
    echo "Emacs version: $($EMACS --version | head -n1)"

    # Compile if requested
    if [[ "$compile" == true ]]; then
        echo "Compiling source files..."
        if [[ "$quiet" == true ]]; then
            make compile > /dev/null 2>&1
        else
            make compile
        fi
    fi

    # Run tests
    if [[ "$interactive" == true ]]; then
        echo "Running tests interactively..."
        $EMACS -l org-capture-helper.el -l test-org-capture-helper.el --eval "(ert-run-tests-interactively \"test-\")"
    else
        echo "Running tests in batch mode..."
        local emacs_args=("-batch" "-l" "ert" "-l" "org-capture-helper.el" "-l" "test-org-capture-helper.el")
        
        if [[ "$verbose" == true ]]; then
            emacs_args+=("--eval" "(setq ert-batch-print-level 10 ert-batch-print-length 120)")
        fi
        
        if [[ "$quiet" == true ]]; then
            emacs_args+=("-f" "ert-run-tests-batch-and-exit")
            $EMACS "${emacs_args[@]}" > /dev/null 2>&1
        else
            emacs_args+=("-f" "ert-run-tests-batch-and-exit")
            $EMACS "${emacs_args[@]}"
        fi
    fi

    echo "Tests completed!"
}

# Main execution
if [[ "${BASH_SOURCE[0]}" == "${0}" ]]; then
    run_tests "$@"
fi

