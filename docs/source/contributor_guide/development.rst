###################################
Contributing to the Global Workflow
###################################

This section is devoted to developers who wish to contribute to the Global Workflow repository.

.. _managers:

=============
Code managers
=============

 * David Huber - @DavidHuber-NOAA / david.huber@noaa.gov
 * Travis Elless - @TravisElles-NOAA / travis.j.elless@noaa.gov

.. _development:

========================
Where to do development?
========================

 * In authoritative (main) repository:

  - Work for upcoming implementation (who: members of global-workflow-developers team)
  - Major new features or port work (who: generally code managers and/or members of global-workflow-developers team)

 * In a fork:

  - Everything and everyone else
  - How do I fork this repository? See the following GitHub documentation on forking repos: https://help.github.com/en/github/getting-started-with-github/fork-a-repo

.. _protected:

==================
Protected branches
==================

All branches in the global-workflow authoritative repository are protected. All contributions must be made through pull requests (PRs). Merging of PRs is handled by the global workflow code management team.

The creation of new branches is restricted to members of the code management team. New branches in the authoritative repository are limited to long-running development needs that need to be kept separate from develop (e.g. for release preparation). If you believe you have reason to create a new branch in the authoritative repository, please reach out to the code management team with a list of POCs for the branch.

These protected branches require the following to accept changes:

 1. a pull request with at least 1 reviewer sign-off
 2. a code manager to perform the commit

.. _howto:

=============================================
How to get changes into develop (HEAD) branch
=============================================

The following steps should be followed in order to make changes to the develop branch of global-workflow. Communication with the code managers throughout the process is encouraged.

 #. Issue - Open issue to document changes. Reference this issue in commits to your branches (e.g. ``git commit -m "Issue #23 - blah changes for what-not code"``) Click `here <https://github.com/NOAA-EMC/global-workflow/issues/new/choose>`__ to open a new global-workflow issue.
 #. GitFlow - Follow `GitFlow <https://nvie.com/posts/a-successful-git-branching-model/>`_ procedures for development (branch names, forking vs branching, etc.). Read more `here <https://docs.google.com/document/d/1H5McooP-ZmDIOhcy4zJwdFVk3DyjbJt_Nyqj4QGBRBU/edit?usp=sharing>`__ about GitFlow at EMC.
 #. To fork or not to fork? - If not working within authoritative repository create a fork of the authoritative repository. Read more `here <https://help.github.com/en/github/getting-started-with-github/fork-a-repo>`__ about forking in GitHub.
 #. Branch - Create branch in either authoritative repository or fork of authoritative repository. See the `Where to do development? <development_>`_ section for how to determine where. Follow GitFlow conventions when creating branch.
 #. Development - Perform and test changes in branch. Document work in issue and mention issue number in commit messages to link your work to the issue. See `Commit Messages <commit-standards_>`_ section below. Depending on changes the code manager may request or perform additional pre-commit tests.
 #. Pull request - When ready to merge changes back to develop branch, the lead developer should initiate a pull request (PR) of your branch (either fork or not) into the develop branch. Read `here <https://help.github.com/en/github/collaborating-with-issues-and-pull-requests/about-pull-requests>`__ about pull requests in GitHub. Provide some information about the PR in the proper field, add at least one reviewer to the PR and assign the PR to a code manager.
 #. Complete - When review and testing is complete the code manager will complete the pull request and subsequent merge/commit.
 #. Cleanup - When complete the lead developer should delete the branch and close the issue. "Closing keywords" can be used in the PR to automatically close associated issues.

.. _development-tools:

=================
Development Tools
=================

Two sets of testing are available for use by developers.  The first is the capability to run continuous integration tests locally and the second are a set of comparison tools.

---------------------------
Continuous Integration (CI)
---------------------------

The global workflow comes fitted with a suite of system tests that run various types of workflow.  These tests are commonly run for pull requests before they may be merged into the develop branch.  At a minimum, developers are expected to run the CI test(s) that will be impacted by their changes on at least one platform.

The commonly run tests are written in YAML format and can be found in the ``dev/ci/cases/pr`` directory.  The ``dev/workflow/generate_workflows.sh`` tool is available to aid running these cases.  See the help documentation by running ``./generate_workflows.sh -h``.  The script has the capability to prepare the EXPDIR and COMROOT directories for a specified or implied suite of CI tests (see :doc:`../user_guide/setup` for details on these directories).  The script also has options to automatically build and run all tests for a given system (i.e. GFS, GEFS, GCAFS, or SFS).  For instance, to build the workflow and run all of the tests, one would execute:

.. code-block:: bash

    cd workflow
    ./generate_workflows.sh -A "your_hpc_account" -b -GESC -c /path/to/RUNTESTS/directory

where:

    * ``-A`` is used to specify the HPC (slurm or PBS) account to use
    * ``-b|B`` indicates that the workflow should be built fresh (`-B` uses compute nodes for the build)
    * ``-GESC`` specifies that all of the GFS, GEFS, SFS, GCAFS cases should be run (this also influences the build flags to use)
    * ``-c`` tells the tool to append the rocotorun commands for each experiment to your crontab

More details on how to use the tool are provided by running ``generate_workflows.sh -h``.

Developers should be able to monitor the progress of their tests by using ``rocotostat`` on the generated XML file in the ``EXPDIR``.  Once the tests are complete, the output logs can be found in the ``logs`` subdirectory of each experiment directory.
Helper scripts to summarize the testing are available in `dev/ush/rocoto_helpers.sh <./dev/ush/rocoto_helpers.sh>`_.
The helper functions from the above scripts are available on the command-line by sourcing the `gw_setup.sh <./dev/ush/gw_setup.sh>`_ script.

Once the tests are setup and running, developers can use the command-line helper functions `gw_expstat` and `gw_cistat`.  More help is available by running these commands with the ``-h`` option.

When opening a pull request, developers should indicate which CI tests were run and on which platform(s).
They should report the results of the tests in the PR description.  Developers should include the output of the ``gw_cistat`` command for the tests they ran in the PR description.
E.g.
.. code-block:: bash

    gw_cistat -r /path/to/RUNTESTS/directory

----------------
Comparison Tools
----------------

There are several scripts to compare output between two experiments (e.g. control and test). See scripts under ``/test`` folder and read `README` there for information on how to use them.

.. _code-standards:

==============
Code standards
==============

All scripts should be in either bash or python 3.

We have adopted the `Google style guide <https://google.github.io/styleguide/shellguide.html>`_ for shell scripts and `PEP-8 <https://peps.python.org/pep-0008/>`_ for python. Python code should additionally have docstrings following `numpy style <https://numpydoc.readthedocs.io/en/latest/format.html#docstring-standard>`_.

All new and modified code is required to meet these standards. Automated GitHub Actions workflows run on pull requests to check both shell and Python code formatting and linting and report findings as review annotations.

---------------------------------
Shell Linting and Formatting (CI)
---------------------------------

Shell scripts are checked automatically on pull requests via GitHub Actions (``.github/workflows/bash_code_analysis.yaml``) using both ``shellcheck`` (static analysis) and ``shfmt`` (code formatting):

* **Static analysis (``shellcheck``):** Checks bash scripts for syntax issues, quoting bugs, and portability/style warnings using ``shellcheck --external-sources``.
* **Formatting (``shfmt``):** Enforces consistent shell indentation and spacing per ``.editorconfig`` (4-space indentation for ``*.sh``, ``*.bash``, and ``dev/jobs/*``; 2-space default otherwise; bash shell variant; indented switch cases; and spaces around redirects).

To check and format your shell scripts locally before submitting a pull request:

.. code-block:: bash

    shellcheck --external-sources path/to/script.sh
    shfmt -d path/to/script.sh

To apply ``shfmt`` formatting in place:

.. code-block:: bash

    shfmt -w path/to/script.sh

-----------------------------------
Python Linting and Formatting (CI)
-----------------------------------

Python files are checked automatically on pull requests via GitHub Actions (``.github/workflows/python_code_analysis.yaml``) using ``pycodestyle`` with the repository's ``.pycodestyle`` configuration file to enforce PEP-8 compliance.

To check your Python code locally before submitting a pull request:

.. code-block:: bash

    pycodestyle -v --config ./.pycodestyle ./

This command will recursively check all Python files in the current directory against our style configuration and provide verbose output about any issues found. You should resolve these issues before submitting a pull request.

For specific files or directories:

.. code-block:: bash

    pycodestyle -v --config ./.pycodestyle path/to/specific/file.py
    pycodestyle -v --config ./.pycodestyle path/to/directory/


.. _commit-standards:

======================
Pull request standards
======================

Pull requests should follow the pre-filled template provided when you open the PR. PR titles and descriptions become the commit message when the PR is squashed and merged, so we ask that they follow best practices for commit messages:

 * Limit the subject line (PR title) to 50 characters
 * Capitalize the subject line
 * Do not end the subject line with a period
 * Use the `imperative mood <https://en.wikipedia.org/wiki/Imperative_mood>`_ in the subject line
 * Use the body to explain what and why vs. how
 * The final line of the commit message should include tags to relevant issues (e.g. ``Refs: #217, #300``)

This list is a modified version of the one provided at https://chris.beams.io/posts/git-commit/ with a couple removed that are not relevant to GitHub PRs. That source also provides the motivation for making sure we have good commit messages.

Here is the example commit message from the article linked above; it includes descriptions of what would be in each part of the commit message for guidance:

::

   Summarize changes in around 50 characters or less

   More detailed explanatory text, if necessary. Wrap it to about 72
   characters or so. In some contexts, the first line is treated as the
   subject of the commit and the rest of the text as the body. The
   blank line separating the summary from the body is critical (unless
   you omit the body entirely); various tools like `log`, `shortlog`
   and `rebase` can get confused if you run the two together.

   Explain the problem that this commit is solving. Focus on why you
   are making this change as opposed to how (the code explains that).
   Are there side effects or other unintuitive consequences of this
   change? Here's the place to explain them.

   Further paragraphs come after blank lines.

    - Bullet points are okay, too

    - Typically a hyphen or asterisk is used for the bullet, preceded
      by a single space, with blank lines in between, but conventions
      vary here

   If you use an issue tracker, put references to them at the bottom,
   like this:

      Resolves: #123
      See also: #456, #789

A detailed commit message is very useful for documenting changes.

.. _sync:

==================================================
How to sync fork with the authoritative repository
==================================================

As development in the main authoritative repository moves forward you will need to sync your fork branches to stay up-to-date. Below is an example of how to sync your fork copy of a branch with the authoritative repository copy. The branch name for the example will be "feature/new_thing". Click `here <https://help.github.com/en/github/collaborating-with-issues-and-pull-requests/about-pull-requests/syncing-a-fork>`__ for documentation on syncing forks.

1. Clone your fork and checkout branch that needs syncing:

.. code-block:: bash

   git clone https://github.com/JoeSchmo-NOAA/global-workflow.git ./fork
   cd fork
   git checkout feature/my_new_thing

2. Add upstream info to your clone so it knows where to merge from. The term "upstream" refers to the authoritative repository from which the fork was created.

.. code-block:: bash

   git remote add upstream https://github.com/NOAA-EMC/global-workflow.git

3. Fetch upstream information into clone:

.. code-block:: bash

   git fetch upstream

Later on you can update your fork remote information by doing the following command:

.. code-block:: bash

   git remote update

4. Merge upstream ``feature/other_new_thing`` into your branch:

.. code-block:: bash

   git merge upstream/feature/other_new_thing

5. Resolve any conflicts and perform any needed "add"s or "commit"s for conflict resolution.

6. Push the merged copy back up to your fork (origin):

.. code-block:: bash

   git push origin feature/my_new_thing

Done!

Moving forward you'll want to perform the "remote update" command regularly to update the metadata for the remote/upstream repository in your fork (e.g. pull in metadata for branches made in auth repo after you forked it).

.. code-block:: bash

   git remote update
