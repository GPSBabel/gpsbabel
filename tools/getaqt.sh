#!/bin/bash -e

# For Qt 6.12 we need https://github.com/miurahr/aqtinstall/pull/1048 which has been merged but hasn't been released yet.
pip3 install git+https://github.com/miurahr/aqtinstall.git@8e4ea786f8a4f9dc578516738a137dec80a0362c
