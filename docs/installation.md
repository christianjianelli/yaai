# yaai - ABAP AI tools - Installation
You can install the ABAP AI tools into your SAP system using abapGit. 

  **Disclaimer:** ABAP AI tools is released under the MIT License. It is provided "as is", without warranty of any kind, express or implied. This means you use these tools at your own risk, and the authors are not liable for any damages or issues arising from their use.

## Prerequisites
 - **ABAP 7.52+**: You need an SAP system running ABAP version 7.52 or higher.
 - **abapGit**: Ensure that `abapGit` is installed and configured in your ABAP system. If not, you can find the latest version and installation instructions on the official abapGit website: https://docs.abapgit.org/
 - **Developer Access**: You need appropriate developer authorizations in your ABAP system to import objects.

## Installation Steps
1 - **Open abapGit**: In your SAP GUI, execute transaction `ZABAPGIT` (or the equivalent transaction code you have set up for abapGit).

2 - **Add Online Repository**:
  - Click on the `+` button (Add Online Repo) or select "New Online" from the menu.

3 - **Enter Repository URL**:
  - In the "URL" field, paste the URL of this GitHub repository: `https://github.com/christianjianelli/yaai.git`
  - For the **Package**, we recommend creating a new package called `YAAI`. Remember to assign it to a transport request if necessary.
  - Click "OK" or press Enter.

4 - **Clone Repository**:
  - `abapGit` will display the repository details. Review the objects that will be imported.
  - Click the "Clone" button (often represented by a green download icon).

5 - **Activate Objects**:
  - Once the cloning process is complete, `abapGit` will list the imported objects.
  - Activate any inactive objects if prompted.

6 - **Verify Installation**:
  - After the installation, all the `ABAP AI tools` objects (interfaces, classes, etc.) will be available in your specified package. You can verify this by checking transaction `SE80` for the package you used.

7 - **Basic Setup**:
  - Open the class `ycl_aai_basic_setup` in Eclipse and run it (press F9). This will populate the `YAAI_API`, `YAAI_MODEL`, and `YAAI_TOOL` tables.

You have now successfully installed the `ABAP AI tools!`

## Authorizations
The REST services (`/sap/yaai/`), which are used by the Cockpit and by web applications, require the authorization object `YAAI_REST`:

| Activity | Needed for |
|---|---|
| 01 | Create, including sending chat messages |
| 02 | Change and delete, including approving tool calls and cancelling tasks |
| 03 | Display |

Users who chat through the REST services need all three activities. These activities also allow changes to the configuration, such as agents, tools and APIs.

The MCP services require the authorization object `YAAI_MCP` instead.

### Chats, async tasks and logs of other users
By default, the lists of chats, async tasks and logs contain only the user's own data. To see the data of another user, the username must be informed in the filter. Without further configuration, every user with activity 03 can do this, and can also open a single chat (including its tool approvals), async task or log message of another user by its ID.

Optionally, this access can be controlled with your own authorization object:

1. Create an authorization object with the fields `USER` and `ACTVT` (transaction SU21).
2. Create the parameter `YAAI_CHAT_AUTH_OBJ` (type `P`) in transaction STVARV, with the name of the authorization object as value.
3. Assign the authorization with activity 03 and, in the field `USER`, the users whose data can be displayed (`*` for all users).

Users can always see their own data, even without this authorization. Chats can only be blocked, released or deleted, and tasks cancelled, by their own user.
