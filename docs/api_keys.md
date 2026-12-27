# yaai - ABAP AI tools - API Keys

API keys are required to authenticate requests to external AI services (such as OpenAI). The yaai ABAP AI tools provide a simple, optional mechanism for storing and retrieving API keys, but **do not offer a secure storage solution**. It is the responsibility of the user to implement a secure key management approach suitable for their environment.

The yaai ABAP AI tools also support reading API keys from the user's local environment variables. This approach helps you avoid storing API keys on the server.

## Basic API Key Management

### Using the class ycl_aai_api_key

The class `ycl_aai_api_key` provides basic methods to manage API keys in the database table `yaai_api_key`. The API key is stored in Base64-encoded form, but this is **not** secure.

#### Methods

- `create( i_id, i_api_key )`: Stores a new API key for the given API identifier (e.g., 'OPENAI').
- `read( i_id )`: Retrieves the API key for the given identifier.
- `delete( i_id )`: Deletes the API key for the given identifier.

Example usage:

```abap
DATA(lo_key) = NEW ycl_aai_api_key( ).

" Create 
lo_key->create( i_id = 'OPENAI' i_api_key = 'sk-...' ).

" Read
DATA(l_api_key) = lo_key->read( i_id = 'OPENAI' ).

" Delete
lo_key->delete( i_id = 'OPENAI' ).
```

### Using the class ycl_aai_api_key_env

The class `ycl_aai_api_key_env` allows you to use API keys stored as environment variables on your local PC.

<img src="images/abap_ai_api_key_env.png" alt="API Key Enviroment Variable" height="200px">

#### Methods

```abap
DATA(lo_key) = NEW ycl_aai_api_key_env( ).

" Read
DATA(l_api_key) = lo_key->read( i_id = 'OPENAI_API_KEY' ).
```

When you read the key yourself, as in the example above, the environment variable can have any name. If you pass only the object to the connection (`i_o_api_key`), the connection reads the key using the API name, so the environment variable must have the same name as the API (e.g. `OPENAI`).

**Note:** This class reads the environment variable through the SAP GUI. It cannot be used without it, for example in asynchronous chats or background jobs.

### Using a custom API Key Management class

You can create your own API key management solution by implementing the methods defined in the `yif_aai_api_key` interface.

## OAuth Client Secret

OAuth is optional. APIs that require it, such as SAP AI Core, use the client ID and client secret stored in the table `YAAI_OAUTH`. The same disclaimer applies here: ABAP AI tools **do not offer a secure storage solution** for the client secret.

- The client secret is stored in Base64-encoded form (prefix `base64:`) when it is saved in the ABAP AI tools Cockpit. This is **not** secure, because anyone can decode it.
- A client secret entered directly in the table is plain text. It can be used as it is, the prefix is not required.
- Restrict the access to the table `YAAI_OAUTH` to the users who maintain the API settings.
- The Cockpit displays the stored client secret masked: `***` followed by its last 4 characters, or only `***` if it is shorter than 16 characters. Leave the field unchanged to keep the stored value. If you change the client ID or the OAuth URL, you must enter the client secret again.

## Integration with Connection Object

When you instantiate a `ycl_aai_conn` connection object with an API name, it will automatically attempt to retrieve the API key using `ycl_aai_api_key`. You can also set the API key manually if you use a different storage mechanism.

```abap
DATA(lo_connection) = NEW ycl_aai_conn( i_api = 'OPENAI' ).
```

Repeating the previous example, but this time using the ABAP AI tools constants instead of hardcoded values.

```abap
DATA(lo_connection) = NEW ycl_aai_conn( i_api = yif_aai_const=>c_openai ).
```

You can implement your own version of the `yif_aai_api_key` interface. After creating a class that implements the interface `yif_aai_api_key`, pass an instance of your custom class to the ABAP AI tools Connection object. The connection object will then automatically use your implementation to retrieve the API key, allowing you to integrate with secure storage or other key management systems as needed.

```abap
"Instantiate your custom API key management class, for example a class named 'ycl_aai_my_custom_api_key', and pass it to the connection object as follows:
DATA(lo_key) = NEW ycl_aai_my_custom_api_key( ).

"The API name is required: the connection uses it to read the API key
DATA(lo_connection) = NEW ycl_aai_conn( i_api = yif_aai_const=>c_openai ).

lo_connection->set_api_key( i_o_api_key = lo_key ).
```