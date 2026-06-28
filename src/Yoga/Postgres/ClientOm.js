const transactionConnections = new WeakSet();

const transactionFailure = Symbol("Yoga.Postgres.transactionFailure");

export const transactionErrorImpl = (failure) => {
  const error = new Error("Yoga.Postgres transaction aborted");
  error[transactionFailure] = failure;
  return error;
};

export const transactionFailureImpl = (error) =>
  error?.[transactionFailure] ?? null;

export const txToConnection = (transaction) => {
  const connection = transaction._sql ?? transaction;
  transactionConnections.add(connection);
  return connection;
};

export const isTransactionConnection = (connection) =>
  transactionConnections.has(connection);
