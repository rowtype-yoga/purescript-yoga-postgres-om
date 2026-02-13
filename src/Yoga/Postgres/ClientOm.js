export const txToConnection = (tx) => tx._sql || tx._reserved || tx;
