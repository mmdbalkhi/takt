import 'fake-indexeddb/auto';
import { run as runDomainTests } from './Domain/DomainTests.res.mjs';
import { run as runStorageTests } from './Infrastructure/StorageTests.res.mjs';

console.log('--- Takt Domain Tests ---');
const domainRes = runDomainTests();

console.log('\n--- Takt IndexedDB Storage Tests ---');
const storageRes = await runStorageTests();

const totalPassed = domainRes.passed + storageRes.passed;
const totalFailed = domainRes.failed + storageRes.failed;

console.log(`\nSummary: ${totalPassed} passed, ${totalFailed} failed`);
if (totalFailed > 0) {
  process.exit(1);
}
