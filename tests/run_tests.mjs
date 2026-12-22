import 'fake-indexeddb/auto';
import { run as runDomainTests } from './Domain/DomainTests.res.mjs';
import { run as runStorageTests } from './Infrastructure/StorageTests.res.mjs';
import { run as runSyncPhase1Tests } from './Sync/SyncPhase1Tests.res.mjs';
import { run as runSyncPhase2Tests } from './Sync/SyncPhase2Tests.res.mjs';
import { run as runSyncPhase3Tests } from './Sync/SyncPhase3Tests.res.mjs';
import { run as runSyncPhase4Tests } from './Sync/SyncPhase4Tests.res.mjs';
import { run as runLocalMutationTests } from './Sync/LocalMutationTests.res.mjs';
import { run as runSyncPhase5Tests } from './Sync/SyncPhase5Tests.res.mjs';
import { run as runSyncPhase6Tests } from './Sync/SyncPhase6Tests.res.mjs';
import { run as runMobileAdapterTests } from './Mobile/AdapterTests.res.mjs';

console.log('--- yatl Domain Tests ---');
const domainRes = runDomainTests();

console.log('\n--- yatl IndexedDB Storage Tests ---');
const storageRes = await runStorageTests();

console.log('\n--- yatl Sync Phase 1 Tests ---');
const sync1Res = await runSyncPhase1Tests();

console.log('\n--- yatl Sync Phase 2 Tests ---');
const sync2Res = await runSyncPhase2Tests();

console.log('\n--- yatl Sync Phase 3 Tests ---');
const sync3Res = await runSyncPhase3Tests();

console.log('\n--- yatl Sync Phase 4 Tests ---');
const sync4Res = await runSyncPhase4Tests();

console.log('\n--- yatl App Local Mutation Journal Tests ---');
const localMutationRes = await runLocalMutationTests();

console.log('\n--- yatl Sync Phase 5 Tests ---');
const sync5Res = await runSyncPhase5Tests();

console.log('\n--- yatl Mobile Adapter Tests ---');
const mobileRes = await runMobileAdapterTests();

console.log('\n--- yatl Sync Phase 6 Tests ---');
const sync6Res = await runSyncPhase6Tests();

const totalPassed =
  domainRes.passed + storageRes.passed + sync1Res.passed + sync2Res.passed + sync3Res.passed + sync4Res.passed + localMutationRes.passed + sync5Res.passed + mobileRes.passed + sync6Res.passed;
const totalFailed =
  domainRes.failed + storageRes.failed + sync1Res.failed + sync2Res.failed + sync3Res.failed + sync4Res.failed + localMutationRes.failed + sync5Res.failed + mobileRes.failed + sync6Res.failed;
console.log(`\nSummary: ${totalPassed} passed, ${totalFailed} failed`);
if (totalFailed > 0) {
  process.exit(1);
}
