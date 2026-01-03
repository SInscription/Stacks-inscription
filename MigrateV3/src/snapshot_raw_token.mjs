const contractAddress = 'SP1BMZTS416A3VTMN0SYTRMEJSCHW75RRAKXWF4DZ.inscription'

import util from 'util'
import fs from 'fs'
import path from 'path'
import { cvToHex, hexToCV, cvToValue } from '@stacks/transactions'

const hiroAPIUrl = `https://api.mainnet.hiro.so/extended/v1/contract/${contractAddress}/events`
const kMaxRetryTimes = 60
const kWaitToRetrySeconds = 10000
const kPageSize = 50

let tick2AddressDict = {}

async function mergeTickAddresses(tick, tick2AddressDict) {
  const filePath = path.join('./snapshot_raw', `${tick}.txt`)
  if (!fs.existsSync(filePath)) {
    fs.mkdirSync('./snapshot_raw', { recursive: true })
    fs.writeFileSync(filePath, '')
  }
  let existing = fs.readFileSync(filePath, 'utf8')
    .split('\n')
    .map(x => x.trim())
    .filter(Boolean)
  const set = new Set(existing)
  const dict = tick2AddressDict[tick] || {}
  for (const addr of Object.keys(dict)) {
    if (!(addr.includes('.'))) {
      set.add(addr)
    }
  }
  fs.writeFileSync(filePath, [...set].join('\n'), 'utf8')
  console.log(`✓ ${tick}.txt Updated`)
}

async function logResult() {
  for (const tick of Object.keys(tick2AddressDict)) {
    mergeTickAddresses(tick, tick2AddressDict)
  }
}

async function retryWithLog(tip, retryTimes, maxRetryTimes, waitSeconds) {
  console.log(tip)
  if (retryTimes > maxRetryTimes) {
    console.log('Retry max times, quit')
    logResult()
    exit(-1)
  }
  await new Promise(r => setTimeout(r, waitSeconds));
}

function statTx(cLog, flag) { // 1 mint, 2 transfer
  const v = cvToValue(hexToCV(cLog.hex))
  const tick = v.tick.value
  if (!tick2AddressDict[tick]) {
    tick2AddressDict[tick] = {}
  }
  if (flag == 1) {
    tick2AddressDict[tick][v.caller.value] = true
  } else if (flag == 2) {
    tick2AddressDict[tick][v.sender.value] = true
    tick2AddressDict[tick][v.receiver.value] = true
  }
  // console.log(util.inspect(rsp, { depth: null, colors: true }))
}

async function traverseTokenEvents(endBlock) {
  for (let page = 0; ; ++page) {
    console.log('page', page)
    let retryTimes = 0
    while (true) {
      try {
        const res = await fetch(`${hiroAPIUrl}?offset=${page*kPageSize}&limit=${kPageSize}`)
        if (res.status == 200) {
          const rsp = await res.json()
          for (const item of rsp.results) {
            const repr = item.contract_log.value.repr
            if (repr.indexOf('mint-stx10') != -1) {
              statTx(item.contract_log.value, 1)
            } else if (repr.indexOf('transfer-stx10') != -1) {
              statTx(item.contract_log.value, 2)
            }
          }
          if (rsp.results.length < kPageSize) {
            logResult()
            return
          } else {
            break
          }
        } else {
          await retryWithLog(`traverseTokenEvents error: status:${res.status}`, ++retryTimes, kMaxRetryTimes, kWaitToRetrySeconds)
        }
      } catch (err) {
        console.log('err2', err)
        await retryWithLog(`traverseTokenEvents error: error:${JSON.stringify(err)}`, ++retryTimes, kMaxRetryTimes, kWaitToRetrySeconds)
      }
    }
  }
}

traverseTokenEvents()
