const [contractAddress, contractName] = ['SP3R4MHK99JAAM0N3T0CBZRZVSVQFG1N75DQ08JSD', 'nakamoto']

import util from 'util'
import fs from 'fs'
import path from 'path'
import { cvToHex, hexToCV, cvToValue } from '@stacks/transactions'

const hiroAPIUrl = `https://api.mainnet.hiro.so/extended/v1/contract/${contractAddress}.${contractName}/events`
const kMaxRetryTimes = 60
const kWaitToRetrySeconds = 10000
const kPageSize = 50

let addressDict = {}

async function logResult() {
  const filePath = path.join('./snapshot_sip10', `${contractName}.txt`)
  if (!fs.existsSync(filePath)) {
    fs.mkdirSync('./snapshot_sip10', { recursive: true })
    fs.writeFileSync(filePath, '')
  }
  const set = new Set()
  for (const addr of Object.keys(addressDict)) {
    if (!(addr.includes('.'))) {
      set.add(addr)
    }
  }
  fs.writeFileSync(filePath, [...set].join('\n'), 'utf8')
  console.log(`✓ ${contractName}.txt Updated`)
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

function statTx(cLog) {
  const v = cvToValue(hexToCV(cLog.hex))
  if (v.sender) {
    addressDict[v.sender.value] = true
  }
  if (v.recipient) {
    addressDict[v.recipient.value] = true
  }
}

async function traverseTokenEvents(endBlock) {
  for (let page = 0; ; ++page) {
    console.log('page', page)
    let retryTimes = 0
    while (true) {
      try {
        const fullUrl = `${hiroAPIUrl}?offset=${page*kPageSize}&limit=${kPageSize}`
        // console.log('fullUrl', fullUrl)
        const res = await fetch(fullUrl)
        if (res.status == 200) {
          const rsp = await res.json()
          for (const item of rsp.results) {
              statTx(item.contract_log.value)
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
