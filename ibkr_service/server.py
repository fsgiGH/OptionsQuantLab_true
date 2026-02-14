import asyncio
asyncio.set_event_loop_policy(asyncio.WindowsSelectorEventLoopPolicy())

from fastapi import FastAPI
from ib_insync import IB, Stock
import threading

app = FastAPI()
ib = IB()

def connect_ib():
    # Connessione sincrona, sicura su Windows
    ib.connect('127.0.0.1', 7497, clientId=1)

@app.on_event("startup")
async def startup_event():
    # Avvia la connessione in un thread separato
    thread = threading.Thread(target=connect_ib)
    thread.start()
    # Attendi che la connessione sia stabilita
    while not ib.isConnected():
        await asyncio.sleep(0.1)

@app.get("/market/stock")
async def stock(symbol: str):
    contract = Stock(symbol, 'SMART', 'USD')
    ib.qualifyContracts(contract)
    ticker = ib.reqMktData(contract, '', False, False)
    await asyncio.sleep(1)
    return {
        "symbol": symbol,
        "bid": ticker.bid,
        "ask": ticker.ask,
        "last": ticker.last,
        "close": ticker.close
    }
