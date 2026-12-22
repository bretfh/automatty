"""Real graphical client, two private servers, real mouse input on a private Wayland compositor."""
from contextlib import contextmanager
import json
import os
from pathlib import Path
import runpy
import shutil
import socket
import subprocess as sp
import sys
import time

repo = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(repo / "tools"))
import lab

binary = Path(sys.argv[1]).resolve()
out = binary.parent / "captures"
out.mkdir(exist_ok=True)
extra = {k:v for k,v in os.environ.items()
         if k.startswith(("GUIX_", "VK_", "XDG_DATA", "FONTCONFIG_", "MESA_"))}


def incompatible_server(root, env):
    """An older daemon can answer health probes without supporting desktop."""
    path = str(root/"legacy.sock")
    with socket.socket(socket.AF_UNIX) as listener:
        listener.bind(path)
        listener.listen()
        listener.settimeout(5)
        with sp.Popen([binary,"desktop","unwanted"], env=dict(env,ATTY_SOCKET=path),
                      cwd=root, stdout=sp.PIPE, stderr=sp.PIPE) as client:
            try:
                while True:
                    connection,_=listener.accept()
                    with connection:
                        connection.settimeout(4)
                        with connection.makefile("rb") as stream:
                            request=stream.read(int(stream.readline()))
                            if request==b"(:KNOCK)":
                                response=b'(:HERE "legacy" :ONE-SERVER "old")'
                                connection.sendall(str(len(response)).encode()+b"\n"+response)
                                continue
                            assert request==b"(:DESKTOP)",request
                            connection.shutdown(socket.SHUT_WR)
                            assert stream.read()==b"", "client sent :open without desktop support"
                            break
                _,errors=client.communicate(timeout=4)
                assert client.returncode and b"did not confirm desktop support" in errors,errors
            finally:
                if client.poll() is None:
                    client.kill()


@contextmanager
def display(root, env):
    keep_pointer = runpy.run_path(str(Path(os.environ["LGE_ROOT"])/"test/native-wayland.py"))["keep_pointer"]
    config = root/"sway.conf"
    config.write_text("xwayland disable\ndefault_border none\nseat seat0 fallback true\n"
                      "seat seat0 attach *\noutput * mode 1360x800\n")
    env.update(WLR_BACKENDS="headless", WLR_RENDERER="pixman", WLR_LIBINPUT_NO_DEVICES="1",
               WLR_HEADLESS_OUTPUTS="1", SDL_VIDEO_DRIVER="wayland", SDL_AUDIO_DRIVER="dummy",
               MESA_SHADER_CACHE_DISABLE="true")
    compositor = sp.Popen(["sway", "-c", config], env=env)
    try:
        for _ in range(150):
            ipc = next(root.glob("sway-ipc.*.sock"), None)
            wl = next((f for f in root.glob("wayland-*") if f.is_socket()), None)
            if ipc and wl:
                break
            assert compositor.poll() is None
            time.sleep(.04)
        else:
            raise RuntimeError("Private compositor did not start")
        env.update(SWAYSOCK=str(ipc), WAYLAND_DISPLAY=wl.name)
        with socket.socket(socket.AF_UNIX) as seat:
            keep_pointer(seat, wl)
            keyboard = sp.Popen(["wtype", "-s", "260000"], env=env)
            try:
                yield
            finally:
                keyboard.terminate()
                keyboard.wait(5)
    finally:
        compositor.terminate()
        compositor.wait(10)


with lab.lab(binary, extra) as (root, env, cli), display(root, env):
    incompatible_server(root, env)
    log = out / "workspace.jsonl"
    def command(*args):
        return sp.check_output(args,env=env,cwd=root,timeout=10).decode().strip()
    def click(px,py,scroll=0):
        command("wlrctl","pointer","move","-4000","-4000")
        command("wlrctl","pointer","move",str(px),str(py))
        if scroll:
            command("wlrctl","pointer","scroll",str(scroll*15),"0")
        else:
            command("wlrctl","pointer","click")
    history=[]
    def control(role,name=None):
        def find(state):
            return next((c for c in state["controls"] if c["role"]==role and
                         c["enabled"] and (name is None or c["name"]==name)),None)
        state=wait(find)
        left,top,right,bottom=find(state)["bounds"]
        assert left<right and top<bottom
        click((left+right)//2,(top+bottom)//2)
    def snapshot(name):
        time.sleep(.3)
        state=wait(lambda s:s.get("controls"))
        history.append(dict(Action=name, Session=state["session"],
                            Window=next(x["name"] for x in state["windows"] if x["selected"]),
                            Focus=next((p["name"] for p in state["panes"] if p["focus"]),"-"),
                            Controls=sum(c["enabled"] for c in state["controls"]),
                            Frame=state["frame"], Scroll=state["scroll"]))
        (out/"steps.json").write_text(json.dumps(history))
        command("grim",str(out / (name+".png")))
    def wait(predicate):
        deadline=time.monotonic()+5
        while time.monotonic()<deadline:
            assert process.poll() is None, process.returncode
            lines=log.read_text().splitlines()
            if lines and lines[-1].endswith("}"):
                state=json.loads(lines[-1])
                if predicate(state):
                    return state
            time.sleep(.04)
        raise RuntimeError(("Did not reach expected workspace",log.read_text()[-700:]))
    def assert_fit(state):
        panes=state["panes"]
        assert all("content" in p for p in panes)
        assert max(p["content"][3] for p in panes)==state["height"]-43
        assert max(p["content"][2] for p in panes)==state["width"]-9
        for p in panes:
            x,y,r,b=p["content"]
            assert x<r and y<b and y>=82 and b<state["height"]-34
            assert r<=state["width"]
            for other in panes:
                if other is p: continue
                u,v,t,f=other["content"]
                assert x>=t or r<=u or y>=f or b<=v
    def panel(kind, query=None):
        def shown(state):
            data=state.get("panel") or {}
            return data.get("kind")==kind and (query is None or data.get("query")==query)
        state=wait(shown)
        if kind=="review":
            buttons = [c for c in state["controls"] if c["role"]=="choice"]
            assert {c["name"] for c in buttons}=={"Yes","No"}
            assert not any(c["role"] in ("focus","send") and c["enabled"] for c in state["controls"])
            for c in buttons:
                left,top,right,bottom=c["bounds"]
                assert 228<=left<right<=state["width"] and 48<top<bottom<state["height"]-92
        else:
            assert_fit(state)
        return state
    def resize(w,h):
        command("swaymsg","-q","output","HEADLESS-1","mode",f"{w}x{h}")
        wait(lambda s:s["width"]==w and s["height"]==h)
        time.sleep(.25)
        state=wait(lambda s:s["width"]==w and s["height"]==h)
        assert_fit(state)
        return state
    def type_text(text):
        command("wtype","-d","26",text)
    # Launch a copy on its own, away from any previous build products.
    client = shutil.copy2(binary, root/"desktop-client")
    with log.open("w") as trace, sp.Popen([client,"-L","west","desktop","checkout"],
                env=dict(env,ATTY_DESKTOP_TRACE="1"),cwd=root,stdout=trace) as process:
        try:
            wait(lambda s: len(s["panes"])==2 and s["session"]=="checkout")
            resize(1360,800)
            snapshot("workspace")
            original=wait(lambda s:s["width"]==1360)["panes"]
            control("keys")
            assert panel("help")["panes"]==original
            control("result","Leave and come back")
            wait(lambda s:s["panel"]["detail"]["title"]=="Leave and come back")
            snapshot("help")
            type_text("split")
            assert panel("help","split")["panes"]==original
            control("clear")
            panel("help","")
            control("command")
            assert panel("commands")["panes"]==original
            type_text("zoom pane")
            state=panel("commands","zoom pane")
            assert state["panel"]["items"][0]["name"]=="zoom pane"
            snapshot("commands")
            control("accept")
            wait(lambda s:not s["overlay"] and len(s["panes"])==1)
            command("wtype","-M","ctrl","-k","b","-m","ctrl","-k","z")
            wait(lambda s:len(s["panes"])==2)
            control("search")
            type_text("a")
            state=panel("find","a")
            assert state["panel"]["total"]>1
            snapshot("find")
            old=state["panel"]["selected"]
            control("older")
            wait(lambda s:s["panel"]["selected"]==old-1)
            click(540,400,1)
            wait(lambda s:s["panel"]["selected"]==old)
            click(140,200,-1)
            wait(lambda s:s["panel"]["selected"]==old-1)
            command("wtype","-k","Escape")
            wait(lambda s:not s["overlay"])
            control("command")
            panel("commands")
            type_text("switchboard")
            panel("commands","switchboard")
            control("accept")
            assert panel("board")["panes"]==original
            control("board-pane","Release bot")
            wait(lambda s:s["panel"]["items"][s["panel"]["selected"]]["name"]=="Release bot")
            snapshot("switchboard")
            control("board-action")
            panel("review")
            control("close")
            panel("board")
            control("filter")
            type_text("Canary")
            assert len(panel("board","Canary")["panel"]["items"])==1
            control("open")
            wait(lambda s:not s["overlay"] and s["panes"][1]["focus"])
            control("board")
            panel("board")
            control("pick","Canary")
            wait(lambda s:any(it.get("picked") for it in s["panel"]["items"]))
            control("board-action")
            wait(lambda s:s["panel"].get("composing"))
            control("cancel")
            wait(lambda s:not s["panel"].get("composing"))
            control("panel-close")
            wait(lambda s:not s["overlay"])
            control("focus","Preflight")
            wait(lambda s:s["panes"][0]["focus"])
            big=resize(2560,1440)
            assert big["rows"]==66 and big["panes"][0]["h"]==65
            snapshot("large")
            control("keys")
            assert panel("help")["panes"]==big["panes"]
            snapshot("large-help")
            control("link","show-queue")
            wait(lambda s:s["panel"].get("back"))
            control("back")
            wait(lambda s:not s["panel"].get("back"))
            control("search")
            panel("find")
            control("keys")
            panel("help")
            control("return")
            wait(lambda s:not s["overlay"])
            command("wtype","-M","ctrl","-k","equal","-m","ctrl")
            zoomed=wait(lambda s:s["rows"]<big["rows"])
            assert_fit(zoomed)
            command("wtype","-M","ctrl","-k","0","-m","ctrl")
            wait(lambda s:s["rows"]==big["rows"])
            resize(1360,800)
            control("keys")
            panel("help")
            control("focus","Canary")
            wait(lambda s:not s["overlay"] and s["panes"][1]["focus"])
            control("tab","approval")
            wait(lambda s:s["windows"][1]["selected"])
            snapshot("tab")
            control("session","payments")
            wait(lambda s:s["session"]=="payments")
            control("session","checkout")
            wait(lambda s:s["session"]=="checkout")
            control("tab","release")
            wait(lambda s:s["windows"][0]["selected"])
            control("review")
            wait(lambda s:s["overlay"])
            wait(lambda s:s["review"] and len(s["review"]["choices"])==2)
            control("choice","No")
            wait(lambda s:s["review"] and s["review"]["selected"]==2)
            snapshot("review")
            command("swaymsg","-q","output","HEADLESS-1","mode","540x320")
            tiny=wait(lambda s:s["width"]==540)
            assert not any(c["role"] in ("send","choice") for c in tiny["controls"])
            command("wtype","-k","Return")
            time.sleep(.15)
            assert not (root/"promote.choice").exists()
            command("swaymsg","-q","output","HEADLESS-1","mode","1360x800")
            wait(lambda s:s["width"]==1360 and s["review"])
            command("wtype","-k","Escape")
            wait(lambda s:not s["overlay"])
            control("agent","Release bot")
            wait(lambda s:s["review"] and s["review"]["selected"] is None)
            assert not (root/"promote.choice").exists()
            control("close")
            wait(lambda s:not s["overlay"])
            control("collapse")
            expanded=wait(lambda s:s["panes"][1]["x"]>65)
            snapshot("collapsed")
            control("expand")
            wait(lambda s:s["panes"][1]["x"]<65)
            control("new")
            state=wait(lambda s:len(s["windows"])==3)
            index=next(i for i,w in enumerate(state["windows"],1) if w["selected"])
            target=f"checkout:{index}.1"
            time.sleep(.3)
            type_text("echo native-$((900 + 24))")
            command("wtype","-k","Return")
            time.sleep(.4)
            assert b"native-924" in cli("-L","west","read-pane",target)
            control("keys")
            live=panel("help")
            cli("-L","west","send-keys",target,
                r"printf '\033[999;1H\033[42m live-%s \033[0m' $((40 + 2))","RET")
            for _ in range(30):
                if b"live-42" in cli("-L","west","read-pane",target): break
                time.sleep(.05)
            else: raise AssertionError("Shell did not update under Help")
            assert panel("help")["panes"]==live["panes"]
            snapshot("last-row")
            control("panel-close")
            wait(lambda s:not s["overlay"])
            control("split")
            wait(lambda s:len(s["panes"])==2)
            control("command")
            panel("commands")
            type_text("split below")
            panel("commands","split below")
            control("accept")
            split=wait(lambda s:not s["overlay"] and len(s["panes"])==3)
            assert_fit(split)
            snapshot("nested")
            resize(800,500)
            wait(lambda s:s["panes"][1]["x"]<50)
            snapshot("small")
            control("expand")
            wait(lambda s:any(c["role"]=="session" for c in s["controls"]))
            control("collapse")
            wait(lambda s:any(c["role"]=="expand" for c in s["controls"]))
            for i in range(11):
                cli("-L","west","agent","spawn",f"build-{i:02d}","--","/bin/sh")
            control("expand")
            wait(lambda s:len(s["sessions"])==13 and any(c["role"]=="session" for c in s["controls"]))
            click(73,251,8)
            end=wait(lambda s:s["scroll"]>0 and any(c["role"]=="agent" for c in s["controls"]))
            assert end["session"]=="checkout"
            snapshot("scroll")
            control("keys")
            panel("help")
            snapshot("small-help")
            resize(540,320)
            snapshot("minimum")
            click(104,223,2)
            wait(lambda s:s.get("article_offset",0)>0)
            snapshot("article")
            resize(800,500)
            command("wtype","-k","Escape")
            wait(lambda s:not s["overlay"])
            control("agent","Release bot")
            control("choice","No")
            control("send")
            for attempt in range(60):
                if (root/"promote.choice").exists(): break
                time.sleep(.05)
            assert (root/"promote.choice").read_bytes()==b"2"
            assert not (root/"route.choice").exists()
            if wait(lambda s:all(a["state"]!="blocked" for a in s["agents"]))["overlay"]:
                command("wtype","-k","Escape")
                wait(lambda s:not s["overlay"])
            command("wtype","-M","ctrl","-k","b","-m","ctrl","-k","d")
            assert process.wait(6)==0
            result=cli("-L","west","read-pane",target,"200","--plain")
            assert b"native-924" in result, (target,result[-200:])
            print("PASS desktop panels, switchboard, search wheel, live output, nested splits, resize, zoom, focus, tabs, sessions, review and detach")
        finally:
            if process.poll() is None:
                process.kill()
                process.wait(6)
