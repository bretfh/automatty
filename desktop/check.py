"""Real graphical client, two private servers, real mouse input on a private Wayland compositor."""
from contextlib import contextmanager
import json
import tempfile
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
out = repo / "dist/desktop/captures"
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
    def drag(px,py,dx,dy):
        command("wlrctl","pointer","move","-4000","-4000")
        command("wlrctl","pointer","move",str(px),str(py))
        command("swaymsg","-q","seat","seat0","cursor","press","button1")
        command("wlrctl","pointer","move",str(dx),str(dy))
        command("swaymsg","-q","seat","seat0","cursor","release","button1")
    history=[]
    def control(role,name=None):
        def find(state):
            return next((c for c in state["controls"] if c["role"]==role and
                         c["enabled"] and (name is None or c["name"]==name)),None)
        state=wait(find)
        left,top,right,bottom=find(state)["bounds"]
        assert left<right and top<bottom
        click((left+right)//2,(top+bottom)//2)
    def bounds(role, name=None):
        def find(state):
            return next((c["bounds"] for c in state["controls"] if c["role"]==role and
                         (name is None or c["name"]==name)),None)
        return find(wait(find))
    def compositor_pixels(state):
        data=sp.check_output(["grim","-t","ppm","-"],env=env,cwd=root,timeout=10)
        magic,size,maximum,pixels=data.split(b"\n",3)
        assert magic==b"P6" and maximum==b"255"
        assert tuple(map(int,size.split()))==(state["width"],state["height"])
        return pixels
    def check_shell_and_focus():
        # Exercise the actual automatic-color decision at the PTY, before
        # the separate palette test which sends explicit escapes.
        cli("-L","quiet","send-keys","work:1.1",
            "printf 'XXXXXXXXXX\\n' | rg 'X+'; test -z \"$NO_COLOR\" && echo color-$((9+8))","RET")
        for _ in range(50):
            if b"color-17" in cli("-L","quiet","read-pane","work:1.1"):
                break
            time.sleep(.05)
        else:
            raise AssertionError("Noninteractive launcher disabled color in the graphical shell")
        def observe(focused):
            time.sleep(.25)
            state=wait(lambda s:bool(s.get("window_focused"))==focused
                       and s.get("cursor") and s["cursor"][2] and s["width"]==1360)
            pane=state["panes"][0]
            x,y,r,b=pane["content"]
            row,col,_,style=state["cursor"]
            assert style in ("block","blinking-block")
            dx,dy=(r-x)/pane["w"],(b-y)/pane["h"]
            cx=int(x+(col-pane["x"]+.5)*dx)
            cy=int(y+(row-pane["y"]+.5)*dy)
            pixels=compositor_pixels(state)
            start=3*(cy*state["width"]+cx)
            color=pixels[start:start+3].hex()
            assert color==("69dbb0" if focused else "0e1219"),(focused,color,cx,cy)
            if focused:
                red=bytes.fromhex(state["palette"][1].lstrip("#"))
                assert any(red in pixels[3*(line*state["width"]+x):3*(line*state["width"]+r)]
                           for line in range(y,b)), "rg match wasn't red"
        observe(True)
        # Let a second Wayland window take focus without obscuring the
        # first shell's cursor. The original PTY remains idle throughout.
        with sp.Popen([client,"-L","quiet","desktop","other"],env=env,cwd=root) as other:
            try:
                wait(lambda s:not s.get("window_focused"))
                command("swaymsg","-q",f"[pid={other.pid}]","floating enable, resize set 560 350, move position 760 420")
                observe(False)
                command("swaymsg","-q",f"[pid={other.pid}]","kill")
                assert other.wait(6)==0
            finally:
                if other.poll() is None:
                    other.kill()
                    other.wait(5)
        observe(True)
        # Initial tiling of the second client may fold the sidebar.
        if any(c["role"]=="expand" for c in wait(lambda s:s["controls"])["controls"]):
            control("expand")
            wait(lambda s:any(c["role"]=="collapse" for c in s["controls"]))
        print("PASS automatic shell color and solid / outline / solid block on Wayland focus changes")

    def check_colors(target):
        # Probe a normal PTY and the compositor. Checking wire faces alone
        # would miss swapped channels, palette mistakes and a blank render.
        codes = [str(i) for i in range(40,48)] + [str(i) for i in range(100,108)]
        codes += ["48;5;202","48;5;242","48;2;36;112;197"]
        bars = "".join(r"\033[" + code + "m    " for code in codes)
        cli("-L","west","send-keys",target,
            r"printf '\033[7;1H" + bars +
            r"\033[0m\n\033[38;2;215;86;131m████████\033[0m\n'","RET")
        time.sleep(.35)
        state=wait(lambda s:len(s["panes"])==1)
        pixels=compositor_pixels(state)
        width=state["width"]
        pane=state["panes"][0]
        x,y,r,b=pane["content"]
        dx,dy=(r-x)/pane["w"],(b-y)/pane["h"]
        def rgb(col,row):
            start=3*(int(y+row*dy)*width+int(x+col*dx))
            return pixels[start:start+3].hex()
        expected=[v[1:].lower() for v in state["palette"]]+["ff5f00","6c6c6c","2470c5"]
        actual=[rgb(i*4+2,6.5) for i in range(len(codes))]
        assert actual==expected,(actual,expected)
        assert rgb(2.5,7.5)=="d75683",rgb(2.5,7.5)
        snapshot("colors")
        print("PASS Wayland pixels for ANSI 16, indexed cube, grayscale, RGB background and foreground")

    def roster(state):
        return [(c["name"],c["bounds"]) for c in state["controls"]
                if c["role"]=="agent" or (c["role"]=="section" and c["name"]=="Agents")]

    def snapshot(name):
        time.sleep(.3)
        state=wait(lambda s:s.get("controls"))
        history.append(dict(Action=name, Session=state["session"],
                            Window=next(x["name"] for x in state["windows"] if x["selected"]),
                            Focus=next((p["name"] for p in state["panes"] if p["focus"]),"-"),
                            Controls=sum(c["enabled"] for c in state["controls"]),
                            Frame=state["frame"], Scroll=state["scroll"],
                            AgentScroll=state["agent_scroll"], Agents=roster(state)))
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
        assert max(p["content"][3] for p in panes)==state["height"]-32
        assert max(p["content"][2] for p in panes)==state["width"]-12
        for p in panes:
            x,y,r,b=p["content"]
            assert x<r and y<b and y>=116 and b<state["height"]-26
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
    # A single shell has split controls and a selectable row in the tree.
    # Use the same private runtime directory as the two-server drill.
    try:
        with log.open("w") as trace, sp.Popen([client,"-L","quiet","desktop","work"],
                env=dict(env,ATTY_DESKTOP_TRACE="1",TERM="dumb",NO_COLOR="1",CODEX_CI="1"),
                cwd=root,stdout=trace) as process:
            try:
                quiet=wait(lambda s:s["session"]=="work" and len(s["panes"])==1)
                roles={c["role"] for c in quiet["controls"] if c["enabled"]}
                assert {"split-right","split-below"}<=roles and "pane" in roles
                assert [name for name,_ in roster(quiet)]==["Agents"]
                check_shell_and_focus()
                snapshot("quiet")
                control("close-tab")
                panel("confirm")
                command("wtype","-k","Escape")
                wait(lambda s:not s["overlay"] and len(s["windows"])==1)
                control("rename","Rename session")
                panel("entry")
                control("panel-close")
                wait(lambda s:not s["overlay"])
                command("wtype","-M","ctrl","-M","shift","-k","p","-m","shift","-m","ctrl")
                panel("commands")
                control("panel-close")
                wait(lambda s:not s["overlay"])
                control("rename","Rename window")
                panel("entry")
                type_text("console")
                panel("entry","console")
                control("accept")
                wait(lambda s:s["windows"][0]["name"]=="console")
                control("rename","Rename pane")
                panel("entry")
                type_text("builder")
                panel("entry","builder")
                control("accept")
                wait(lambda s:s["panes"][0]["name"]=="builder")
                # Shrink from a wide strip to three slots, then page manually.
                for n in range(2,7):
                    command("wtype","-M","ctrl","-M","shift","-k","t","-m","shift","-m","ctrl")
                    wait(lambda s:len(s["windows"])==n)
                control("rename","Rename window")
                panel("entry")
                type_text("last")
                panel("entry","last")
                control("accept")
                wait(lambda s:s["windows"][-1]["name"]=="last")
                def tab_names(s):
                    return [c["name"] for c in reversed(s["controls"]) if c["role"]=="tab"]
                assert "last" in tab_names(resize(540,320))
                click(157,62,-4)
                wait(lambda s:"console" in tab_names(s))
                click(157,62,4)
                wait(lambda s:"last" in tab_names(s))
                command("wtype","-M","ctrl","-k","b","-m","ctrl","-k","n")
                wait(lambda s:s["windows"][0]["selected"] and "console" in tab_names(s))
                snapshot("tab-overflow")
                resize(1360,800)
                tabs=wait(lambda s:len(s["windows"])==6)["windows"]
                def move_tab(first, last):
                    x,y,r,b=bounds("tab",first)
                    a,t,u,f=bounds("tab",last)
                    drag((x+r)//2,(y+b)//2,(a+u)//2-(x+r)//2,0)
                move_tab("console","last")
                moved=wait(lambda s:s["windows"][-1]["name"]=="console")
                assert [w["id"] for w in moved["windows"]]==[w["id"] for w in tabs[1:]+tabs[:1]]
                assert moved["windows"][-1]["selected"]
                snapshot("reordered")
                x,y,r,b=bounds("tab","console")
                command("wlrctl","pointer","move","-4000","-4000")
                command("wlrctl","pointer","move",str((x+r)//2),str((y+b)//2))
                command("wlrctl","pointer","click","right")
                control("menu-item","Rename window")
                panel("entry")
                control("panel-close")
                wait(lambda s:not s["overlay"])
                control("detach")
                assert process.wait(6)==0
                cli("-L","quiet","read-pane","work:1.1")
            finally:
                if process.poll() is None:
                    process.kill()
                    process.wait(6)
    finally:
        if (root/"atty"/"quiet").is_socket():
            cli("-L","quiet","kill-server")

    with log.open("w") as trace, sp.Popen([client,"-L","west","desktop","checkout"],
                env=dict(env,ATTY_DESKTOP_TRACE="1"),cwd=root,stdout=trace) as process:
        try:
            wait(lambda s: len(s["panes"])==2 and s["session"]=="checkout")
            resize(1360,800)
            snapshot("workspace")
            x,y,r,b=bounds("tab","approval")
            command("wlrctl","pointer","move","-4000","-4000")
            command("wlrctl","pointer","move",str((x+r)//2),str((y+b)//2))
            peek=wait(lambda s:s.get("preview")=="Release bot" and s.get("preview_bounds"))
            assert peek["windows"][0]["selected"] and not peek["overlay"]
            snapshot("peek")
            x,y,w,h=peek["preview_bounds"]
            assert 0<=x<x+w<=peek["width"] and 0<=y<y+h<=peek["height"]
            pixels=compositor_pixels(peek)
            start=3*((y+8)*peek["width"]+x+w-10)
            assert pixels[start:start+3].hex()=="202b39"
            # An unwatched tab must show its current content, even if it
            # has never been attached. Inspect text pixels below the title.
            assert h>=34+7*19
            assert any(max(pixels[3*(row*peek["width"]+x+12):3*(row*peek["width"]+x+w-12)])>170
                       for row in range(y+32,y+h-4))
            command("wtype","-k","Shift_L")
            wait(lambda s:not s.get("preview_bounds"))
            command("wlrctl","pointer","move","-4000","-4000")
            wait(lambda s:not s.get("preview"))
            print("PASS inactive tab preview without switching or submitting")
            control("menu")
            control("menu-item","Browse panes")
            nav=panel("navigator")
            assert nav["context"]["lines"]
            control("result","Canary")
            wait(lambda s:"Canary" in (s.get("context") or {}).get("path",""))
            snapshot("navigator")
            control("open")
            wait(lambda s:not s["overlay"] and s["panes"][1]["focus"])
            x,y,r,b=bounds("focus","Canary")
            command("wlrctl","pointer","move","-4000","-4000")
            command("wlrctl","pointer","move",str((x+r)//2),str((y+b)//2))
            command("wlrctl","pointer","click","right")
            snapshot("context-menu")
            control("menu-item","Inspect pane")
            inspector=panel("inspector")
            assert "Canary" in inspector["context"]["title"]
            snapshot("inspector")
            control("panel-close")
            wait(lambda s:not s["overlay"])
            control("focus","Preflight")
            wait(lambda s:s["panes"][0]["focus"])
            print("PASS native menus, pane navigation, preview and inspector")
            drag(243,275,61,0)
            assert_fit(wait(lambda s:s["panes"][0]["content"][0]==316 and s["panes"][0]["w"]<60))
            drag(304,275,-60,0)
            assert_fit(wait(lambda s:s["panes"][0]["content"][0]==256 and s["panes"][0]["w"]==60))
            def visible(role):
                return lambda state:any(c["role"]==role for c in state["controls"])
            control("pane","Canary")
            wait(lambda s:s["panes"][1]["focus"])
            control("pane","Preflight")
            wait(lambda s:s["panes"][0]["focus"])
            control("session","checkout")
            wait(lambda s:not visible("pane")(s))
            control("session","checkout")
            wait(visible("pane"))
            control("section","Sessions")
            wait(lambda s:not visible("session")(s))
            control("section","Sessions")
            wait(visible("session"))
            control("section","Agents")
            wait(lambda s:not visible("agent")(s))
            control("section","Agents")
            wait(visible("agent"))
            original=wait(lambda s:s["width"]==1360)["panes"]
            control("keys")
            assert panel("help")["panes"]==original
            def help_row():
                return next(c["bounds"] for c in panel("help")["controls"]
                            if c["name"]=="Leave and come back")
            anchor=help_row()
            control("result","Leave and come back")
            wait(lambda s:s["panel"]["detail"]["title"]=="Leave and come back")
            assert help_row()==anchor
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
            control("pick","Preflight")
            wait(lambda s:sum(bool(it.get("picked")) for it in s["panel"]["items"])==2)
            control("board-action")
            wait(lambda s:s["panel"].get("composing"))
            draft="Compare the response times before and after the deployment. " * 3
            command("wtype","-d","5",draft)
            recipients=panel("board",draft)["panel"]["items"]
            assert {r["name"] for r in recipients}=={"Canary","Preflight"}
            snapshot("compose")
            small=resize(540,320)
            assert {c["name"] for c in small["controls"] if c["role"]=="board-pane"}=={"Canary","Preflight"}
            assert small["panel"]["query"]==draft
            snapshot("compact-compose")
            resize(1360,800)
            control("cancel")
            wait(lambda s:not s["panel"].get("composing"))
            control("panel-close")
            wait(lambda s:not s["overlay"])
            control("focus","Preflight")
            wait(lambda s:s["panes"][0]["focus"])
            big=resize(2560,1440)
            assert big["rows"]==65 and big["panes"][0]["h"]==64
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
            before=roster(wait(lambda s:visible("agent")(s)))
            assert {name for name,_ in before}=={"Agents","Release bot"}
            snapshot("before-approval")
            control("tab","approval")
            approval=wait(lambda s:s["windows"][1]["selected"] and visible("pane-review")(s))
            assert roster(approval)==before
            snapshot("tab")
            control("session","checkout")
            assert roster(wait(lambda s:not visible("pane")(s)))==before
            snapshot("folded")
            control("session","checkout")
            assert roster(wait(visible("pane")))==before
            control("section","Agents")
            wait(lambda s:not visible("agent")(s))
            command("wtype","-M","ctrl","-k","b","-m","ctrl","-k","p")
            assert not visible("agent")(wait(lambda s:s["windows"][0]["selected"]))
            command("wtype","-M","ctrl","-k","b","-m","ctrl","-k","n")
            assert not visible("agent")(wait(lambda s:s["windows"][1]["selected"]))
            control("section","Agents")
            assert roster(wait(visible("agent")))==before
            control("pane-review","Release bot")
            panel("review")
            control("close")
            wait(lambda s:not s["overlay"])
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
            wait(lambda s:not s["overlay"] and s["windows"][1]["selected"])
            control("tab","release")
            wait(lambda s:s["windows"][0]["selected"])
            control("agent-review","Release bot")
            wait(lambda s:s["review"] and s["review"]["selected"] is None)
            assert not (root/"promote.choice").exists()
            control("close")
            wait(lambda s:not s["overlay"])
            control("collapse")
            expanded=wait(lambda s:s["panes"][1]["x"]>65)
            snapshot("collapsed")
            control("board")
            panel("board")
            control("panel-close")
            wait(lambda s:not s["overlay"])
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
            sp.run(["wl-copy","--","echo clipboard-$((86 + 1))"],env=env,cwd=root,check=True,stdout=sp.DEVNULL,timeout=5)
            command("wtype","-M","ctrl","-M","shift","-k","v","-m","shift","-m","ctrl","-k","Return")
            for _ in range(60):
                if b"clipboard-87" in cli("-L","west","read-pane",target): break
                time.sleep(.05)
            else: raise AssertionError("Clipboard paste did not reach the live shell")
            check_colors(target)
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
            control("split-right")
            wait(lambda s:len(s["panes"])==2)
            control("command")
            panel("commands")
            type_text("split below")
            panel("commands","split below")
            control("accept")
            split=wait(lambda s:not s["overlay"] and len(s["panes"])==3)
            assert_fit(split)
            snapshot("nested")
            vertical=next(c for c in split["controls"] if c["role"]=="divider"
                          and c["bounds"][2]-c["bounds"][0]==7)
            x,y,r,b=vertical["bounds"]
            drag((x+r)//2,(y+b)//2,50,0)
            wider=wait(lambda s:s["panes"][0]["w"]>split["panes"][0]["w"])
            assert_fit(wider)
            horizontal=next(c for c in wider["controls"] if c["role"]=="divider"
                            and c["bounds"][3]-c["bounds"][1]==7)
            x,y,r,b=horizontal["bounds"]
            drag((x+r)//2,(y+b)//2,0,65)
            assert_fit(wait(lambda s:s["panes"][1]["h"]>wider["panes"][1]["h"]))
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
            assert visible("scrollbar")(end)
            assert all(96<=c["bounds"][1]<c["bounds"][3]<=468 for c in end["controls"]
                       if c["role"] in ("agent","section","session","scrollbar"))
            def scroll_end(bottom=False):
                state=wait(visible("scrollbar"))
                bar=next(c for c in state["controls"] if c["role"]=="scrollbar")
                x,y,r,b=bar["bounds"]
                click((x+r)//2,b-2 if bottom else y+2)
            scroll_end()
            wait(lambda s:s["scroll"]==0)
            scroll_end(True)
            wait(lambda s:s["scroll"]==end["scroll"])
            control("keys")
            panel("help")
            snapshot("small-help")
            resize(540,320)
            snapshot("minimum")
            click(390,223,2)
            wait(lambda s:s.get("article_offset",0)>0)
            snapshot("article")
            resize(800,500)
            command("wtype","-k","Escape")
            wait(lambda s:not s["overlay"])
            control("agent-review","Release bot")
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
            resize(1360,800)
            wait(lambda s:all(a["state"]!="blocked" for a in s["agents"]))
            snapshot("cleared")
            assert not visible("scrollbar")(wait(lambda s:s["scroll"]==0))
            wait(lambda s:s["scroll"]==0)
            control("new-session")
            fresh=wait(lambda s:len(s["sessions"])==14 and s["session"]!="checkout")
            assert len(fresh["panes"])==1
            control("split-below")
            two=wait(lambda s:len(s["panes"])==2)
            assert two["panes"][0]["y"]<two["panes"][1]["y"]
            # A split belongs to the pane whose header was clicked.
            inactive=next(p for p in two["panes"] if not p["focus"])
            x,y,_,_=inactive["content"]
            command("wlrctl","pointer","move","-4000","-4000")
            command("wlrctl","pointer","move",str(x+36),str(y-16))
            two=wait(lambda s:any(c["role"]=="split-right" and
                                  0<y-c["bounds"][1]<=36 for c in s["controls"]))
            button=next(c for c in two["controls"] if c["role"]=="split-right"
                        and 0<inactive["content"][1]-c["bounds"][1]<=36)
            x,y,r,b=button["bounds"]
            click((x+r)//2,(y+b)//2)
            three=wait(lambda s:len(s["panes"])==3)
            assert sum(p["y"]==inactive["y"] for p in three["panes"])==2

            # Two crowded lists must not scroll or fold each other.
            for i in range(5):
                cli("-L","west","agent","spawn",f"build-{i:02d}","--name",f"review-{i}",
                    "--new-window","--","exec python3 -B lab.py route")
            wait(lambda s:len(s["agents"])==6)
            crowd=resize(800,500)
            bars={c["name"]:c["bounds"] for c in crowd["controls"] if c["role"]=="scrollbar"}
            assert set(bars)=={"Agents","Sessions"}, bars
            click(84,148,6)
            scrolled=wait(lambda s:s["agent_scroll"]>0)
            assert scrolled["scroll"]==crowd["scroll"]
            x,y,r,b=bars["Agents"]
            drag((x+r)//2,b-6,0,y-b)
            wait(lambda s:s["agent_scroll"]==0)
            x,y,r,b=bars["Sessions"]
            click((x+r)//2,y+1)
            wait(lambda s:s["scroll"]==0)
            click(84,y+9,4)
            assert wait(lambda s:s["scroll"]>0)["agent_scroll"]==0
            snapshot("crowded")
            control("review")
            wait(lambda s:len((s["panel"] or {}).get("items",[]))>=5)
            snapshot("multi-review")
            control("close")
            wait(lambda s:not s["overlay"])
            x,y,r,b=bounds("section-height")
            drag((x+r)//2,(y+b)//2,0,-58)
            wait(lambda s:sum(c["role"]=="agent" for c in s["controls"])==1)
            assert bounds("section-height")[1]<y
            assert visible("session")(wait(visible("agent")))
            print("PASS adjustable sidebar sections")
            compact=resize(540,320)
            assert {c["name"] for c in compact["controls"] if c["role"]=="section"}=={"Agents","Sessions"}
            assert visible("agent")(compact) and visible("session")(compact)
            snapshot("compact-sidebar")
            assert sum(c["role"]=="zoom" and c["enabled"] for c in compact["controls"])==3
            control("zoom")
            wait(lambda s:s["zoomed"])
            control("zoom")
            wait(lambda s:not s["zoomed"] and len(s["panes"])==3)
            control("section","Sessions")
            wait(lambda s:not visible("session")(s))
            control("section","Sessions")
            wait(visible("session"))
            assert not (root/"route.choice").exists()
            print("PASS Agents remains visible through tab changes, folds and separate list scrolling")
            command("wtype","-M","ctrl","-k","b","-m","ctrl","-k","d")
            assert process.wait(6)==0
            result=cli("-L","west","read-pane",target,"200","--plain")
            assert b"native-924" in result, (target,result[-200:])
            print("PASS desktop pane tree, sidebar, sessions, split layouts, panels, switchboard, search wheel, live output, nested splits, resize, zoom, focus, tabs, review and detach")
        finally:
            if process.poll() is None:
                process.kill()
                process.wait(6)

    # Reattach through the GUI after the original client has exited.
    with log.open("w") as trace, sp.Popen([client,"-L","west","desktop","checkout"],
                env=dict(env,ATTY_DESKTOP_TRACE="1"),cwd=root,stdout=trace) as process:
        try:
            resize(1360,800)
            wait(lambda s:s["session"]=="checkout" and len(s["agents"])==6)
            assert b"native-924" in cli("-L","west","read-pane",target,"200","--plain")
            control("detach")
            assert process.wait(6)==0
            print("PASS Wayland clipboard and graphical reattachment to the live server")
            command("wl-copy","--clear")
        finally:
            if process.poll() is None:
                process.kill()
                process.wait(6)

    if os.environ.get("ATTY_CHECK_CODEX"):
        import http.server
        import threading
        fixture=runpy.run_path(str(repo/"tests/codex.py"))
        def inspect_request(codex_env, folder):
            global process
            gui=dict(env,**codex_env)
            gui.update(ATTY_DESKTOP_TRACE="1",WAYLAND_DISPLAY=str(root/env["WAYLAND_DISPLAY"]))
            with log.open("w") as trace, sp.Popen([client,"desktop","test"],env=gui,
                        cwd=folder,stdout=trace) as process:
                try:
                    wait(lambda s:any(a["kind"]=="codex" and a["state"]=="blocked"
                                      for a in s.get("agents") or []))
                    snapshot("codex")
                    control("agent-review","probe")
                    ticket=wait(lambda s:s["review"] and s["review"]["choices"])
                    assert any("printf atty-probe" in line for line in ticket["review"]["lines"])
                    answer=next(c["name"] for c in ticket["controls"]
                                if c["role"]=="choice" and c["name"].startswith("No,"))
                    control("choice",answer)
                    wait(lambda s:s["review"] and s["review"]["selected"] is not None)
                    snapshot("codex-review")
                    control("close")
                    wait(lambda s:not s["overlay"])
                    control("detach")
                    assert process.wait(6)==0
                finally:
                    if process.poll() is None:
                        process.kill()
                        process.wait(6)
        with http.server.HTTPServer(("127.0.0.1",0),fixture["Provider"]) as server:
            threading.Thread(target=server.serve_forever,daemon=True).start()
            try:
                with tempfile.TemporaryDirectory(prefix="atty-desktop-codex-") as home:
                    fixture["check"](binary,Path(home),server,"deny",inspect_request)
            finally:
                server.shutdown()
