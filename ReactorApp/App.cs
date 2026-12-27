using Microsoft.UI.Reactor;
using Microsoft.UI.Reactor.Core;
using Microsoft.UI.Reactor.Layout;
using Microsoft.UI.Xaml;
using Microsoft.UI.Xaml.Controls;
using static Microsoft.UI.Reactor.Factories;

// To learn more about Reactor, the Reactor project structure, and more about
// our project templates, see: https://github.com/microsoft/microsoft-ui-reactor
//ReactorApp.Run<App>("ReactorApp");

//class App : Component
//{
//    public override Element Render()
//    {
//        var titleBar = TitleBar("ReactorApp")
//            .Flex(shrink: 0);

//        // This is the main content area of your application.
//        // Add your UI elements here.
//        var content = Border(Empty()).Flex(grow: 1, basis: 0);

//        return FlexColumn(titleBar, content)
//            .Backdrop(BackdropKind.Mica);
//    }
//}

ReactorApp.Run<MyApp>("Hello Reactor");

class MyApp : Component
{
    public override Element Render()
    {
        var (count, setCount) = UseState(0);

        return VStack(12,
            Heading($"Count: {count}"),
            HStack(8,
                Button("-", () => setCount(count - 1)),
                Button("+", () => setCount(count + 1))
            )
        ).Padding(24);
    }
}
