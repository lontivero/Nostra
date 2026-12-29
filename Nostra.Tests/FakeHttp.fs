/// An HTTP client whose requests the test answers, without a network
module FakeHttp

open System
open System.Net
open System.Net.Http
open System.Threading
open System.Threading.Tasks

/// A request the client sent
type Request = {
    Url: Uri
    UserAgent: string
    Accept: string
}

/// What the fake answers
type Answer =
    /// A status and a body
    | Respond of HttpStatusCode * string
    /// A status and a body that came from another address: the client followed a redirection
    | AnsweredFrom of Uri * HttpStatusCode * string
    /// Nothing, ever
    | Never

/// A client that answers each request as `answer` says, and the requests it sent. It gives up
/// after `timeout`.
let client (timeout: TimeSpan) (answer: Request -> Answer) =
    let requests = ResizeArray<Request>()
    let handler =
        { new HttpMessageHandler() with
            member _.SendAsync(request: HttpRequestMessage, cancellation: CancellationToken) =
                let sent = {
                    Url = nonNull request.RequestUri
                    UserAgent = request.Headers.UserAgent.ToString()
                    Accept = request.Headers.Accept.ToString() }
                lock requests (fun () -> requests.Add sent)
                let response (status: HttpStatusCode) (body: string) (from: HttpRequestMessage) =
                    new HttpResponseMessage(status, Content = new StringContent(body), RequestMessage = from)
                match answer sent with
                | Respond (status, body) -> Task.FromResult(response status body request)
                | AnsweredFrom (url, status, body) -> Task.FromResult(response status body (new HttpRequestMessage(HttpMethod.Get, url)))
                | Never ->
                    task {
                        do! Task.Delay(Timeout.Infinite, cancellation)
                        return response HttpStatusCode.OK "" request
                    } }
    new HttpClient(handler, Timeout = timeout), requests
